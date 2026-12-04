(ns nixcfg.tower.events
  "Finds what happened: events from the times the records keep, which survive restarts and polling gaps,
  and events from comparing two states, which do not. Pure. Every event id is deterministic, so merging
  the same event twice adds nothing."
  (:require
   [clojure.string :as str]
   [nixcfg.deploy.human :as human]
   [nixcfg.tower.derive :as derive])
  (:import
   [java.time Duration]))

(def capacity
  "The most events the log keeps."
  5000)

(defn- event [m]
  (merge {:level "info" :by nil :command nil :links [] :subject-url nil :from "record"} m))

(def ^:private landing-levels {"landed" "ok" "rejected" "fail" "parked" "warn" "withdrawn" "warn"})

(defn- landing-text [s {:keys [to note]}]
  (case to
    "queued"    (if (str/blank? note) "queued" note)
    "landing"   (str "landing, attempt " (:attempts s))
    "landed"    "landed"
    "rejected"  (str "rejected: " (:reason s))
    (str to (when-not (str/blank? note) (str ": " note)))))

(defn- submission-events [raw]
  (for [s            (get-in raw [:ledger :submissions])
        [i h]        (map-indexed vector (:history s))]
    (event {:id      (str "land/" (:id s) "/" i "-" (:to h))
            :at      (:at h)
            :kind    "land"
            :level   (landing-levels (:to h) "info")
            :subject (:id s)
            :subject-url (derive/submission-url raw s)
            :text    (landing-text s h)
            :by      (:by s)
            :links   (into (derive/agent-links raw (:by s)) (derive/submission-links raw s))})))

(defn- stage-events [raw]
  (let [runs (into {} (map (juxt :id identity)) (concat (:land-runs raw) (when-let [run (:land-run raw)] [run])))]
    (for [sub (get-in raw [:ledger :submissions])
          id (derive/landing-run-ids sub)
          :let [run (runs id)]
          {:keys [stage status finished]} (derive/pipeline run)
          :when (and finished (#{"ok" "failed"} status))]
      (event {:id      (str "land/" (:id sub) "/" id "/" stage)
              :at      finished
              :kind    "land"
              :level   (if (= "ok" status) "ok" "fail")
              :subject (:id sub)
              :subject-url (derive/submission-url raw sub)
              :text    (str stage " " (if (= "ok" status) "passed" "failed"))
              :by      (:by sub)}))))

(defn- pause-events [raw]
  (when-let [{:keys [reason detail by since]} (get-in raw [:ledger :queue :paused])]
    [(event {:id      (str "queue/paused/" since)
             :at      since
             :kind    "queue"
             :level   "warn"
             :subject "land queue"
             :text    (str "paused: " reason (when-not (str/blank? detail) (str ", " detail)))
             :by      by})]))

(defn- seconds-text [from to]
  (let [a (human/instant from) b (human/instant to)]
    (when (and a b)
      (let [s (.getSeconds (Duration/between a b))]
        (if (< s 60) (str s " s") (str (quot s 60) "m " (mod s 60) "s"))))))

(def ^:private outcome-levels {"succeeded" "ok" "failed" "fail" "failed-before-activation" "fail" "unknown" "fail"})

(defn- run-events [raw]
  (mapcat
   (fn [r]
     (let [base {:kind "deploy" :subject (:target r) :by (get-in r [:by :label])
                 :command (str "deploy history " (:id r)) :links (derive/agent-links raw (get-in r [:by :label]))}]
       (cond-> [(event (merge base {:id (str "deploy/" (:id r) "/started") :at (:startedAt r)
                                    :text (str (:action r) " started")}))]
         (:finishedAt r)
         (conj (event (merge base {:id    (str "deploy/" (:id r) (if (:amended r) "/amended" "/finished"))
                                   :at    (or (get-in r [:amended :at]) (:finishedAt r))
                                   :level (outcome-levels (:outcome r) "warn")
                                   :text  (str (when (:amended r) "corrected: ") (:action r) " " (:outcome r)
                                               (when-let [d (seconds-text (:startedAt r) (:finishedAt r))]
                                                 (str " in " d))
                                               (when-let [e (:error r)] (str ": " e)))})))
         (:collected r)
         (conj (event (merge base {:id   (str "deploy/" (:id r) "/collected")
                                   :at   (get-in r [:collected :at])
                                   :text (str "run collected by " (get-in r [:collected :by]))}))))))
   (concat (keep #(when (= "inflight" (:spec %)) (get-in % [:attributes :run])) (:deploys raw))
           (:runs raw))))

(def phases
  "The engine labels that start a phase of a deploy."
  #{"copy" "activate" "verify" "reboot"})

(defn- phase-events [raw state]
  (for [d     (:deploys state)
        line  (vals (into {} (map (juxt :label identity)) (reverse (:lines d))))
        :when (phases (:label line))]
    (event {:id      (str "deploy/" (:run d) "/" (:label line))
            :at      (:at line)
            :kind    "deploy"
            :subject (:target d)
            :text    (str (:label line) " " (:text line))
            :by      (get-in d [:by :label])
            :links   (derive/agent-links raw (get-in d [:by :label]))})))

(defn- hold-events [raw]
  (mapcat
   (fn [{:keys [model spec attributes]}]
     (let [m (derive/machine-of model)
           {:keys [hold released]} attributes]
       (when (= "hold" spec)
         (cond-> []
           hold     (conj (event {:id      (str "hold/" m "/" (:run hold) "/held")
                                  :at      (:since hold)
                                  :kind    "deploy"
                                  :level   "fail"
                                  :subject m
                                  :text    (str "held: " (or (:note hold) (:reason hold)))
                                  :command (str "deploy history " (:run hold))}))
           released (conj (event {:id      (str "hold/" m "/" (get-in released [:was :run]) "/released")
                                  :at      (:at released)
                                  :kind    "deploy"
                                  :level   "ok"
                                  :subject m
                                  :text    (str "released: " (:reason released))
                                  :by      (get-in released [:by :label])}))))))
   (:deploys raw)))

(defn- sweep-events [raw]
  (for [s (:sweeps raw)]
    (event {:id      (str "sweep/" (:runId s))
            :at      (:startedAt s)
            :kind    "sweep"
            :level   (if (= "succeeded" (:status s)) "ok" "fail")
            :subject "sweep"
            :text    (str "sweep " (:status s))})))

(defn record-events
  "Returns the events the records in `raw` and the derived `state` hold, each with its own time."
  [raw state]
  (->> (concat (submission-events raw) (stage-events raw) (pause-events raw) (run-events raw)
               (phase-events raw state) (hold-events raw) (sweep-events raw))
       (filter :at)
       vec))

(defn- diff [id at kind level subject text]
  (event {:id (str id "/" at) :at at :kind kind :level level :subject subject :text text :from "diff"}))

(defn diff-events
  "Returns the events that only comparing state `prev` with `state` at `now` shows. A first state, with no
  `prev`, shows none."
  [prev state now]
  (when prev
    (let [at         (str now)
          was-paused (get-in prev [:health :queue :paused])
          runner     (get-in state [:health :runner :state])
          serve?     (get-in state [:sources :serve :ok?])]
      (cond-> []
        (and was-paused (nil? (get-in state [:health :queue :paused])))
        (conj (diff "queue/unpaused" at "queue" "ok" "land queue" (str "unpaused after " (:reason was-paused))))
        (and runner (not= runner (get-in prev [:health :runner :state])))
        (conj (diff (str "runner/" runner) at "runner" (if (= "degraded" runner) "warn" "info") "land runner"
                    (str "runner " runner)))
        (and (some? serve?) (not= serve? (get-in prev [:sources :serve :ok?])))
        (conj (diff (if serve? "tower/serve-up" "tower/serve-down") at "tower" (if serve? "ok" "fail") "serve"
                    (if serve? "serve answers again" (str "serve does not answer: "
                                                          (get-in state [:sources :serve :error])))))))))

(defn- order [e] [(human/instant (:at e)) (:id e)])

(defn merge-events
  "Merges `new` events into `log`, a vector in time order. Returns the merged log, at most `capacity`
  events, and the events it added, in time order."
  [log new]
  (let [known (into #{} (map :id) log)
        fresh (into {} (comp (remove #(known (:id %))) (map (juxt :id identity))) new)
        log   (if (seq fresh) (->> (concat log (vals fresh)) (sort-by order) (take-last capacity) vec) log)]
    {:log log :added (filterv #(contains? fresh (:id %)) log)}))
