(ns t3-dots-bridge.runs
  "The Activity screen's runs: the main thread's runs with their titles, summaries and token counts,
  each run's steps grouped as MAIN and per subagent, and live step updates for the sheets the apps
  have open.

  The activity records [[t3-dots-bridge.t3]] reads from T3 land in the store. A subagent's steps
  are the turn items of its child thread: the bridge reads an ended child once, when a sheet first
  shows it, and follows a running child while some app watches its run.

  A context `ctx` holds `:store`, `:t3`, `:thread` (the main thread), `:titles` (the title worker),
  `:titles-config`, `:title-dir`, `:watching` (an atom of app channel to watched run id),
  `:children` (an atom of the child threads followed live),
  `:broadcast!` (send a frame to every app), `:send!` (send a frame to one app), `:on-child-events`
  (handle a followed child's events) and `:log`."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [t3-dots-bridge.store :as store]
            [t3-dots-bridge.t3 :as t3]
            [t3-dots-bridge.titles :as titles])
  (:import [java.util Base64]))

(def runs-page-size 30)
(def steps-page-size 40)
(def max-subagent-groups 8)
(def max-detail 240)
(def max-result 4000)
(def max-frame-bytes (* 64 1024))
(def title-window-ms
  "How far back the model titles runs: those that ended in the last 30 days."
  (* 30 24 3600 1000))

(def ^:private ended-states #{"completed" "failed" "stopped"})

(defn- cut [s n]
  (when s
    (let [s (str/trim (str s))]
      (if (<= (count s) n) s (str (str/trim (subs s 0 (dec n))) "…")))))

(defn- frame-bytes [frame]
  (alength (.getBytes ^String (json/generate-string frame) "UTF-8")))

;; Cursors are opaque to the app: base64url of JSON.

(defn- encode-cursor [v]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) (.getBytes ^String (json/generate-string v) "UTF-8")))

(defn decode-cursor
  "Return the value of cursor `s`, or throw ex-info with `:code \"bad_cursor\"`."
  [s]
  (try (json/parse-string (String. (.decode (Base64/getUrlDecoder) (str s)) "UTF-8"))
       (catch Exception _ (throw (ex-info "bad cursor" {:code "bad_cursor"})))))

;; Records in

(defn- tokens
  "Return token counts `usage` as the app shows them, T3's way: new input, output, cache reads and the
  cache hit rate, or nil when there were no counted turns."
  [{:keys [input output cached partial? turns]}]
  (when (pos? turns)
    (let [all-input (+ input cached)]
      {:in input :out output :cached cached
       :cache_hit (when (pos? all-input) (double (/ (Math/round (* 1000.0 (/ cached all-input))) 1000)))
       :partial partial?})))

(defn- subagent-tokens
  "Return the token counts of `subagent`: its child thread's turns for a delegated task, its workflow's
  total for a workflow, else nil, since T3 folds a native subagent's spend into its parent's turn."
  [store {:keys [origin child-thread workflow-tokens]}]
  (cond
    workflow-tokens {:total workflow-tokens}
    (and (= "delegated" origin) child-thread) (tokens (store/usage-sum store :thread child-thread))))

(defn summary
  "Return the summary the app shows of stored run `run`."
  [store {:keys [id title summary status origin requested-at started-at ended-at message-id] :as run}]
  (let [{:keys [steps failed]} (store/step-counts store (:thread run) id)
        subagents (store/subagents-of store id)
        sub-total (reduce + 0 (keep #(let [{:keys [in out total]} (subagent-tokens store %)]
                                       (or total (when in (+ in out))))
                                    subagents))]
    {:id id
     :title (or title (:title (titles/fallback run)))
     :summary summary
     :status status
     :origin (or origin "you")
     :started_at (or started-at requested-at)
     :ended_at ended-at
     :steps steps
     :failed_steps failed
     :subagents (count subagents)
     :tokens (some-> (tokens (store/usage-sum store :run id))
                     (cond-> (pos? sub-total) (assoc :subagents sub-total)))
     :message_id (let [event (some->> message-id (str "msg:") (store/kv store))]
                   (when (and event (not= "none" event)) event))}))

(defn- run-update! [{:keys [store broadcast!]} run]
  (broadcast! {:type "run_update" :run (summary store run)}))

(defn- title-run!
  "Hand `run` to the title worker when it ended within [[title-window-ms]] and has no title yet."
  [{:keys [titles]} {:keys [id ordinal status ended-at titled]} now]
  (when (and titles (nil? titled) (ended-states status) ended-at (> ended-at (- now title-window-ms)))
    (titles/title! titles id ordinal)))

(defn- import-run! [{:keys [store thread] :as ctx} {:keys [id] :as record} now]
  (let [old (store/run store id)
        run (merge old (dissoc record :kind) {:thread thread})]
    (when (not= old run)
      (store/put-run! store run)
      (when (not= (:status old) (:status run))
        (run-update! ctx run)
        (title-run! ctx run now)))))

(defn- import-text!
  "Keep the text of the user message that starts a run as its prompt, with who sent it, and the
  newest agent text as its answer."
  [{:keys [store thread]} {:keys [run message-id role text at origin]}]
  (let [old (store/run store run)
        new (if (= :user role)
              (if (or (nil? (:prompt-id old)) (= message-id (:prompt-id old)) (= message-id (:message-id old)))
                (assoc old :prompt text :prompt-id message-id :origin origin)
                old)
              (if (>= (or at 0) (or (:answer-at old) 0))
                (assoc old :answer text :answer-at at)
                old))]
    (when (not= old new)
      (store/put-run! store (merge {:id run :thread thread :ordinal 0 :status "queued"} new)))))

(defn- group-header
  "Return the header of the group of `subagent`, the `n`th of its run: everything but its steps."
  [store {:keys [id title model status] :as subagent} n]
  {:key id :label (format "SUBAGENT %02d" n) :title (cut title 120) :model model :status status
   :tokens (subagent-tokens store subagent)})

(defn- watchers
  "Return the app channels that watch run `run-id`."
  [{:keys [watching]} run-id]
  (keep (fn [[ch run]] (when (= run run-id) ch)) @watching))

(defn- push-steps!
  "Send the apps that watch `run-id` the group `header` with `steps`."
  [{:keys [send!] :as ctx} run-id header steps]
  (doseq [ch (watchers ctx run-id)]
    (send! ch {:type "run_steps" :run run-id :group (:key header) :header header :steps steps})))

(defn- main-header [run]
  {:key "main" :label "MAIN" :title nil :model (:model run) :status (:status run)})

(defn- subagent-of-thread
  "Return the subagent whose child thread is `thread-id`, or nil."
  [store thread-id]
  (some->> (store/kv store (str "child:" thread-id)) (store/subagent store)))

(defn- subagent-number [store {:keys [id run]}]
  (inc (.indexOf ^java.util.List (mapv :id (store/subagents-of store run)) id)))

(defn- clean-step [step]
  (-> step (dissoc ::store/key) (update :title cut 120) (update :detail cut max-detail)))

(defn- import-step!
  "Store `step` of thread `thread`: in the main thread a step of its run, in a child thread a step of
  its subagent, whose thread may have no runs."
  [{:keys [store] :as ctx} thread {:keys [run ordinal step]} main-thread]
  (let [step (clean-step step)]
    (if (= thread main-thread)
      (when (and run (store/put-step! store thread run (or (:at step) 0) ordinal step))
        (when-let [r (store/run store run)]
          (push-steps! ctx run (main-header r) [step])))
      (when (store/put-step! store thread (or run "") (or (:at step) 0) ordinal step)
        (when-let [sa (subagent-of-thread store thread)]
          (push-steps! ctx (:run sa) (group-header store sa (subagent-number store sa)) [step]))))))

(declare sync-follows!)

(defn- import-subagent! [{:keys [store] :as ctx} {:keys [id child-thread] :as record}]
  (let [old (store/subagent store id)
        new (assoc (dissoc record :kind) :read? (boolean (and (:read? old) (= (:status old) (:status record)))))]
    (when (not= old new)
      (store/put-subagent! store new)
      (when child-thread (store/kv-put! store (str "child:" child-thread) id))
      (push-steps! ctx (:run new) (group-header store new (subagent-number store new)) [])
      (sync-follows! ctx))))

(defn import!
  "Store activity record `record` of thread `from`, and tell the apps what changed. Only the main
  thread's runs are kept; a child thread gives steps and token counts."
  [{:keys [store thread] :as ctx} from {:keys [kind] :as record} now]
  (let [main? (= from thread)]
    (case kind
      :run (when main? (import-run! ctx record now))
      :run-text (when main? (import-text! ctx record))
      :step (import-step! ctx from record thread)
      :subagent (when main? (import-subagent! ctx record))
      :usage (store/put-turn-usage! store (assoc record :thread from))
      nil)))

;; Following running children

(defn- live-children
  "Return the child threads that should be followed now: those of running subagents of watched runs."
  [{:keys [store watching]}]
  (set (for [run (set (vals @watching))
             {:keys [child-thread status]} (store/subagents-of store run)
             :when (and child-thread (= "running" status))]
         child-thread)))

(defn sync-follows!
  "Follow the child threads the watched runs need live, and stop following the others."
  [{:keys [t3 children on-child-events] :as ctx}]
  (let [wanted (live-children ctx)
        [followed] (reset-vals! children wanted)]
    (doseq [child wanted :when (not (followed child))]
      (t3/follow! t3 child (fn [events _] (on-child-events child events))))
    (doseq [child followed :when (not (wanted child))]
      (t3/unfollow! t3 child))))

(defn watch!
  "Watch run `run-id` for app channel `ch`, or stop watching when nil."
  [{:keys [watching] :as ctx} ch run-id]
  (if run-id (swap! watching assoc ch run-id) (swap! watching dissoc ch))
  (sync-follows! ctx))

;; Titles

(defn title-job
  "Return the title worker's job: title the run it is handed with the model, or, when that fails,
  with [[titles/fallback]], and tell the apps."
  [{:keys [store titles-config title-dir log] :as ctx}]
  (fn [id]
    (when-let [run (store/run store id)]
      (when (not= "model" (:titled run))
        (let [[steps] (store/steps-page store :run id nil steps-page-size)
              {:keys [title summary titled]}
              (try (assoc (titles/generate titles-config title-dir run (map :title steps)) :titled "model")
                   (catch Exception e
                     (log "The model gave run" id "no title:" (ex-message e))
                     (assoc (titles/fallback run) :titled "fallback")))
              ;; The record may have changed while the model wrote.
              new (assoc (store/run store id) :title title :summary summary :titled titled)]
          (store/put-run! store new)
          (run-update! ctx new))))))

(defn title-backlog!
  "Hand the title worker every run of the main thread that ended within [[title-window-ms]] and has
  no title from the model, such as one whose call failed before the last start."
  [{:keys [store thread titles]} now]
  (doseq [{:keys [id ordinal]} (store/untitled-runs store thread (- now title-window-ms))]
    (titles/title! titles id ordinal)))

;; Reading the children a sheet shows

(defn- read-children!
  "Read once each child thread of `subagents` not read yet, in parallel, and store its records."
  [{:keys [store t3 log] :as ctx} subagents now]
  (let [reads (doall (for [{:keys [child-thread read?] :as sa} subagents
                           :when (and child-thread (not read?))]
                       [sa (future (try (t3/thread-records t3 child-thread)
                                        (catch Exception e (log "Reading" child-thread "failed:" (ex-message e)) nil)))]))]
    (doseq [[sa records] reads]
      (when-let [records (deref records 20000 nil)]
        (store/transaction store
                           #(do (doseq [r records] (import! ctx (:child-thread sa) r now))
                                (when (ended-states (:status sa))
                                  (store/put-subagent! store (assoc (store/subagent store (:id sa)) :read? true)))))))))

;; Pages

(defn- fit
  "Return the first of the frames `(make n)` makes for each `n` of `ns` that fits in
  [[max-frame-bytes]], else the last."
  [make ns]
  (or (some #(let [frame (make %)] (when (<= (frame-bytes frame) max-frame-bytes) frame)) ns)
      (make (last ns))))

(defn runs-page
  "Return the `runs` reply: up to `limit` runs of the main thread before cursor `before`, newest first."
  [{:keys [store thread]} before limit]
  (let [before (some-> before decode-cursor long)
        limit (max 1 (min runs-page-size (or limit runs-page-size)))]
    (fit (fn [n]
           (let [rows (store/runs-page store thread before (inc n))
                 page (take n rows)]
             {:type "runs" :runs (mapv #(summary store %) page)
              :before (when (> (count rows) n) (encode-cursor (:ordinal (last page))))}))
         (range limit 0 -1))))

(defn- group
  "Return the group with `header` of the steps whose `column` is `value`: the newest `n` before
  cursor `before`, oldest first, and the cursor of the earlier ones, or nil."
  [store header column value before n]
  (let [[steps more?] (store/steps-page store column value before n)]
    (assoc header
           :steps (mapv clean-step steps)
           :earlier (when (and more? (seq steps)) (encode-cursor (::store/key (first steps)))))))

(defn- groups
  "Return the headers of run `run`'s groups, each with how to read its steps: `[header column value]`."
  [store run subagents]
  (into [[(main-header run) :run (:id run)]]
        (map-indexed (fn [i sa] [(group-header store sa (inc i)) :thread (:child-thread sa)]))
        subagents))

(defn run-reply
  "Return the `run` reply for run `run-id`: its summary, its result and its groups, MAIN and the
  first [[max-subagent-groups]] subagents, each with its newest steps. With `group-key`, only that
  group, before cursor `before`. Read the child threads the reply shows that were not read yet. Nil
  for a run the bridge does not have."
  [{:keys [store] :as ctx} run-id group-key before now]
  (when-let [run (store/run store run-id)]
    (let [subagents (store/subagents-of store run-id)
          shown (if group-key (filter #(= group-key (:id %)) subagents) (take max-subagent-groups subagents))
          _ (read-children! ctx shown now)
          all (groups store run (store/subagents-of store run-id))
          before (some-> before decode-cursor)
          picked (if group-key
                   (filter #(= group-key (:key (first %))) all)
                   (take (inc max-subagent-groups) all))
          base (cond-> {:type "run" :run (summary store run) :result (cut (:answer run) max-result)}
                 group-key (assoc :group group-key)
                 (and (nil? group-key) (> (count all) (count picked)))
                 (assoc :more_groups (mapv first (drop (count picked) all))))]
      (fit (fn [n]
             (assoc base :groups (mapv (fn [[header column value]]
                                         (if value
                                           (group store header column value before n)
                                           (assoc header :steps [] :earlier nil)))
                                       picked)))
           [steps-page-size 30 20 10 5 2 1]))))
