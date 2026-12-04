(ns nixcfg.tower.rules
  "Decides what needs Casey: the items nobody else can unblock. Pure. Each rule reads the raw reads, the
  derived state, the time and the settings, and returns items whose `:id` stays the same while the
  cause lasts, so a client rings once per item."
  (:require
   [clojure.string :as str]
   [nixcfg.deploy.human :as human]
   [nixcfg.tower.derive :as derive])
  (:import
   [java.time Duration]))

(def defaults
  "The waits the rules use, in seconds."
  {:agent-failure-wait 1800
   :touch-wait         5
   :pause-wait         1800
   :runner-wait        300
   :dismiss-after     86400})

(def dismissable
  "The rules whose items Casey may dismiss. Every other item clears only when its cause does."
  #{"rejected-mine" "agent-abandoned"})

(def server
  "The serve address the land-queue commands Casey runs name."
  "ws://127.0.0.1:9090")

(defn- lasted?
  "Returns whether at least `seconds` passed from `since` to `now`."
  [since seconds now]
  (when-let [t (human/instant since)]
    (not (.isBefore now (.plus t (Duration/ofSeconds seconds))))))

(defn- item [m]
  (merge {:since nil :links [] :subject-url nil :dismissable? (contains? dismissable (:rule m))} m))

(defn- touch [{:keys [raw now opts]}]
  (for [c (:connects raw)
        :when (and (:alive? c) (lasted? (:since c) (:touch-wait opts) now))]
    (item {:id      (str "touch/" (:machine c) "/" (:pid c))
           :rule    "touch"
           :subject (:machine c)
           :since   (:since c)
           :why     (str "deploy " (:action c) " " (:machine c) " waits for a YubiKey touch")
           :command (str "touch your YubiKey (or open the check URL) at the terminal running deploy "
                         (:machine c))})))

(defn- host-reasons [raw kind]
  (for [h (get-in raw [:ledger :hosts])
        r (get-in h [:hold :reasons])
        :when (= kind (:kind r))]
    [h r]))

(defn- approval [{:keys [raw]}]
  (for [[h r] (host-reasons raw "approval")
        :when (not (:declined r))]
    (item {:id      (str "approval/" (:name h) "/" (:submission r))
           :rule    "approval"
           :subject (:name h)
           :since   (:since r)
           :why     (str (:submission r) " waits for your approval to deploy " (:name h))
           :command (str "swamp behavior run land-queue approve --server " server " --input '{\"submission\":\""
                         (:submission r) "\",\"by\":\"casey\",\"code\":\"<from the notice>\"}' --json")})))

(defn- owed [{:keys [raw]}]
  (for [h     (get-in raw [:ledger :hosts])
        :let  [o       (:owed h)
               kinds   (into #{} (comp (remove :declined) (map :kind)) (get-in h [:hold :reasons]))
               casey?  (some :forCasey (:manual o))]
        :when (and o (or (kinds "approval") (and (kinds "failed") casey?)))]
    (item {:id      (str "owed/" (:name h) "/" (:submission o))
           :rule    "owed"
           :subject (:name h)
           :since   (:since o)
           :why     (str (:name h) " owes a " (:action o) " for " (:submission o))
           :command (str "deploy " (:action o) " " (:name h))})))

(def recovery
  "How each queue pause clears, as `swamp land-queue status` says it."
  {"stray"              (str "Push the stray commit to stray/<sha>, reset the main worktree to landed, restore "
                             "origin main to pushed if it moved, then: swamp behavior run land-queue restart "
                             "--server " server " --input '{\"by\":\"casey\",\"reason\":\"...\"}' --json")
   "frozen"             (str "swamp behavior run land-queue freeze --server " server
                             " --input '{\"on\":false,\"by\":\"casey\",\"reason\":\"...\"}' --json")
   "push-pending"       (str "Each tick retries the promotion; check origin reachability and branch protection "
                             "if it keeps failing.")
   "nixbot-unreachable" (str "Check nixbot-cli's token (its config file, NIXBOT_API_TOKEN or "
                             "NIXBOT_API_TOKEN_COMMAND for the executor's user) and the nixbot definition's repo "
                             "and baseUrl. Each tick's lane run probes nixbot and clears the pause once it answers.")})

(defn- queue-casey [{:keys [state now opts]}]
  (let [{:keys [reason detail since by] :as p} (get-in state [:health :queue :paused])]
    (when (and p (or (#{"frozen" "stray"} reason)
                     (and (lasted? since (:pause-wait opts) now)
                          (or (= "nixbot-unreachable" reason)
                              (and (= "push-pending" reason)
                                   (not= "running" (get-in state [:health :runner :state])))))))
      [(item {:id      (str "queue/" reason "/" since)
              :rule    "queue-casey"
              :subject "land queue"
              :since   since
              :why     (str "queue paused: " reason (when-not (str/blank? detail) (str ", " detail)) " (by " by ")")
              :command (recovery reason)})])))

(defn- runner [{:keys [raw now opts]}]
  (let [{:keys [state since held?]} (:runner raw)]
    (when (or held? (and (= "degraded" state) (lasted? since (:runner-wait opts) now)))
      [(item {:id      (str "runner/" (if held? "held" state) "/" since)
              :rule    "runner"
              :subject "land runner"
              :since   since
              :why     (str "land runner " (if held? "held" state)
                            (when-let [d (get-in raw [:runner :detail])] (str ": " d)))
              :command "systemctl --user status land-runner"})])))

(defn- held [{:keys [state]}]
  (for [h     (:fleet state)
        :let  [hold (:hold h)]
        :when hold]
    (item {:id      (str "held/" (:name h) "/" (:run hold))
           :rule    "held"
           :subject (:name h)
           :since   (:since hold)
           :why     (or (:note hold) "deploy ended without a result")
           :command (str "deploy history " (:run hold) "; deploy release " (:name h) " --reason \"...\"")})))

(defn- rejected-at [s] (:at (last (filter #(= "rejected" (:to %)) (:history s)))))

(defn- branch [s] (some :branch [(:public s) (:private s)]))

(defn- later? [a b] (pos? (compare (:submittedAt a) (:submittedAt b))))

(defn- rejected-mine [{:keys [raw now opts]}]
  (let [subs (get-in raw [:ledger :submissions])]
    (for [s     subs
          :let  [at (rejected-at s)]
          :when (and (= "rejected" (:state s)) (= "casey" (:by s))
                     (not (lasted? at (:dismiss-after opts) now))
                     (not-any? #(and (later? % s) (= "casey" (:by %)) (= (branch s) (branch %))) subs))]
      (item {:id      (str "rejected/" (:id s))
             :rule    "rejected-mine"
             :subject (:id s)
             :since   at
             :why     (str "your landing was rejected: " (:reason s))
             :command "land --retry, or commit a fix and land"
             :subject-url (derive/submission-url raw s)
             :links   (derive/submission-links raw s)}))))

(defn- abandoned-landings [{:keys [raw now opts]}]
  (let [subs (get-in raw [:ledger :submissions])]
    (for [s     subs
          :let  [at (rejected-at s)
                 thread (derive/thread-id (:by s))]
          :when (and (= "rejected" (:state s)) (not= "casey" (:by s))
                     (lasted? at (:agent-failure-wait opts) now)
                     (not (lasted? at (:dismiss-after opts) now))
                     (not-any? #(and (later? % s)
                                     (or (= (branch s) (branch %)) (and thread (= thread (derive/thread-id (:by %))))))
                               subs))]
      (item {:id      (str "abandoned/land/" (:id s))
             :rule    "agent-abandoned"
             :subject (:id s)
             :since   at
             :why     (str "landing by " (:by s) " rejected and not picked up: " (:reason s))
             :subject-url (derive/submission-url raw s)
             :links   (into (derive/agent-links raw (:by s)) (derive/submission-links raw s))}))))

(defn- after? [a b]
  (let [a (human/instant a)
        b (human/instant b)]
    (and a b (.isAfter a b))))

(defn- abandoned-deploys [{:keys [raw state now opts]}]
  (let [runs (derive/latest-runs (:runs raw))
        subs (get-in raw [:ledger :submissions])]
    (for [[_ rs] (group-by :target runs)
          :let   [r     (last rs)
                  label (get-in r [:by :label])
                  thread (derive/thread-id label)
                  finished (:finishedAt r)]
          :when  (and (#{"failed" "failed-before-activation"} (:outcome r)) (= "agent" (get-in r [:by :actor]))
                      (lasted? finished (:agent-failure-wait opts) now)
                      (not (lasted? finished (:dismiss-after opts) now))
                      (not-any? #(and (= label (get-in % [:by :label])) (pos? (compare (:id %) (:id r)))) runs)
                      (not-any? #(and (not= (:run %) (:id r))
                                      (or (= (:target r) (:target %))
                                          (and (= label (get-in % [:by :label])) (after? (:started %) finished))))
                                (:deploys state))
                      (not (and thread
                                (some #(and (= thread (derive/thread-id (:by %)))
                                            (after? (:submittedAt %) finished))
                                      subs))))]
      (item {:id      (str "abandoned/deploy/" (:id r))
             :rule    "agent-abandoned"
             :subject (:target r)
             :since   (:finishedAt r)
             :why     (str (:action r) " " (:target r) " " (:outcome r) " and not picked up"
                           (when-let [e (:error r)] (str ": " e)))
             :command (str "deploy history " (:id r))
             :links   (derive/agent-links raw label)}))))

(defn- agent-abandoned [ctx] (concat (abandoned-landings ctx) (abandoned-deploys ctx)))

(defn- queue-reads
  "Returns the sources `queue-casey` reads: a push-pending pause pages only while the runner is idle."
  [raw]
  (if (= "push-pending" (get-in raw [:ledger :queue :paused :reason])) [:ledger :runner] [:ledger]))

(def rules
  "Every rule, in the order its items show, with the sources it reads, or a function of the raw reads that
  returns them."
  [["touch" touch [:connects]]
   ["approval" approval [:ledger]]
   ["owed" owed [:ledger]]
   ["queue-casey" queue-casey queue-reads]
   ["runner" runner [:runner]]
   ["held" held [:deploys :inventory]]
   ["rejected-mine" rejected-mine [:ledger]]
   ["agent-abandoned" agent-abandoned [:runs :deploys :ledger]]])

(defn- reads [raw sources] (if (fn? sources) (sources raw) sources))

(defn- evidence [raw] (distinct (mapcat (fn [[_ _ sources]] (reads raw sources)) rules)))

(defn- available? [raw source] (not= false (get-in raw [:sources source :ok?])))

(defn needs-you
  "Returns the items that need Casey at `now`, leaving out those in `dismissed`, a set of item ids. A rule
  whose sources are unavailable keeps its items of `prev`, the last items, and adds none. `opts`
  overrides the `defaults` waits."
  [raw state prev now opts dismissed]
  (let [ctx {:raw raw :state state :now now :opts (merge defaults opts)}]
    (->> rules
         (mapcat (fn [[rule f sources]]
                   (if (every? #(available? raw %) (reads raw sources))
                     (f ctx)
                     (filter #(= rule (:rule %)) prev))))
         (remove #(and (:dismissable? %) (contains? dismissed (:id %))))
         vec)))

(defn freshness
  "Returns the source status of the items in `raw`: unavailable while a source a rule reads is, and read
  when the oldest of those sources was."
  [raw]
  (let [evidence (evidence raw)
        down     (remove #(available? raw %) evidence)]
    {:ok?     (empty? down)
     :read-at (first (sort-by human/instant (keep #(get-in raw [:sources % :read-at]) evidence)))
     :error   (when (seq down) (str (str/join ", " (map name down)) " unavailable"))}))
