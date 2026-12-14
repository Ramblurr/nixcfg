(ns t3-dots-bridge.t3
  "Everything the bridge knows about T3 Code.

  The bridge speaks T3's WebSocket RPC, the protocol T3's own apps use, at
  `/ws?orchestrationProtocol=2`, with a bearer it mints with the `t3` CLI. One
  socket carries every request and every thread subscription. When the socket
  drops, the client reconnects with backoff and resumes each subscription
  after the last event it saw. Callers get plain maps in the bridge's terms and
  never see T3's wire shapes.

  Tested against T3 v0.1.15-nightly.20261206.5812."
  (:require [babashka.http-client :as http]
            [babashka.http-client.websocket :as ws]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def protocol-version 2)
(def tested-version "v0.1.15-nightly.20261206.5812")

(def image-mime-types #{"image/gif" "image/jpeg" "image/png" "image/webp"})
(def max-image-bytes (* 10 1024 1024))
(def max-file-bytes (* 50 1024 1024))

(def request-timeout-ms 60000)
(def ping-interval-ms 15000)
(def silence-limit-ms 45000)
(def max-backoff-ms 30000)

(defn- now [] (System/currentTimeMillis))

(defn client
  "Return a T3 client for `url`, the T3 base URL, minting tokens with the `bin` CLI.

  `ttl` is the token lifetime in `t3` syntax, such as `\"24h\"`; `label` names
  the minted sessions in `t3 auth session list`; `log` takes log line parts.
  Register subscriptions with [[subscribe!]], then call [[start!]]."
  [{:keys [url bin ttl label log]}]
  (let [base (str/replace url #"/+$" "")]
    {:url base
     :ws-url (str (str/replace base #"^http" "ws") "/ws?orchestrationProtocol=" protocol-version)
     :bin bin
     :ttl (or ttl "24h")
     :label (or label "t3-dots-bridge")
     :log (or log (fn [& _]))
     :send-lock (Object.)
     :ids (atom 0)
     :state (atom {:running true :token nil :sessions [] :socket nil :pending {} :streams {} :synced #{}
                   :subs {} :fatal nil :heard 0})}))

;; Tokens

(defn- mint! [{:keys [bin ttl label state]}]
  (let [{:keys [out]} (process/shell {:out :string :err :string}
                                     bin "auth" "session" "issue"
                                     "--scope" "orchestration:read" "--scope" "orchestration:operate"
                                     "--ttl" ttl "--label" label "--json")
        {:keys [token sessionId]} (json/parse-string out true)]
    (when (str/blank? token)
      (throw (ex-info "t3 auth session issue printed no token" {})))
    (swap! state #(-> % (assoc :token token) (update :sessions conj sessionId)))))

;; Thread model: the little T3 state the bridge needs to describe a thread.

(def ^:private active-run-statuses #{"preparing" "starting" "running" "waiting"})
(def ^:private ended-run-statuses #{"completed" "interrupted" "failed" "cancelled" "rolled_back"})

;; The turn items T3 counts as tool calls (`HIDEABLE_TOOL_CALL_ITEM_TYPES` in its work log), and the
;; item statuses it shows as in progress.
(def ^:private tool-item-types #{"command_execution" "file_change" "file_search" "web_search" "dynamic_tool"})
(def ^:private in-progress-item-statuses #{"pending" "running" "waiting"})

;; `:runs` maps a run id to `{:status :started-at :held? :ordinal :completed-at}`; `:user-messages` maps a
;; user message id to the run that carries it now; `:user-items` maps it to `{:steer? :taken?}` from
;; its turn item; `:requests` maps each runtime request to T3's record of it; `:approval-items` maps an
;; approval request to its `approval_request` turn item; `:origins` maps the native item of each command
;; and file change to `{:type :fileName}` of its turn item; `:asks` holds the secret, link, handoff and feedback
;; request items that wait for the user; `:running-tools` maps each tool call in progress to
;; `{:run :title :at}`; `:attempts` maps each run attempt to its run; `:settings` is the thread's
;; current `{:model :runtime-mode}`.
(def empty-model {:archived? false :runs {} :user-messages {} :user-items {} :requests {} :approval-items {}
                  :origins {} :questions {} :asks #{} :running-tools {} :attempts {}})

(defn- epoch-ms [s] (some-> s java.time.Instant/parse .toEpochMilli))

(defn- first-line [s]
  (some-> s str str/trim not-empty str/split-lines first str/trim not-empty))

(def max-title
  "The most characters of a step's title: the header's `label` and the Activity tab's steps."
  120)

(defn- cut [s n]
  (when s
    (if (<= (count s) n) s (str (str/trim (subs s 0 (dec n))) "…"))))

;; Activity records: T3's runs, their texts, steps, subagents and token counts, in the bridge's terms.

(def ^:private run-states
  {"preparing" "queued" "queued" "queued" "starting" "queued" "running" "running" "waiting" "running"
   "completed" "completed" "failed" "failed" "interrupted" "stopped" "cancelled" "stopped" "rolled_back" "stopped"})

;; T3 keeps a delegated task `idle` while its run waits in a held queue (Orchestrator.ts:11030).
(def ^:private work-states
  {"idle" "queued" "pending" "running" "running" "running" "waiting" "running" "completed" "completed"
   "failed" "failed" "cancelled" "stopped" "interrupted" "stopped"})

(def ^:private step-kinds
  {"command_execution" "command" "file_change" "edit" "file_search" "search" "web_search" "web"
   "dynamic_tool" "tool" "subagent" "subagent"})

(defn- run-record [{:keys [id ordinal status requestedAt startedAt completedAt userMessageId modelSelection
                           delegatedTaskId]}]
  {:kind :run :id id :ordinal ordinal :status (run-states status "running")
   :requested-at (epoch-ms requestedAt) :started-at (epoch-ms startedAt) :ended-at (epoch-ms completedAt)
   :message-id userMessageId :model (:model modelSelection) :task delegatedTaskId})

(defn- origin
  "Who sent user message `message`: a scheduled task, T3 waking the agent (a delegated task's
  completion, a monitor, T3 itself), another agent, or the user."
  [{:keys [createdBy scheduledTaskId notification delegatedCompletion senderThreadId linkedSender]}]
  (cond scheduledTaskId "scheduled"
        (or notification delegatedCompletion (= "system" createdBy)) "wake"
        (or senderThreadId linkedSender (= "agent" createdBy)) "agent"
        :else "you"))

(defn- text-record [{:keys [id role text streaming runId createdAt] :as message}]
  (when (and (not streaming) runId (#{"user" "assistant"} role))
    (cond-> {:kind :run-text :run runId :message-id id :role (if (= "user" role) :user :agent)
             :text (or text "") :at (epoch-ms createdAt)}
      (= "user" role) (assoc :origin (origin message)))))

(defn- failed-exit? [{:keys [type exitCode outputIndicatesFailure]}]
  (and (= "command_execution" type) (or (and exitCode (not (zero? exitCode))) (true? outputIndicatesFailure))))

(defn- step-status [{:keys [status] :as item}]
  (let [state (work-states status "running")]
    (if (and (= "completed" state) (failed-exit? item)) "failed" state)))

(defn- step-title [{:keys [type title input fileName toolName]}]
  (cut (or (first-line title)
           (case type
             "command_execution" (str "Ran " (first-line input))
             "file_change" (str "Edited " fileName)
             "file_search" "Searched files"
             "web_search" "Searched the web"
             "dynamic_tool" (str "Used " (or toolName "a tool"))
             "subagent" "Launched a subagent"))
       max-title))

(defn- step-detail [{:keys [type input exitCode fileName additions deletions pattern results patterns toolName prompt]}]
  (case type
    "command_execution" (str (when (and exitCode (not (zero? exitCode))) (str "exit " exitCode ": ")) (first-line input))
    "file_change" (str fileName (when (or additions deletions) (str " +" (or additions 0) " -" (or deletions 0))))
    "file_search" (str/join " " (remove nil? [(first-line pattern) (when results (str "(" (count results) " results)"))]))
    "web_search" (str/join ", " (keep first-line patterns))
    "dynamic_tool" toolName
    "subagent" (first-line prompt)))

;; A native subagent's child thread has no runs, so its items carry no `runId`.
(defn- step-record [{:keys [id type runId ordinal startedAt updatedAt] :as item}]
  (when-let [kind (step-kinds type)]
    {:kind :step :run runId :id id :ordinal (or ordinal 0) :updated (or (epoch-ms updatedAt) 0)
     :step {:id id :kind kind :status (step-status item) :title (step-title item)
            :detail (not-empty (step-detail item)) :at (epoch-ms (or startedAt updatedAt))}}))

(defn- prompt-title
  "Return the title T3 shows for a subagent without one (`promptTitle` in subagentRuntime.ts): its
  prompt, here its first line, cut to 77 characters and an ellipsis when longer than 80."
  [prompt]
  (when-let [line (first-line prompt)]
    (if (<= (count line) 80) line (str (subs line 0 77) "..."))))

;; A native subagent's spend is folded into its parent turn's `otherUsage`, so it has no count of
;; its own; a workflow counts its agents' tokens; a delegated task's turns are in its child thread.
(defn- subagent-record [{:keys [id runId origin childThreadId title model executedModel status prompt workflow
                                startedAt updatedAt]}]
  {:kind :subagent :run runId :id id :origin (if (= "app_owned" origin) "delegated" "native")
   :child-thread childThreadId :title (or (first-line title) (prompt-title prompt))
   :model (or executedModel model) :status (work-states status "running") :at (epoch-ms (or startedAt updatedAt))
   :updated (or (epoch-ms updatedAt) 0)
   :workflow-tokens (:totalTokens workflow)})

(def ^:private ended-turn-statuses #{"completed" "interrupted" "failed" "cancelled"})

;; T3 counts cache reads and writes in `inputTokens`. New input is what the provider did not read from
;; its cache, so a cache write counts as new, as T3's own cache hit rate does. A turn that started and
;; ended without counts, such as one T3's recovery cancelled, spent tokens no one counted.
(defn- usage-record [{:keys [attempts]} {:keys [id runAttemptId status startedAt completedAt turnTokenUsage]}]
  (when-let [run (and (or turnTokenUsage (and startedAt (ended-turn-statuses status)))
                      (get attempts runAttemptId))]
    (let [{:keys [inputTokens outputTokens cachedInputTokens usageStatus]} turnTokenUsage]
      {:kind :usage :run run :turn id :at (epoch-ms (or startedAt completedAt))
       :input (max 0 (- (or inputTokens 0) (or cachedInputTokens 0)))
       :output (or outputTokens 0) :cached (or cachedInputTokens 0) :partial? (not= "complete" usageStatus)})))

;; Approvals: the runtime requests T3 shows as approvals, each with its `approval_request` turn item,
;; and the secret, link, handoff and feedback requests, turn items the user answers in T3.

(def ^:private approval-kinds
  "The runtime request kinds T3 shows as approvals, by the bridge's name; T3's own request to run a
  repository's push hooks is an `mcp-elicitation` that names them."
  {"command" "command" "file-change" "edit" "file-read" "read" "mcp-elicitation" "mcp" "permission" "permission"})

(def ^:private choices
  "The bridge's name of each T3 decision."
  {"accept" "once" "acceptForSession" "session" "acceptAlways" "always" "decline" "deny"})

(def decisions
  "The T3 decision of each choice the phone makes, in the order the app lists them. T3 grants a
  standing choice, for the session or always, to every later request of the kind, more than an
  approval shows, so the phone makes only one-off choices."
  (array-map "once" "accept" "deny" "decline"))

;; T3's choices when the provider names none (ComposerPendingApprovalActions.tsx).
(def ^:private default-options
  [{:decision "decline" :label "Decline"} {:decision "acceptForSession" :label "Always allow this session"}
   {:decision "accept" :label "Approve"}])

(def ^:private origin-kinds
  "The approval kinds a tool call vouches for, by the type of its turn item. T3's Codex adapter names
  a bare request for permissions `command` or `file-change` by what it grants (CodexAdapterV2.ts:793),
  so a request counts as a command or file change only when it asks about such a tool call."
  {"command_execution" "command" "file_change" "edit"})

(defn- native-key [{:keys [driver nativeId]}]
  (when nativeId [driver nativeId]))

(defn- approval-kind
  "Return the bridge's kind of approval request `request` with turn item `item` of `model`: a command
  or file change whose tool call `model` has not seen is a `permission`."
  [{:keys [origins]} {:keys [kind]} {:keys [pushHooks nativeItemRef]}]
  (let [named (approval-kinds kind)]
    (cond
      pushHooks "push_hooks"
      (#{"command" "edit"} named) (if (= named (origin-kinds (:type (get origins (native-key nativeItemRef)))))
                                    named
                                    "permission")
      :else named)))

(defn- request-state [{:keys [status decision]}]
  (if (= "resolved" status)
    (case decision ("accept" "acceptForSession" "acceptAlways") "allowed" "decline" "denied" "cancelled")
    status))

(defn- approval-record
  "Return the approval record of runtime request `id` of `model`, or nil until T3 has sent both the
  request and its turn item."
  [{:keys [requests approval-items origins] :as model} id]
  (let [{:keys [kind decision createdAt resolvedAt responseCapability] :as request} (get requests id)
        {:keys [runId prompt reason fullAccessOverride appName pushHooks options nativeItemRef] :as item}
        (get approval-items id)
        approval-kind (approval-kind model request item)]
    (when (and item (approval-kinds kind))
      {:kind :approval :id id :run runId :approval-kind approval-kind
       :status (request-state request) :choice (choices decision)
       :created-at (epoch-ms createdAt) :decided-at (epoch-ms resolvedAt)
       :prompt prompt :reason reason :why fullAccessOverride :app appName
       :push-hooks (some-> pushHooks (select-keys [:branch :files :commands]))
       :file (when (= "edit" approval-kind) (:fileName (get origins (native-key nativeItemRef))))
       :choices (vec (for [[choice decision] decisions
                           :let [{:keys [label]} (some #(when (= decision (:decision %)) %) (or options default-options))]
                           :when label]
                       {:choice choice :label label}))
       :live? (= "live" (:type responseCapability))})))

;; The requests a turn item carries that the user answers in T3: each has a status field of its own.
(def ^:private ask-status-keys
  {"secret_request" :secretStatus "link_request" :linkStatus "handoff_request" :handoffStatus
   "feedback_request" :feedbackStatus})

(def ^:private ask-kinds
  {"secret_request" "secret" "link_request" "link" "handoff_request" "handoff" "feedback_request" "feedback"})

(defn- ask-record
  "Return the approval record of secret, link, handoff or feedback request item `item`, else nil."
  [{:keys [id type runId label reason url linkedLabel acceptedLabel continuationPrompt preview
           startedAt completedAt updatedAt] :as item}]
  (when-let [kind (ask-kinds type)]
    (let [status (get item (ask-status-keys type))]
      {:kind :approval :id id :run runId :approval-kind kind
       :status (if (= "declined" status) "denied" status) :choice nil
       :created-at (epoch-ms (or startedAt updatedAt))
       :decided-at (when (not= "pending" status) (epoch-ms (or completedAt updatedAt)))
       :label (or linkedLabel acceptedLabel label (:subject preview)) :reason (or reason continuationPrompt)
       :url url :choices [] :live? false})))

(defn- projection-records
  "Return the activity and approval records of thread projection `projection`, folded into `model`."
  [model {:keys [runs messages turnItems subagents providerTurns runtimeRequests]}]
  (concat (map run-record runs)
          (keep text-record messages)
          (keep step-record turnItems)
          (map subagent-record subagents)
          (keep #(usage-record model %) providerTurns)
          (keep #(approval-record model (:id %)) runtimeRequests)
          (keep ask-record turnItems)))

;; Scheduled tasks, in the bridge's terms.

(def ^:private weekday-names ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"])

(defn- every [n unit]
  (if (= 1 n) (str "every " unit) (str "every " n " " unit "s")))

(defn- interval-text [ms]
  (let [minutes (quot ms 60000)]
    (cond (zero? minutes) (every (quot ms 1000) "second")
          (zero? (mod minutes 1440)) (every (quot minutes 1440) "day")
          (zero? (mod minutes 60)) (every (quot minutes 60) "hour")
          :else (every minutes "minute"))))

(defn- days-text
  "Return the days a fixed-time schedule runs on, `weekdays` with 0 for Sunday, or every day when nil."
  [weekdays]
  (let [days (set weekdays)]
    (cond (or (empty? days) (= 7 (count days))) "every day"
          (= #{1 2 3 4 5} days) "weekdays"
          (= #{0 6} days) "weekends"
          :else (str/join ", " (map weekday-names (sort-by #(mod (+ % 6) 7) days))))))

(defn- schedule-text
  "Return schedule `schedule` as the phone shows it, such as \"every day at 06:00\". A fixed time is
  in T3's time zone."
  [{:keys [type everyMs timeOfDay weekdays]}]
  (case type
    "interval" (interval-text everyMs)
    "fixed_time" (str (days-text weekdays) " at " timeOfDay)
    "once" "once"
    "webhook" "on each webhook request"))

(defn- task-state
  "Return `completed` for a one-time task that has run and will not run again, `paused` for a
  disabled task, else `active`."
  [{:keys [enabled schedule nextRunAt runCount]}]
  (cond (and (= "once" (:type schedule)) (nil? nextRunAt) (pos? runCount)) "completed"
        (not enabled) "paused"
        :else "active"))

;; A task's own model and runtime mode only seed the thread it starts; a task bound to a thread runs
;; with the thread's current ones (ScheduledTaskService.ts, `sendBound`), so the record leaves them out.
(defn- task-record [{:keys [id title prompt enabled schedule threadId threadMode
                            nextRunAt lastRunAt lastRunStatus lastRunError runCount] :as task}]
  {:id id :title title :prompt prompt :kind (:type schedule) :schedule (schedule-text schedule)
   :state (task-state task) :enabled? enabled :thread threadId
   :next-run-at (epoch-ms nextRunAt) :last-run-at (epoch-ms lastRunAt) :last-status lastRunStatus
   :last-error lastRunError :run-count runCount
   :thread-mode (or threadMode (if threadId "continue" "new_thread"))})

(defn- question [{:keys [id header question options multiSelect]}]
  {:id id
   :question (if (str/blank? header) question (str header ": " question))
   :options (mapv #(select-keys % [:label :value]) options)
   :multi-select? (boolean multiSelect)})

(defn- running-at
  "Return the id of the run of `model` that ran at `instant`: it started before and had not ended,
  or nil."
  [{:keys [runs]} ^java.time.Instant instant]
  (some (fn [[id {:keys [^java.time.Instant started-at completed-at]}]]
          (when (and started-at (.isBefore started-at instant)
                     (or (nil? completed-at) (.isBefore instant completed-at)))
            id))
        runs))

(defn- message-event
  "Return the bridge event for a finished conversation message of `model`, or nil."
  [model {:keys [id role text streaming runId createdAt]}]
  (when (and (not streaming) (#{"user" "assistant"} role))
    (cond-> {:kind :message :id id :role (if (= "user" role) :user :agent) :text (or text "") :turn runId}
      (= "user" role) (assoc :during (some->> createdAt java.time.Instant/parse (running-at model))))))

(defn- run-ended-event [id status]
  {:kind :run-ended :run id :completed? (= "completed" status)})

;; T3 stamps a run's `startedAt` when the run starts running, and never clears it. A message T3
;; takes before a run starts, such as the one that starts it, has an earlier `createdAt`. T3 marks
;; a queued run `queueHeld` while the queue waits for the user.
(defn- apply-run [model {:keys [id status startedAt queueHeld ordinal completedAt]}]
  (assoc-in model [:runs id] {:status status :started-at (some-> startedAt java.time.Instant/parse)
                              :held? (true? queueHeld) :ordinal ordinal
                              :completed-at (some-> completedAt java.time.Instant/parse)}))

;; T3 puts a user message in the thread under the run that carries it, as soon as it takes the
;; message: a queued message under its queued run, a steer under the running run. A steer the
;; agent drops T3 requeues under a new queued run, keeping the message id.
(defn- apply-message [model {:keys [id role runId]}]
  (if (= "user" role) (assoc-in model [:user-messages id] runId) model))

(defn- apply-request [model {:keys [id] :as request}]
  (assoc-in model [:requests id] request))

(def ^:private steer-intents #{"steer" "promoted_queued_to_steer"})

;; With each user message T3 writes a `user_message` turn item. A steer's item starts out
;; completed, stamped once, before the provider has it. The provider sets it pending when it hands
;; the steer to the agent and completed again once the agent has taken it, which stamps a later
;; `completedAt`. T3 itself calls a pending steer unread.
(defn- steer-taken? [{:keys [status startedAt completedAt]}]
  (and (= "completed" status)
       (some? completedAt)
       (.isAfter (java.time.Instant/parse completedAt) (java.time.Instant/parse startedAt))))

(defn- apply-tool-item [model {:keys [id status runId startedAt] :as item}]
  (if (in-progress-item-statuses status)
    (assoc-in model [:running-tools id] {:run runId :title (step-title item) :at (epoch-ms startedAt)})
    (update model :running-tools dissoc id)))

(defn- apply-origin [model {:keys [type nativeItemRef fileName]}]
  (if-let [k (and (origin-kinds type) (native-key nativeItemRef))]
    (assoc-in model [:origins k] {:type type :fileName fileName})
    model))

(defn- apply-turn-item [model {:keys [id type requestId questions messageId inputIntent] :as item}]
  (cond
    (= "user_input_request" type) (assoc-in model [:questions requestId] questions)
    (= "approval_request" type) (assoc-in model [:approval-items requestId] item)
    (= "user_message" type) (assoc-in model [:user-items messageId] {:steer? (contains? steer-intents inputIntent)
                                                                    :taken? (steer-taken? item)})
    (ask-status-keys type) (update model :asks (if (= "pending" (get item (ask-status-keys type))) conj disj) id)
    (tool-item-types type) (-> model (apply-tool-item item) (apply-origin item))
    :else model))

(defn- apply-attempt [model {:keys [id runId]}]
  (assoc-in model [:attempts id] runId))

;; T3 sends the whole thread with each thread event.
(defn- apply-thread [model {:keys [modelSelection runtimeMode]}]
  (cond-> model
    modelSelection (assoc :settings {:model (:model modelSelection) :runtime-mode runtimeMode})))

(defn- projection-model [{:keys [thread runs attempts messages runtimeRequests turnItems]}]
  (as-> (-> empty-model (assoc :archived? (some? (:archivedAt thread))) (apply-thread thread)) m
    (reduce apply-run m runs)
    (reduce apply-attempt m attempts)
    (reduce apply-message m messages)
    (reduce apply-request m runtimeRequests)
    (reduce apply-turn-item m turnItems)))

(defn- apply-event [model {:keys [type payload]}]
  (case type
    ("thread.archived" "thread.unarchived") (assoc model :archived? (some? (:archivedAt payload)))
    ("thread.model-selection-updated" "thread.runtime-mode-updated" "thread.provider-switched") (apply-thread model payload)
    ("run.created" "run.updated") (apply-run model payload)
    ("run-attempt.created" "run-attempt.updated") (apply-attempt model payload)
    "message.updated" (apply-message model payload)
    "runtime-request.updated" (apply-request model payload)
    "turn-item.updated" (apply-turn-item model payload)
    model))

(defn- reads
  "Map each user message of `model` to whether the agent has it: the agent took it, for a steer, or
  else the run carrying it has started. A message whose turn item has not come yet is unread."
  [{:keys [runs user-messages user-items]}]
  (into {}
        (for [[id run-id] user-messages
              :let [{:keys [steer? taken?] :as item} (get user-items id)]]
          [id (boolean (and item (if steer? taken? (get-in runs [run-id :started-at]))))])))

(defn- receipt-events
  "Return a receipt event for each user message whose read state differs from `before`."
  [before model]
  (let [old (reads before)]
    (for [[id read?] (reads model) :when (not= read? (get old id))]
      {:kind :receipt :id id :read? read?})))

(defn- pending-questions [{:keys [requests questions]}]
  (vec (for [[id {:keys [kind status]}] requests
             :when (and (= "user_input" kind) (= "pending" status) (seq (get questions id)))]
         {:id id :questions (mapv question (get questions id))})))

(defn- needs
  "Return what `model` waits for from the user: `\"approval\"` for an approval or a secret, link,
  handoff or feedback request, `\"answer\"` for a question, else nil."
  [{:keys [requests asks]}]
  (let [pending (set (keep (fn [{:keys [kind status]}] (when (= "pending" status) kind)) (vals requests)))]
    (cond (or (some approval-kinds pending) (seq asks)) "approval"
          (pending "user_input") "answer")))

(defn- active-runs
  "Return the runs of `runs` that are under way, as a map of run id to run."
  [runs]
  (into {} (filter (comp active-run-statuses :status val)) runs))

(defn- latest-executed-run
  "Return the run of `runs` that ran last, as T3 picks it (`latestExecutedRun`): a run that never
  started is skipped, and a run still going counts as later than any run that ended."
  [runs]
  (let [executed (remove (fn [{:keys [status started-at]}]
                           (or (= "queued" status) (and (= "cancelled" status) (nil? started-at))))
                         (vals runs))]
    (last (sort-by (fn [{:keys [completed-at ordinal]}]
                     [(if completed-at (.toEpochMilli ^java.time.Instant completed-at) Long/MAX_VALUE) ordinal])
                   executed))))

(defn- running-tools
  "Return the tool calls in progress of the running runs of `model`."
  [{:keys [runs running-tools]}]
  (let [running (set (keys (active-runs runs)))]
    (filter (comp running :run) (vals running-tools))))

(defn- activity
  "Return what the agent does in `model` while `asking` questions are pending: `:working` in a
  tool call of a running run, `:thinking` otherwise in a running run, `:failed` when the run that ran
  last failed, else `:idle`. A pending question leaves the turn to the user, so it reads `:idle`."
  [{:keys [runs] :as model} asking]
  (cond
    (seq asking) :idle
    (seq (running-tools model)) :working
    (seq (active-runs runs)) :thinking
    (= "failed" (:status (latest-executed-run runs))) :failed
    :else :idle))

(defn- activity-event
  "Return the activity event of `model`: its state, the title of the tool call that started last
  while `:working`, and what it waits for from the user."
  [model asking]
  (let [state (activity model asking)]
    {:kind :activity :state state
     :label (when (= :working state) (:title (apply max-key #(or (:at %) 0) (running-tools model))))
     :needs (needs model)}))

(defn- queue-event
  "Return the queue event of `model`: whether T3 holds a queued run, as T3's clients read a held
  queue, and whether the run that ran last failed. T3 holds the queue after a provider failure and
  on Stop, and a message the user sends from a client releases it."
  [{:keys [runs]}]
  {:kind :queue
   :held? (boolean (some (fn [{:keys [status held?]}] (and held? (= "queued" status))) (vals runs)))
   :failed? (= "failed" (:status (latest-executed-run runs)))})

(defn- status-events
  "Return the activity event, the questions event, the queue event and the settings event of `model`."
  [model]
  (let [asking (pending-questions model)]
    [(activity-event model asking)
     {:kind :questions :pending asking}
     (queue-event model)
     (assoc (:settings model) :kind :settings)]))

(defn- snapshot-ends
  "Return a run-ended event for each run that `before` has under way and `after` has ended."
  [before after]
  (for [[id {:keys [status]}] (:runs after)
        :let [old (get-in before [:runs id :status])]
        :when (and old (not (ended-run-statuses old)) (ended-run-statuses status))]
    (run-ended-event id status)))

(defn- snapshot-event
  "Return the event of T3's snapshot `projection` of a thread, folded into `model`: the whole thread
  when `whole?`, else T3's window of it. Its records are built when the consumer reads them, not on
  the socket's thread."
  [model projection whole?]
  {:kind :snapshot :whole? whole? :records (delay (vec (projection-records model projection)))})

(defn- synchronized-event [{:keys [runs]}]
  {:kind :synchronized
   :runs (update-vals runs (comp boolean ended-run-statuses :status))})

(defn- origin-approvals
  "Return the approval records of `model` that ask about the tool call of turn item `item`, which may
  come after them."
  [{:keys [approval-items] :as model} {:keys [type nativeItemRef]}]
  (when-let [k (and (origin-kinds type) (native-key nativeItemRef))]
    (keep (fn [[id approval-item]]
            (when (= k (native-key (:nativeItemRef approval-item)))
              (approval-record model id)))
          approval-items)))

(defn- event-items
  "Return the bridge events of T3 event `event` of `model`, the model after it."
  [model {:keys [type payload]}]
  (case type
    "message.updated" (keep identity [(message-event model payload) (text-record payload)])
    ("run.created" "run.updated") (cons (run-record payload)
                                        (when (ended-run-statuses (:status payload))
                                          [(run-ended-event (:id payload) (:status payload))]))
    "turn-item.updated" (concat (keep identity [(step-record payload) (ask-record payload)
                                                (when (= "approval_request" (:type payload))
                                                  (approval-record model (:requestId payload)))])
                                (origin-approvals model payload))
    "runtime-request.updated" (keep identity [(approval-record model (:id payload))])
    "subagent.updated" [(subagent-record payload)]
    "provider-turn.updated" (keep #(usage-record model %) [payload])
    nil))

(defn- apply-stream-item
  "Fold one subscription item into `acc` (`:model`, `:cursor`, `:events`). The events keep T3's
  order, so a run ends after its messages."
  [{:keys [cursor] :as acc} {:keys [kind sequence event snapshotSequence projection]}]
  (case kind
    "snapshot" (let [model (projection-model projection)]
                 {:model model
                  :cursor snapshotSequence
                  :events (-> (:events acc)
                              (into (keep #(message-event model %)) (:messages projection))
                              (conj (snapshot-event model projection true))
                              (into (snapshot-ends (:model acc) model)))})
    "event" (if (and cursor (<= sequence cursor))
              acc
              (let [model (apply-event (:model acc) event)]
                (-> acc
                    (assoc :model model :cursor sequence)
                    (update :events into (event-items model event)))))
    "unknown-event" (assoc acc :cursor (max (or cursor 0) sequence))
    acc))

;; Socket and RPC framing (Effect RPC, JSON)

(defn- send-json!
  "Send `message` on `socket`. Return false when the socket is gone."
  [{:keys [send-lock]} socket message]
  (try (locking send-lock @(ws/send! socket (json/generate-string message)) true)
       (catch Exception _ false)))

(defn- interrupt!
  "Ask T3 to end stream `request-id` on `socket`, as Effect RPC clients do."
  [c socket request-id]
  (send-json! c socket {:_tag "Interrupt" :requestId request-id :interruptors []}))

(defn- failure-message [cause]
  (or (some (fn [{:keys [error defect]}]
              (or (:message error) (when (string? defect) defect) (some-> defect :message)))
            (if (sequential? cause) cause [cause]))
      "T3 failed the request"))

(defn- exit-result
  "Only a typed `Fail` in the cause is T3 refusing the request. An `Interrupt`
  or `Die` says nothing about whether a command took effect, so the caller
  treats it like a dropped socket and asks again under the same command id."
  [{:keys [exit]}]
  (let [cause (:cause exit)
        causes (if (sequential? cause) cause [cause])]
    (cond
      (= "Success" (:_tag exit)) {:value (:value exit)}
      (some #(= "Fail" (:_tag %)) causes) {:failure (failure-message cause)}
      :else {:unknown (failure-message cause)})))

(defn- await!
  "Wait until `ready?` holds of the client state, and return that state. Throw
  ex-info, naming `what`, when the client fails or closes, or at `deadline`."
  [{:keys [state]} what deadline ready?]
  (loop []
    (let [{:keys [fatal running] :as s} @state]
      (cond
        fatal (throw (ex-info fatal {}))
        (not running) (throw (ex-info (str what ": the T3 client is closed") {}))
        (> (now) deadline) (throw (ex-info (str what ": T3 is not reachable") {}))
        (ready? s) s
        :else (do (Thread/sleep 200) (recur))))))

(defn- rpc!
  "Call T3 RPC `method` with `payload`. Return its value.

  Wait for the socket when it is down, and send the request again when the
  socket drops before the answer; T3 commands carry ids, so a repeat is
  harmless. Throw ex-info when T3 fails the request, with `:refused true` and
  T3's `:message`, or stays unreachable."
  [{:keys [state ids] :as c} method payload]
  (let [deadline (+ (now) request-timeout-ms)]
    (loop []
      (let [{:keys [socket]} (await! c method deadline :socket)
            id (str (swap! ids inc))
            reply (promise)
            _ (swap! state assoc-in [:pending id] reply)
            sent? (send-json! c socket {:_tag "Request" :id id :tag method :payload payload :headers []})
            result (if sent? (deref reply (max 1 (- deadline (now))) ::timeout) ::lost)]
        (swap! state update :pending dissoc id)
        (cond
          (= ::timeout result) (throw (ex-info (str method ": T3 did not answer") {}))
          (or (= ::lost result) (contains? result :unknown)) (do (Thread/sleep 200) (recur))
          (contains? result :failure) (throw (ex-info (str method ": " (:failure result))
                                                      {:refused true :message (:failure result)}))
          :else (:value result))))))

(defn- hang-up!
  "Drop the current socket, if any; the connection loop then reconnects or ends."
  [{:keys [state]}]
  (let [{:keys [socket closed]} @state]
    (some-> closed (deliver true))
    (when socket (try (ws/abort! socket) (catch Exception _ nil)))))

(defn- deliver-chunk!
  "Fold a chunk of thread `thread-id`'s subscription into its model. The `synchronized` item marks
  the model caught up with T3 on this socket."
  [{:keys [state]} thread-id values]
  (when-let [{before :model :keys [cursor on-events]} (get-in @state [:subs thread-id])]
    (let [before (or before empty-model)
          {:keys [model cursor events]} (reduce apply-stream-item
                                                {:model before :cursor cursor :events []}
                                                values)
          synced? (some #(= "synchronized" (:kind %)) values)]
      ;; A thread [[unfollow!]] dropped meanwhile stays dropped.
      (swap! state #(if (contains? (:subs %) thread-id)
                      (cond-> (update-in % [:subs thread-id] assoc :model model :cursor cursor)
                        synced? (update :synced conj thread-id))
                      %))
      (on-events (cond-> (-> events (into (receipt-events before model)) (into (status-events model)))
                   synced? (conj (synchronized-event model)))
                 cursor))))

(defn- on-message [{:keys [state log] :as c} socket raw]
  (swap! state assoc :heard (now))
  (try
    (doseq [{:keys [requestId] :as m} (let [x (json/parse-string raw true)] (if (sequential? x) x [x]))]
      (case (:_tag m)
        "Chunk" (let [stream (get-in @state [:streams requestId])]
                  (cond
                    (string? stream) (do (deliver-chunk! c stream (:values m))
                                         (send-json! c socket {:_tag "Ack" :requestId requestId}))
                    ;; Each value is T3's whole list of tasks; the last is the current one.
                    (= ::tasks stream) (do ((:on-tasks @state) (mapv task-record (:tasks (last (:values m)))))
                                           (send-json! c socket {:_tag "Ack" :requestId requestId}))
                    ;; A one-time read needs only the first chunk, which holds the snapshot.
                    (map? stream) (do (swap! state update :streams dissoc requestId)
                                      (deliver (:once stream) (:values m))
                                      (interrupt! c socket requestId))))
        "Exit" (let [stream (get-in @state [:streams requestId])]
                 (cond
                   (get-in @state [:pending requestId]) (deliver (get-in @state [:pending requestId]) (exit-result m))
                   (map? stream) (do (swap! state update :streams dissoc requestId)
                                     (deliver (:once stream) (exit-result m)))
                   (or (string? stream) (= ::tasks stream))
                   (do (log "T3 ended the subscription of" (if (string? stream) stream "the scheduled tasks")
                            (str (exit-result m)) "; reconnecting")
                       (hang-up! c))))
        "Ping" (send-json! c socket {:_tag "Pong"})
        "Defect" (log "T3 RPC defect:" (str (:defect m)))
        nil))
    (catch Exception e
      (log "T3 message handling failed:" (ex-message e))
      (hang-up! c))))

(defn- handshake-status
  "Return the HTTP status that refused a WebSocket handshake failure `e`, or nil."
  [e]
  (some #(some->> (ex-message %) (re-find #"status code (\d+)") second parse-long)
        (take-while some? (iterate ex-cause e))))

(defn- open-socket!
  "Open the T3 socket. Return `{:socket :closed}`; `closed` is delivered when it closes.
  Throw ex-info with `:status` when T3 refuses the handshake."
  [{:keys [ws-url state] :as c}]
  (let [closed (promise)
        buffer (StringBuilder.)
        socket (try
                 (ws/websocket {:uri ws-url
                                :headers {"Authorization" (str "Bearer " (:token @state))}
                                :on-message (fn [socket data last?]
                                              (.append buffer (str data))
                                              (when last?
                                                (let [raw (str buffer)]
                                                  (.setLength buffer 0)
                                                  (on-message c socket raw))))
                                :on-close (fn [_ _ _] (deliver closed true))
                                :on-error (fn [_ _] (deliver closed true))})
                 (catch Exception e
                   (throw (ex-info (str "T3 refused the connection: " (ex-message e))
                                   {:status (handshake-status e)} e))))]
    {:socket socket :closed closed}))

(defn- subscribe-thread! [{:keys [state ids] :as c} socket thread-id]
  (let [{:keys [model cursor]} (get-in @state [:subs thread-id])]
    ;; A resume replays only events, so a new process first learns the thread's runs, messages and questions.
    (when (and cursor (nil? model))
      (let [projection (rpc! c "orchestration.getThreadProjection" {:threadId thread-id})
            model (projection-model projection)]
        (swap! state assoc-in [:subs thread-id :model] model)
        ((get-in @state [:subs thread-id :on-events])
         (-> (vec (receipt-events empty-model model)) (conj (snapshot-event model projection false)) (into (status-events model)))
         cursor)))
    (let [id (str (swap! ids inc))]
      (swap! state assoc-in [:streams id] thread-id)
      (send-json! c socket {:_tag "Request" :id id :tag "orchestration.subscribeThread"
                            :payload (cond-> {:threadId thread-id :requestCompletionMarker true}
                                       cursor (assoc :afterSequence cursor))
                            :headers []}))))

(defn- connection!
  "Hold one socket to T3 until it drops. Mint a token first when there is none.
  Call `on-open` once the subscriptions are sent."
  [{:keys [state ids] :as c} on-open]
  (when-not (:token @state) (mint! c))
  (let [{:keys [socket closed]} (open-socket! c)]
    (swap! state assoc :socket socket :closed closed :heard (now) :streams {} :synced #{})
    (try
      (doseq [thread-id (keys (:subs @state))]
        (subscribe-thread! c socket thread-id))
      (when (:on-tasks @state)
        (let [id (str (swap! ids inc))]
          (swap! state assoc-in [:streams id] ::tasks)
          (send-json! c socket {:_tag "Request" :id id :tag "scheduledTasks.subscribe" :payload {} :headers []})))
      (on-open)
      (loop []
        (when (and (:running @state) (= ::tick (deref closed ping-interval-ms ::tick)))
          (if (> (- (now) (:heard @state)) silence-limit-ms)
            (hang-up! c)
            (do (send-json! c socket {:_tag "Ping"}) (recur)))))
      (finally
        (let [[{:keys [streams]} {:keys [pending]}] (swap-vals! state assoc :socket nil :closed nil :streams {} :synced #{})]
          (doseq [[_ reply] pending] (deliver reply ::lost))
          (doseq [[_ stream] streams :when (map? stream)] (deliver (:once stream) ::lost)))
        (try (ws/abort! socket) (catch Exception _ nil))))))

(defn- protocol-refused-message []
  (str "T3 refused orchestration protocol " protocol-version " (HTTP 426): this T3 server's version "
       "does not match the bridge, which was built for T3 " tested-version ". Update the bridge."))

(defn- supervise!
  "Keep a socket to T3 open while the client runs. Deliver the first attempt's
  outcome to `first-attempt`: `:connected` or the exception."
  [{:keys [state log] :as c} first-attempt]
  (loop [backoff 500]
    (when (:running @state)
      (let [outcome (try (connection! c #(deliver first-attempt :connected)) :connected
                         (catch Exception e e))
            status (:status (ex-data outcome))]
        (deliver first-attempt outcome)
        (cond
          (not (:running @state)) nil
          (= :connected outcome) (do (log "T3 connection closed; reconnecting") (Thread/sleep 500) (recur 500))
          (= 426 status) (let [message (protocol-refused-message)]
                           (log message)
                           (swap! state assoc :fatal message)
                           (doseq [{:keys [on-events]} (vals (:subs @state))]
                             (on-events [{:kind :failed :message message}] nil)))
          (= 401 status) (do (swap! state assoc :token nil) (Thread/sleep backoff) (recur (min max-backoff-ms (* 2 backoff))))
          :else (do (log "T3 connection failed:" (ex-message outcome))
                    (Thread/sleep backoff)
                    (recur (min max-backoff-ms (* 2 backoff)))))))))

;; Public API

(defn subscribe!
  "Follow thread `thread-id` from `cursor`, a value [[subscribe!]] handed out
  before, or nil to start from the thread's beginning. Call before [[start!]].

  `on-events` gets `[events cursor]` for each batch, in order, on the client's
  socket thread. Persist `cursor` once the events are handled. Events:

  | Event | Meaning |
  |-------|---------|
  | `{:kind :message :id :role :text :turn :during}` | A finished message; `:role` is `:user` or `:agent`; `:turn` is the run that carries it, shared by a user message and the agent messages that answer it. A user message has `:during`, the run that was running when T3 took it, or nil; the run it starts began later. The same message can come again. |
  | `{:kind :receipt :id :read?}` | User message `:id` is in the thread; `:read?` once the agent has it, false while it waits in T3's queue or as a steer the agent has not taken. Sent when it changes. |
  | `{:kind :activity :state :label :needs}` | What the agent does: `:thinking`, `:working` in a tool call, `:failed` after a failed run until the next run starts, or `:idle`. `:label` is the title of the tool call that started last while `:working`; `:needs` is `\"approval\"` while an approval or a secret, link, handoff or feedback request waits, `\"answer\"` while a question waits, else nil. Sent after every batch. |
  | `{:kind :questions :pending}` | Every pending question request, each `{:id :questions}`; each question has `:id`, `:question`, `:options` (`:label`, `:value`) and `:multi-select?`. Sent after every batch. A request missing from it is resolved, expired or cancelled. |
  | `{:kind :queue :held? :failed?}` | Whether T3 holds queued runs until the user sends a message, and whether the run that ran last failed. Sent after every batch. |
  | `{:kind :settings :model :runtime-mode}` | The model and runtime mode the thread runs its next turn with, nil until known. Sent after every batch. |
  | `{:kind :run-ended :run :completed?}` | Run `:run` ended, `:completed?` or else failed, interrupted or cancelled. It comes after the run's messages. It can come again, and does not come for a run that ended before the client followed it, or while a snapshot replaced the events it missed. |
  | `{:kind :snapshot :whole? :records}` | T3's snapshot of the thread: the whole thread when `:whole?`, else the window T3 shows of it on a resume. `:records` is a delay of its activity records, below; dereference it off the socket's thread. |
  | `{:kind :synchronized :runs}` | The client caught the thread up with T3, as of the events before it, once after each connect. `:runs` maps each run of the thread to whether it has ended. |
  | `{:kind :failed :message}` | The client gave up on T3 for good; `cursor` is nil. |

  The activity records, which describe the thread's runs, come one at a time as T3 changes them, and
  all at once in a `:snapshot`. Each can come again, also unchanged:

  | Record | Meaning |
  |--------|---------|
  | `{:kind :run :id :ordinal :status :requested-at :started-at :ended-at :message-id :model :task}` | A run. `:status` is `queued`, `running`, `completed`, `failed` or `stopped`; times are epoch ms; `:message-id` is the T3 user message that started it. In a delegated task's thread, `:task` is the follow-up task the run works on, or nil for the thread's original task. |
  | `{:kind :run-text :run :message-id :role :text :at :origin}` | A finished user or agent message of run `:run`. A user message has `:origin`: `you`, `scheduled`, `wake` (T3 or a finished task woke the agent) or `agent`. |
  | `{:kind :step :run :id :ordinal :updated :step}` | A tool call, as T3 last updated it at `:updated`. `:step` is `{:id :kind :status :title :detail :at}`; `:kind` is `command`, `edit`, `search`, `web`, `tool` or `subagent`; `:status` as for a run, but `running` while in progress; `:title` has at most [[max-title]] characters. `:run` is nil in a native subagent's thread. |
  | `{:kind :subagent :run :id :origin :child-thread :title :model :status :at :updated :workflow-tokens}` | A subagent of run `:run`, as T3 last updated it at `:updated`: `:origin` `native` or `delegated`; `:status` as for a run; its steps are the steps of `:child-thread`, for a delegated task those of the runs that work on it. |
  | `{:kind :usage :run :turn :at :input :output :cached :partial?}` | The tokens of one provider turn that started at `:at`: new input (cache writes count as new), output and cache reads. A turn that ended without counts comes with none, `:partial?`. |
  | `{:kind :approval :id :run :approval-kind :status :choice :created-at :decided-at :prompt :reason :why :app :push-hooks :file :label :url :choices :live?}` | A request for the user's approval, sent once T3 has sent all of it. `:approval-kind` is `command` or `edit` when it asks about a command or file change the client has seen, `push_hooks` (T3's own request to run a repository's push hooks, `:push-hooks` `{:branch :files :commands}`), `mcp` (an MCP server's, `:app`), `read` or `permission`, which includes a command or file change request whose tool call is not a command or file change, answered with [[respond!]] while `:live?`, else `secret`, `link`, `handoff` or `feedback`, which carry `:label`, `:reason` and `:url` and are answered in T3 only. `:status` is `pending`, `allowed` (`:choice` `once`, `session` or `always`), `denied`, `cancelled` or `expired`, and for the others `saved`, `linked`, `accepted`, `sent` or `failed`. `:why` is `ask_rule` or `provider_check` when the request came despite full access. `:file` is the path of an `edit`'s file change as its tool call names it. `:choices` lists `{:choice :label}` as T3 offers them, of the one-off choices `once` and `deny`. |"
  [{:keys [state]} thread-id cursor on-events]
  (swap! state assoc-in [:subs thread-id] {:cursor cursor :model nil :on-events on-events}))

(defn watch-tasks!
  "Call `on-tasks` with every scheduled task T3 has, as a list of task records, on each connect and
  whenever one changes, on the client's socket thread. Call before [[start!]]. A task record:

  `{:id :title :prompt :kind :schedule :state :enabled? :thread :next-run-at :last-run-at :last-status
  :last-error :run-count :thread-mode}`. `:kind` is `interval`, `fixed_time`,
  `once` or `webhook`; `:schedule` says when it runs, such as \"every day at 06:00\"; `:state` is
  `active`, `paused` or `completed` (a one-time task that ran); `:thread` is the thread it runs in,
  or nil; times are epoch ms; `:last-status` is `never`, `running`, `succeeded` or `failed`."
  [{:keys [state]} on-tasks]
  (swap! state assoc :on-tasks on-tasks))

(defn task-action!
  "Act on scheduled task `id`: `:run` it now, `:pause` or `:resume` it, or `:delete` it. Return its
  task record as T3 has it after, or nil once deleted. Throw ex-info, with `:refused true` and T3's
  `:message` when T3 refuses."
  [c id action]
  (case action
    :run (task-record (:task (rpc! c "scheduledTasks.runNow" {:id id})))
    :pause (task-record (:task (rpc! c "scheduledTasks.setEnabled" {:id id :enabled false})))
    :resume (task-record (:task (rpc! c "scheduledTasks.setEnabled" {:id id :enabled true})))
    :delete (do (rpc! c "scheduledTasks.delete" {:id id}) nil)))

(defn follow!
  "Follow thread `thread-id` from its beginning while the client runs, like [[subscribe!]] but at any
  time, until [[unfollow!]]. `on-events` gets `[events cursor]` as for [[subscribe!]]. Following a
  thread the client follows already changes nothing."
  [{:keys [state] :as c} thread-id on-events]
  (let [[old] (swap-vals! state #(if (contains? (:subs %) thread-id)
                                   %
                                   (assoc-in % [:subs thread-id] {:cursor nil :model nil :on-events on-events})))]
    (when-not (contains? (:subs old) thread-id)
      (when-let [socket (:socket @state)]
        (subscribe-thread! c socket thread-id)))))

(defn unfollow!
  "Stop following thread `thread-id`, which [[follow!]] followed."
  [{:keys [state] :as c} thread-id]
  (let [[old] (swap-vals! state (fn [s] (-> s
                                            (update :subs dissoc thread-id)
                                            (update :synced disj thread-id)
                                            (update :streams #(into {} (remove (comp #{thread-id} val)) %)))))]
    (when-let [socket (:socket old)]
      (doseq [[id stream] (:streams old) :when (= thread-id stream)]
        (interrupt! c socket id)))))

(defn thread-records
  "Return the activity records of thread `thread-id`, as [[subscribe!]] describes them, read once from
  T3's whole snapshot of the thread. Throw ex-info when T3 refuses or does not answer within
  `timeout-ms`; T3 is then told to drop the read."
  [{:keys [state ids] :as c} thread-id timeout-ms]
  (let [deadline (+ (now) timeout-ms)]
    (loop []
      (let [{:keys [socket]} (await! c "orchestration.subscribeThread" deadline :socket)
            id (str (swap! ids inc))
            values (promise)
            _ (swap! state assoc-in [:streams id] {:once values})
            sent? (send-json! c socket {:_tag "Request" :id id :tag "orchestration.subscribeThread"
                                        :payload {:threadId thread-id :requestCompletionMarker true} :headers []})
            result (if sent? (deref values (max 1 (- deadline (now))) ::timeout) ::lost)]
        (swap! state update :streams dissoc id)
        (cond
          (= ::timeout result) (do (interrupt! c socket id)
                                   (throw (ex-info (str "Reading " thread-id ": T3 did not answer in time") {})))
          (= ::lost result) (do (Thread/sleep 200) (recur))
          (map? result) (throw (ex-info (str "Reading " thread-id ": " (or (:failure result) (:unknown result))) {:refused true}))
          :else (if-let [{:keys [projection]} (some #(when (= "snapshot" (:kind %)) %) result)]
                  (vec (projection-records (projection-model projection) projection))
                  []))))))

(defn start!
  "Connect to T3 in the background and keep reconnecting. Return `c`.

  Throw ex-info when T3 refuses the bridge's protocol version, which no retry fixes."
  [{:keys [state] :as c}]
  (let [first-attempt (promise)]
    (swap! state assoc :supervisor (future (supervise! c first-attempt)))
    (when (= 426 (:status (ex-data (deref first-attempt 30000 nil))))
      (throw (ex-info (protocol-refused-message) {})))
    c))

(defn close!
  "Disconnect and revoke every T3 session this client minted. Failures are ignored."
  [{:keys [bin state] :as c}]
  (let [{:keys [sessions supervisor]} (swap! state assoc :running false)]
    (hang-up! c)
    (some-> supervisor (deref 5000 nil))
    (doseq [id sessions :when id]
      ;; No shutdown hook: this runs inside the bridge's own shutdown hook.
      (try (process/shell {:out :string :err :string :continue true :shutdown nil} bin "auth" "session" "revoke" id)
           (catch Exception _ nil)))
    (swap! state assoc :sessions [] :token nil)))

(defn- dispatch! [c command]
  (rpc! c "orchestration.dispatchCommand" command))

(defn- upload! [{:keys [url] :as c} {:keys [name mime path]}]
  (let [file (java.io.File. (str path))
        size (.length file)
        kind (if (and (image-mime-types mime) (<= size max-image-bytes)) "image" "file")
        _ (when (> size max-file-bytes)
            (throw (ex-info (str name " is larger than T3 accepts") {:refused true})))
        {:keys [attachmentId relativeUrl]}
        (rpc! c "attachments.createUploadUrl" {:type kind :name name :mimeType mime :sizeBytes size})
        response (http/post (str url relativeUrl)
                            {:headers {"content-type" mime} :body file :timeout 60000 :throw false})]
    (when-not (<= 200 (:status response) 299)
      (throw (ex-info (str "Upload of " name " failed with HTTP " (:status response))
                      {:refused (< (:status response) 500)})))
    {:type kind :id attachmentId :name name :mimeType mime :sizeBytes size}))

(defn- unarchive!
  "Unarchive thread `thread-id`. T3 starts no queued run of an archived thread,
  so a message queued there would never reach the agent. A refusal means the
  thread is no longer archived."
  [c thread-id id]
  (try (dispatch! c {:type "thread.unarchive" :commandId (str "dots-unarchive:" id) :threadId thread-id})
       (catch clojure.lang.ExceptionInfo e
         (when-not (:refused (ex-data e)) (throw e)))))

(defn- has-attachment?
  "Whether T3 still has attachment `id`, asked as T3's mobile app asks before it
  reuses an upload. T3 refusing the question counts as no."
  [c id]
  (try (rpc! c "assets.createUrl" {:resource {:_tag "attachment" :attachmentId id}})
       true
       (catch clojure.lang.ExceptionInfo e
         (if (:refused (ex-data e)) false (throw e)))))

(defn attach!
  "Return T3's attachment for `file`, a map of `:name`, `:mime` and the `:path`
  of the bytes: `known`, an attachment this returned for the same file before,
  while T3 still has it, else a new upload of the file. T3 drops an upload
  unclaimed for a day, and moves it into the thread when a message claims it.
  Throw ex-info, with `:refused true` when T3 refused the file."
  [c file known]
  (if (and known (has-attachment? c (:id known)))
    known
    (upload! c file)))

(defn send-message!
  "Send a user message to thread `thread-id`: `text` and `attachments`, values
  of [[attach!]]. `id` becomes the message's id in T3, so the message comes
  back from [[subscribe!]] under it; a repeated `id` sends once. An archived
  thread is unarchived first, as T3's own apps only send to live threads; the
  bridge decides once T3 has caught the thread up, so an archive made while T3
  was away counts. Throw ex-info, with `:refused true` when T3 refused the
  message rather than could not be reached."
  [c thread-id {:keys [id text attachments]}]
  (let [{:keys [subs]} (await! c "message.dispatch" (+ (now) request-timeout-ms)
                               #(and (:socket %) (contains? (:synced %) thread-id)))]
    (when (get-in subs [thread-id :model :archived?])
      (unarchive! c thread-id id))
    ;; With `auto`, T3 picks from its own state: start a turn when idle, steer the running turn,
    ;; and queue while a turn starts or stops, where a steer would be refused.
    (dispatch! c {:type "message.dispatch" :commandId (str "dots:" id) :threadId thread-id
                  :messageId id :text (or text "") :attachments attachments
                  :createdBy "user" :creationSource "mobile"
                  :dispatchMode {:type "start_immediately"} :deliveryIntent "auto"})))

(defn answer!
  "Answer question request `request-id` of thread `thread-id` with `answers`, a
  map of question id to answer. `id` names this answer; a repeated `id` answers once."
  [c thread-id {:keys [id request-id answers]}]
  (dispatch! c {:type "runtime-request.respond" :commandId (str "dots-answer:" id) :threadId thread-id
                :requestId request-id :answers answers}))

(defn respond!
  "Answer approval request `request-id` of thread `thread-id` with the phone's `choice`, one of
  [[decisions]]. `command-id` names this answer; a repeated `command-id` answers once.
  Throw ex-info, with `:refused true` when T3 refused it, such as for a request no longer pending."
  [c thread-id {:keys [request-id choice command-id]}]
  (dispatch! c {:type "runtime-request.respond" :commandId command-id :threadId thread-id
                :requestId request-id :decision (decisions choice)}))

(defn- latest-run [runs]
  (some->> (seq runs) (apply max-key (comp #(or % 0) :ordinal val)) key))

(defn active-run
  "Return the id of the run thread `thread-id` runs now, as far as the client has followed the
  thread, or nil. Of several, the latest, as T3's own Stop picks."
  [{:keys [state]} thread-id]
  (latest-run (active-runs (get-in @state [:subs thread-id :model :runs]))))

(defn following?
  "Return true when the client follows thread `thread-id` live: its socket is up and has caught the
  thread up with T3. While not, the thread's runs are as the client last saw them."
  [{:keys [state]} thread-id]
  (let [{:keys [socket synced]} @state]
    (boolean (and socket (contains? synced thread-id)))))

(defn known-run?
  "Return true when the client has seen run `run-id` in thread `thread-id`."
  [{:keys [state]} thread-id run-id]
  (contains? (get-in @state [:subs thread-id :model :runs]) run-id))

(defn running-run
  "Return the id of the run thread `thread-id` runs now and that has started, so its agent works,
  as far as the client has followed the thread, or nil."
  [{:keys [state]} thread-id]
  (latest-run (filter (comp :started-at val) (active-runs (get-in @state [:subs thread-id :model :runs])))))

(defn stop!
  "Stop run `run-id` of thread `thread-id` as T3's Stop does, and no other run:
  T3 refuses once that run has ended. `command-id` names this stop; a repeated
  `command-id` stops once."
  [c thread-id {:keys [run-id command-id]}]
  ;; `thread.stop` takes no run and stops whatever runs when T3 gets it. It interrupts that run with
  ;; this command and `holdQueue`, which holds the runs queued before the stop.
  (dispatch! c {:type "run.interrupt" :commandId command-id :threadId thread-id :runId run-id
                :holdQueue true :reason "Stopped from the phone"}))
