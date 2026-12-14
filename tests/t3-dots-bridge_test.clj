#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns t3-dots-bridge.bridge-test
  "The bridge as the phone and a T3 agent see it: a real WebSocket client on
  one side, over TCP or a Unix socket, a fake T3 WebSocket RPC server and a
  fake `t3` CLI on the other."
  (:require [babashka.fs :as fs]
            [babashka.http-client :as http-client]
            [babashka.process :as process]
            [babashka.http-client.websocket :as ws]
            [babashka.sqlite :as sqlite]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing use-fixtures]]
            [org.httpkit.server :as http]
            [t3-dots-bridge.core :as bridge]
            [t3-dots-bridge.dots :as dots]
            [t3-dots-bridge.html :as html]
            [t3-dots-bridge.push :as push]
            [t3-dots-bridge.runs :as runs]
            [t3-dots-bridge.store :as store]
            [t3-dots-bridge.t3 :as t3])
  (:import [java.net ServerSocket StandardProtocolFamily URI URLDecoder UnixDomainSocketAddress]
           [java.nio ByteBuffer]
           [java.nio.channels ServerSocketChannel SocketChannel]
           [java.security KeyFactory KeyPairGenerator Signature]
           [java.security.spec ECGenParameterSpec PKCS8EncodedKeySpec X509EncodedKeySpec]
           [java.util Arrays Base64]
           [javax.crypto Cipher KeyAgreement Mac]
           [javax.crypto.spec GCMParameterSpec SecretKeySpec]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(defn- reserve-port
  "Return a socket bound to a free loopback port that does not listen: connecting to the port is refused,
  and no other process can bind it, but a server of ours can listen on it."
  ^java.net.Socket []
  (doto (java.net.Socket.)
    (.setReuseAddress true)
    (.bind (java.net.InetSocketAddress. "127.0.0.1" 0))))

(defn- b64 [^bytes bs] (.encodeToString (Base64/getEncoder) bs))
(defn- unb64 [s] (.decode (Base64/getDecoder) (str s)))

;; Fake T3: one thread behind the WebSocket RPC, upload URLs, and a fake CLI.

(def thread-id "mcp:test-thread")

(defn- fake-t3-state []
  (atom {:events [] :sequence 100 :channels {} :uploads {} :commands [] :sends [] :attachment-sends []
         :archived? false :receipts #{} :queued [] :held #{} :dropped-steers [] :drops-steers? false :untaken-steers []
         :in-tool-call? false :answers [] :failing-answers 0 :interrupted [] :stopping? false :rejected #{}
         :tokens-seen #{} :interrupted-streams [] :decisions []
         :subscriptions [] :down? false :refuse-protocol? false :withhold-answer-replies? false
         :interrupt-answer-replies 0 :withhold-stop-replies? false :withhold-dispatch-replies 0
         :hold-dispatch-replies? false :held-replies []
         :hold-reads-of #{} :held-reads {} :refuse-reads-of #{} :projection-window nil
         :tasks [] :task-streams #{} :task-calls [] :acks []}))

(def ^:private fake-lock (Object.))

(defn- frame! [ch message] (http/send! ch (json/generate-string message)))

(defn- emit-in!
  "Append a T3 domain event of thread `thread` and stream it to every subscription of that thread."
  [state thread type payload]
  (locking fake-lock
    (let [{:keys [sequence channels]} (swap! state update :sequence inc)
          item {:kind "event" :sequence sequence
                :event {:id (str "event-" sequence) :threadId thread :type type :payload payload
                        :occurredAt "2026-12-13T00:00:00.000Z"}}]
      (swap! state update :events conj item)
      (doseq [[ch streams] channels
              [request-id subscribed] streams :when (= thread subscribed)]
        (frame! ch {:_tag "Chunk" :requestId request-id :values [item]})))))

(defn- emit!
  "Append a T3 domain event of the main thread and stream it to its subscriptions."
  [state type payload]
  (emit-in! state thread-id type payload))

(defn- of-thread [thread events]
  (filterv #(= thread (get-in % [:event :threadId])) events))

(defn- projection
  "Fold the event log of thread `thread`, by default the main thread, into the parts of a thread
  projection the bridge reads."
  ([events] (projection thread-id events))
  ([thread events]
   (let [upsert (fn [records record] (if-let [i (first (keep-indexed #(when (= (:id record) (:id %2)) %1) records))]
                                       (assoc records i record)
                                       (conj records record)))
         key-of {"message.updated" :messages "run.created" :runs "run.updated" :runs
                 "runtime-request.updated" :runtimeRequests "turn-item.updated" :turnItems
                 "subagent.updated" :subagents "provider-turn.updated" :providerTurns
                 "run-attempt.created" :attempts "run-attempt.updated" :attempts}]
     (reduce (fn [p {{:keys [type payload]} :event}]
               (cond
                 (key-of type) (update p (key-of type) upsert payload)
                 (str/starts-with? type "thread.") (update p :thread merge payload)
                 :else p))
             {:thread {:id thread :archivedAt nil :modelSelection {:instanceId "claudeAgent" :model "claude-opus-5-5"}
                       :runtimeMode "full-access"}
              :messages [] :runs [] :runtimeRequests [] :turnItems []
              :subagents [] :providerTurns [] :attempts []}
             (of-thread thread events)))))

(declare clock)

(defn agent-says!
  "Have the agent write `text` in run `run-id`, by default a run of its own."
  ([state text] (agent-says! state text "run-x"))
  ([state text run-id]
   (emit! state "message.updated" {:id (str "msg-" (random-uuid)) :role "assistant" :runId run-id
                                   :text text :streaming false :attachments [] :createdAt (clock state)})))

(defn user-types-in-t3!
  "Have the user type `text` in T3's own UI, as message `message-id` under run `run-id`, by default
  the run of a turn of its own."
  ([state text] (user-types-in-t3! state text (str "msg-" (random-uuid)) (str "run-" (random-uuid))))
  ([state text message-id run-id]
   (emit! state "message.updated" {:id message-id :role "user" :runId run-id
                                   :text text :streaming false :attachments [] :createdAt (clock state)})))

(defn- run-event!
  "Emit run `run-id`, which carries user message `message-id`, in `status`, with the run fields
  `extra`. Like T3, number runs in the order they are created, stamp `startedAt` once the run has
  started running, and `completedAt` once it has ended."
  ([state type run-id message-id status] (run-event! state type run-id message-id status nil))
  ([state type run-id message-id status extra]
   (let [ordinal (get-in (swap! state update-in [:ordinals run-id] #(or % (inc (count (:ordinals @state)))))
                         [:ordinals run-id])
         started? (not (#{"queued" "preparing" "starting"} status))
         ended? (#{"completed" "interrupted" "failed" "cancelled"} status)
         started-at (when started?
                      (let [at (clock state)]
                        (get-in (swap! state update-in [:started-at run-id] #(or % at)) [:started-at run-id])))]
     (emit! state type (merge {:id run-id :ordinal ordinal :status status :userMessageId message-id
                               :modelSelection {:instanceId "claudeAgent" :model "claude-opus-5-5"}
                               :requestedAt (clock state) :startedAt started-at
                               :completedAt (when ended? (clock state))}
                              extra))
     ;; The tests run the live run again after it ended, as a new run under the same id.
     (when ended? (swap! state update :started-at dissoc run-id)))))

(declare queue-turn! run-turn!)

(defn- hold-queue!
  "Hold every queued run, as T3 does after a provider failure (orchestration-v2/Orchestrator.ts:2817
  in v0.1.15-nightly.20261206.5812) and on a Stop that holds the queue (Orchestrator.ts:14645)."
  [state]
  (doseq [[run-id {:keys [messageId]}] (:queued @state)
          :when (not (contains? (:held @state) run-id))]
    (swap! state update :held conj run-id)
    (run-event! state "run.updated" run-id messageId "queued" {:queueHeld true})))

(defn- release-queue!
  "Release every held run, as T3 does when the user sends a message from a client that starts or
  queues a run (Orchestrator.ts:8635). Return whether any was held."
  [state]
  (let [[{:keys [held queued]}] (swap-vals! state assoc :held #{})]
    (doseq [[run-id {:keys [messageId]}] queued :when (contains? held run-id)]
      (run-event! state "run.updated" run-id messageId "queued" {:queueHeld false}))
    (boolean (seq held))))

(defn- run-queue!
  "Run the queued turns T3 does not hold, in order, unless the thread is archived: T3 starts no
  queued run of an archived thread, and unarchiving it does not start one either."
  [state]
  (when-not (:archived? @state)
    (let [[{:keys [queued held]}] (swap-vals! state update :queued (partial filterv (comp (:held @state) first)))]
      (run! (fn [[run-id command]] (run-turn! state run-id command))
            (remove (comp held first) queued)))))

(defn- run-is!
  "Set the live run's `status`. When it ends, a Stop is done, and T3 requeues the steers the agent
  dropped, holds the queue when `hold?`, then runs the queued turns it does not hold."
  ([state status] (run-is! state status false))
  ([state status hold?]
   (run-event! state "run.updated" "run-live" "msg-live" status)
   (when (#{"completed" "interrupted" "failed" "cancelled"} status)
     (let [[{:keys [dropped-steers]}] (swap-vals! state assoc :dropped-steers [] :stopping? false)]
       (run! #(queue-turn! state %) dropped-steers))
     (when hold? (hold-queue! state))
     (run-queue! state))))

(defn- run-fails!
  "Fail the live run with a root provider failure of `failure-class`, such as `provider_error`, or
  with none when nil. T3 holds the queue only after a classified failure other than
  `validation_error` (Orchestrator.ts:2817)."
  [state failure-class]
  (run-is! state "failed" (and (some? failure-class) (not= "validation_error" failure-class))))

(defn- archive-in-t3!
  "Archive the thread at the desk, in T3's own UI."
  [state]
  (swap! state assoc :archived? true)
  (emit! state "thread.archived" {:id thread-id :archivedAt "2026-12-13T00:00:02.000Z"}))

(defn- ask! [state request-id questions]
  (emit! state "turn-item.updated" {:id (str "item-" request-id) :type "user_input_request"
                                    :requestId request-id :questions questions})
  (emit! state "runtime-request.updated" {:id request-id :kind "user_input" :status "pending"}))

(defn- answer-in-t3!
  "Answer question request `request-id` at the desk, in T3's own UI."
  [state request-id]
  (emit! state "runtime-request.updated" {:id request-id :kind "user_input" :status "resolved"}))

(defn- provider-gets!
  "Record that the agent got message `command`, with the bytes of its uploads."
  [state {:keys [text attachments]}]
  (let [files (mapv #(assoc % :bytes (get-in @state [:uploads (:id %) :bytes])) attachments)]
    (if (seq files)
      (swap! state update :attachment-sends conj {:message text :files files})
      (swap! state update :sends conj text))
    files))

(def ^:private t3-epoch
  "When the fake T3's clock starts: now, so that its runs are recent enough for the model to title."
  (System/currentTimeMillis))

(defn- clock
  "Return a T3 timestamp that moves with the fake's event sequence."
  [state]
  (str (java.time.Instant/ofEpochMilli (+ t3-epoch (:sequence @state)))))

(defn- message-joins!
  "Put message `command` in the thread under run `run-id`, as T3 does when it takes it: the message,
  then its turn item, which T3 writes completed even for a steer the agent does not have yet."
  [state run-id intent {:keys [messageId text attachments]}]
  (emit! state "message.updated" {:id messageId :role "user" :runId run-id :text text :streaming false
                                  :attachments attachments :createdAt (clock state)})
  (let [at (clock state)]
    (emit! state "turn-item.updated" {:id (str "item-" messageId) :type "user_message" :messageId messageId
                                      :runId run-id :inputIntent intent :status "completed"
                                      :startedAt at :completedAt at :updatedAt at})))

(defn- steer-is!
  "Report the provider's state of steer `message-id` as T3 does: its turn item goes `pending` while
  the agent has not taken it, and `completed`, stamped now, once it has."
  [state message-id status]
  (let [item (some #(when (= message-id (:messageId %)) %) (:turnItems (projection (:events @state))))
        at (clock state)]
    (emit! state "turn-item.updated" (assoc item :status status :updatedAt at
                                            :completedAt (when (= "completed" status) at)))))

(defn- tool-call-is!
  "Report the live run's shell command `item-id` in `status`, as T3 reports a tool call."
  [state item-id status]
  (emit! state "turn-item.updated" {:id item-id :type "command_execution" :runId "run-live" :input "ls"
                                    :status status :startedAt (clock state) :updatedAt (clock state)}))

(defn agent-takes-steers!
  "The agent, done with its tool call, takes the steers that waited for it."
  [state]
  (let [[{:keys [untaken-steers]}] (swap-vals! state assoc :untaken-steers [] :in-tool-call? false)]
    (doseq [{:keys [messageId] :as command} untaken-steers]
      (provider-gets! state command)
      (steer-is! state messageId "completed"))))

(defn- run-turn!
  "Run the created run `run-id` of message `command`: it starts and the agent echoes the message."
  [state run-id {:keys [messageId text] :as command}]
  (let [files (provider-gets! state command)]
    (run-event! state "run.updated" run-id messageId "running")
    (emit! state "message.updated" {:id (str "msg-" (random-uuid)) :role "assistant" :runId run-id
                                    :text (if (seq files) (str "got " (count files) " attachment(s)") (str "echo: " text))
                                    :streaming false :attachments [] :createdAt (clock state)})
    (run-event! state "run.updated" run-id messageId "completed")))

(defn- start-turn!
  "Start a turn for message `command` on an idle thread."
  [state {:keys [messageId] :as command}]
  (let [run-id (str "run-" (random-uuid))]
    (run-event! state "run.created" run-id messageId "starting")
    (message-joins! state run-id "turn_start" command)
    (run-turn! state run-id command)))

(defn- queue-turn!
  "Queue message `command` behind the live run. T3 creates its queued run and puts the message in
  the thread under that run at once."
  [state {:keys [messageId] :as command}]
  (let [run-id (str "run-" (random-uuid))]
    (run-event! state "run.created" run-id messageId "queued")
    (message-joins! state run-id "queued_turn" command)
    (swap! state update :queued conj [run-id command])))

(defn- steer!
  "Steer the running live run with message `command`. T3 puts the message in the thread under the
  live run at once and hands it to the provider. The agent takes it at once, or when its tool call
  ends; an agent that drops it leaves it for T3 to requeue when the run ends."
  [state {:keys [messageId] :as command}]
  (message-joins! state "run-live" "steer" command)
  (steer-is! state messageId "pending")
  (cond
    (:drops-steers? @state) (swap! state update :dropped-steers conj command)
    (:in-tool-call? @state) (swap! state update :untaken-steers conj command)
    :else (do (provider-gets! state command)
              (steer-is! state messageId "completed"))))

(defn- run-status [state run-id]
  (some #(when (= run-id (:id %)) (:status %)) (:runs (projection (:events @state)))))

(defn- live-run-status [state] (run-status state "run-live"))

(defn- interrupt!
  "Interrupt run `run-id`, and hold the runs queued so far when `hold?`, as T3 does for
  `thread.stop` and for `run.interrupt` with `holdQueue` true (Orchestrator.ts:15095). Once Stop
  reaches the live run, T3 queues what comes next."
  [state run-id hold?]
  (swap! state #(cond-> (update % :interrupted conj run-id)
                  (= "run-live" run-id) (assoc :stopping? true)))
  (when hold? (hold-queue! state)))

(defn- delivery
  "Return how T3 takes a message sent with deliveryIntent `auto`, the only way the bridge sends: it
  starts a turn when no run is live, queues while the live run starts or Stop has reached it, and
  else steers the live run."
  [state {:keys [dispatchMode deliveryIntent]}]
  (when-not (and (= "start_immediately" (:type dispatchMode)) (= "auto" deliveryIntent))
    (throw (ex-info "The fake T3 takes only start_immediately with deliveryIntent auto." {})))
  (let [status (live-run-status state)]
    (cond
      (not (#{"preparing" "starting" "running" "waiting"} status)) :start
      (or (:stopping? @state) (#{"preparing" "starting"} status)) :queue
      :else :steer)))

(def ^:private active-statuses #{"preparing" "starting" "running" "waiting"})

(defn- from-a-client?
  "Whether T3 counts message `command` as the user back at a client, which releases a held queue."
  [{:keys [createdBy creationSource]}]
  (and (= "user" createdBy) (contains? #{"web" "mobile"} creationSource)))

(defn- dispatch-command [state {:keys [type requestId commandId runId] :as command}]
  (swap! state update :commands conj command)
  ;; T3 keeps a receipt per command it took and replays it for a repeated commandId
  ;; (orchestration-v2/Orchestrator.ts:17712 in v0.1.15-nightly.20261206.5812).
  (when-not (contains? (:receipts @state) commandId)
    (case type
      "message.dispatch"
      (let [how (delivery state command)
            released? (and (not= :steer how) (from-a-client? command) (release-queue! state))]
        (case how
          :queue (queue-turn! state command)
          :steer (steer! state command)
          ;; The held runs follow the new turn (ThreadStop.test.ts:865).
          :start (do (start-turn! state command)
                     (when released? (run-queue! state)))))

      "runtime-request.respond"
      (cond
        (pos? (:failing-answers @state))
        (do (swap! state update :failing-answers dec)
            (throw (ex-info "T3 is busy" {})))

        (some #(and (= requestId (:id %)) (= "pending" (:status %))) (:runtimeRequests (projection (:events @state))))
        (let [request (some #(when (= requestId (:id %)) %) (:runtimeRequests (projection (:events @state))))]
          (if (= "user_input" (:kind request))
            (swap! state update :answers conj (:answers command))
            (swap! state update :decisions conj [requestId (:decision command)]))
          (emit! state "runtime-request.updated" (cond-> (assoc request :status "resolved" :resolvedAt (clock state))
                                                   (:decision command) (assoc :decision (:decision command)))))

        :else
        (throw (ex-info (str "Runtime request " requestId " was not found.") {})))

      ;; T3 stops the run with the highest ordinal of those preparing, starting or running when
      ;; the stop arrives (Orchestrator.ts:15726).
      "thread.stop"
      (when-let [run-id (some->> (:runs (projection (:events @state)))
                                 (filter (comp #{"preparing" "starting" "running"} :status))
                                 seq (apply max-key :ordinal) :id)]
        (interrupt! state run-id true))

      ;; T3 interrupts the run named, and refuses one that has ended (Orchestrator.ts:15375).
      "run.interrupt"
      (if (active-statuses (run-status state runId))
        (interrupt! state runId (true? (:holdQueue command)))
        (throw (ex-info (str "Run " runId " is not interruptible.") {})))

      "thread.unarchive"
      (if (:archived? @state)
        (do (swap! state assoc :archived? false)
            (emit! state "thread.unarchived" {:id thread-id :archivedAt nil}))
        (throw (ex-info (str "Thread " thread-id " is not archived.") {}))))
    (swap! state update :receipts conj commandId))
  {:sequence (:sequence @state)})

(defn- windowed
  "Return projection `p` with the records of only its newest `n` runs, as T3's bounded window
  (`getThreadProjection`, ws.ts:2419), or `p` when `n` is nil. Like T3's, the window keeps older
  runs it presents, here all of them, without their messages, items or token counts."
  [p n]
  (if-not n
    p
    (let [kept (set (map :id (take-last n (sort-by :ordinal (:runs p)))))
          kept-attempts (set (keep #(when (kept (:runId %)) (:id %)) (:attempts p)))]
      (-> p
          (update :messages (partial filterv (comp kept :runId)))
          (update :turnItems (partial filterv (comp kept :runId)))
          (update :subagents (partial filterv (comp kept :runId)))
          (update :attempts (partial filterv (comp kept :runId)))
          (update :providerTurns (partial filterv (comp kept-attempts :runAttemptId)))))))

;; T3's scheduled tasks (scheduledTasks/ScheduledTaskService.ts): `scheduledTasks.subscribe` sends the
;; whole list, then the whole list again after each change.

(defn- publish-tasks! [state]
  (locking fake-lock
    (doseq [[ch id] (:task-streams @state)]
      (frame! ch {:_tag "Chunk" :requestId id :values [{:tasks (:tasks @state) :timeZone "Europe/Vienna"}]}))))

(defn- change-tasks!
  "Apply `f` to T3's list of tasks and send the new list to every subscription."
  [state f]
  (swap! state update :tasks #(vec (f %)))
  (publish-tasks! state))

(defn- task
  "Return a scheduled task as T3 sends it: bound to the main thread, daily at 06:00, never run."
  [id title fields]
  (merge {:id id :title title :prompt (str "Do " title) :enabled true
          :schedule {:type "fixed_time" :timeOfDay "06:00"}
          :projectId "project-1" :threadId thread-id :threadMode "continue"
          :workspaceStrategy {:type "local"} :modelSelection {:instanceId "claudeAgent" :model "claude-opus-5-5"}
          :runtimeMode "full-access" :interactionMode "default" :createdBy "agent" :creationSource "mcp"
          :createdAt "2026-12-13T00:00:00.000Z" :updatedAt "2026-12-13T00:00:00.000Z"
          :nextRunAt "2026-12-15T05:00:00.000Z" :lastRunAt nil :lastRunStatus "never" :lastRunError nil :runCount 0}
         fields))

(defn- schedule-in-t3!
  "Create or replace task `t` in T3."
  [state t]
  (change-tasks! state (fn [tasks] (conj (filterv #(not= (:id t) (:id %)) tasks) t))))

(defn- task-call
  "Answer the scheduled-task RPC `tag` with `payload` as T3 does. Return its value; throw ex-info with
  T3's message when it refuses."
  [state tag {:keys [id enabled]}]
  (swap! state update :task-calls conj [tag id])
  (let [t (or (some #(when (= id (:id %)) %) (:tasks @state))
              (when-not (= "scheduledTasks.delete" tag) (throw (ex-info "Schedule task not found." {}))))
        update! (fn [f] (let [new (f t)] (change-tasks! state (partial mapv #(if (= id (:id %)) new %))) {:task new}))]
    (case tag
      "scheduledTasks.runNow"
      (if (= "webhook" (get-in t [:schedule :type]))
        (throw (ex-info "Webhook tasks run when their URL receives a request." {}))
        (update! #(assoc % :lastRunStatus "running" :lastRunAt (clock state) :runCount (inc (:runCount %)))))
      "scheduledTasks.setEnabled" (update! #(assoc % :enabled enabled))
      "scheduledTasks.delete" (do (change-tasks! state (partial remove #(= id (:id %)))) {:id id}))))

(defn- release-reads!
  "Send the snapshots of the reads the fake held, as T3 does when it answers late."
  [state]
  (let [[{:keys [held-reads]}] (swap-vals! state assoc :held-reads {})]
    (run! (fn [[_ {:keys [send!]}]] (send!)) held-reads)))

(defn- rpc-request [state ch {:keys [id tag payload]}]
  (let [exit (fn [value] {:_tag "Exit" :requestId id :exit {:_tag "Success" :value value}})]
    (try
      (case tag
        "orchestration.subscribeThread"
        (locking fake-lock
          (swap! state update :subscriptions conj payload)
          (let [thread (:threadId payload)
                events (of-thread thread (:events @state))
                after (:afterSequence payload)
                ;; Like T3, end the first chunk with the marker the client asked for. T3 also answers a
                ;; resume with a snapshot when the client missed too much, which `:snapshot-on-resume?` forces.
                chunk {:_tag "Chunk" :requestId id
                       :values (cond-> (if (and after (not (:snapshot-on-resume? @state)))
                                         (filterv #(> (:sequence %) after) events)
                                         [{:kind "snapshot" :snapshotSequence (:sequence @state)
                                           :projection (projection thread events)}])
                                 (:requestCompletionMarker payload) (conj {:kind "synchronized"}))}]
            (cond
              ((:refuse-reads-of @state) thread)
              (throw (ex-info (str "Thread " thread " could not be read.") {}))

              ;; A slow T3: a snapshot as of now, sent when the test releases it.
              (and (nil? after) ((:hold-reads-of @state) thread))
              (swap! state #(-> % (update :hold-reads-of disj thread)
                                (assoc-in [:held-reads id] {:thread thread :send! (fn [] (frame! ch chunk))})))

              :else
              (do (frame! ch chunk)
                  (swap! state assoc-in [:channels ch id] thread)))))

        "orchestration.getThreadProjection"
        (frame! ch (exit (windowed (projection (:threadId payload) (:events @state)) (:projection-window @state))))

        "scheduledTasks.subscribe"
        (locking fake-lock
          (swap! state update :task-streams conj [ch id])
          (frame! ch {:_tag "Chunk" :requestId id :values [{:tasks (:tasks @state) :timeZone "Europe/Vienna"}]}))

        ("scheduledTasks.runNow" "scheduledTasks.setEnabled" "scheduledTasks.delete")
        (frame! ch (exit (task-call state tag payload)))

        "orchestration.dispatchCommand"
        (let [value (dispatch-command state payload)]
          (cond
            (and (#{"thread.stop" "run.interrupt"} (:type payload)) (:withhold-stop-replies? @state)) nil
            (and (= "message.dispatch" (:type payload)) (pos? (:withhold-dispatch-replies @state)))
            (swap! state update :withhold-dispatch-replies dec)
            (and (= "message.dispatch" (:type payload)) (:hold-dispatch-replies? @state))
            (swap! state update :held-replies conj #(frame! ch (exit value)))
            (not= "runtime-request.respond" (:type payload)) (frame! ch (exit value))
            (:withhold-answer-replies? @state) nil
            (pos? (:interrupt-answer-replies @state))
            (do (swap! state update :interrupt-answer-replies dec)
                (frame! ch {:_tag "Exit" :requestId id :exit {:_tag "Failure" :cause [{:_tag "Interrupt"}]}}))
            :else (frame! ch (exit value))))

        "assets.createUrl"
        (let [attachment-id (get-in payload [:resource :attachmentId])]
          (if (get-in @state [:uploads attachment-id :bytes])
            (frame! ch (exit {:relativeUrl (str "/api/assets/" attachment-id) :expiresAt 0}))
            (throw (ex-info "Attachment was not found." {}))))

        "attachments.createUploadUrl"
        (let [upload-id (str "pending-" (random-uuid))]
          (swap! state assoc-in [:uploads upload-id] {:upload payload})
          (frame! ch (exit {:attachmentId upload-id :relativeUrl (str "/api/attachments/upload/" upload-id)
                            :expiresAt 0}))))
      (catch clojure.lang.ExceptionInfo e
        (frame! ch {:_tag "Exit" :requestId id
                    :exit {:_tag "Failure" :cause [{:_tag "Fail" :error {:message (ex-message e)}}]}})))))

(defn- release-replies!
  "Send the message replies the fake held, and answer the next ones at once."
  [state]
  (let [[{:keys [held-replies]}] (swap-vals! state assoc :hold-dispatch-replies? false :held-replies [])]
    (run! #(%) held-replies)))

(defn- drop-sockets! [state]
  (doseq [ch (keys (:channels @state))] (http/close ch)))

(defn- fake-t3-handler [state]
  (fn [{:keys [uri headers body query-string] :as request}]
    (let [token (some-> (get headers "authorization") (str/replace #"^Bearer " ""))]
      (cond
        (str/starts-with? uri "/api/attachments/upload/")
        (let [id (subs uri (count "/api/attachments/upload/"))]
          (swap! state assoc-in [:uploads id :bytes] (.readAllBytes ^java.io.InputStream body))
          {:status 204})

        (not= "/ws" uri) {:status 404}
        (:down? @state) {:status 503}
        (or (:refuse-protocol? @state) (not= "orchestrationProtocol=2" query-string)) {:status 426}
        (or (nil? token) (contains? (:rejected @state) token)) {:status 401 :body "unauthorized"}

        :else
        (do (swap! state update :tokens-seen conj token)
            (http/as-channel request
                             {:on-receive (fn [ch raw]
                                            (let [message (json/parse-string raw true)]
                                              (case (:_tag message)
                                                "Request" (rpc-request state ch message)
                                                "Ack" (swap! state update :acks conj (:requestId message))
                                                ;; Like Effect RPC, end the stream and say so.
                                                "Interrupt" (let [thread (or (get-in @state [:channels ch (:requestId message)])
                                                                             (get-in @state [:held-reads (:requestId message) :thread]))]
                                                              (swap! state #(-> % (update-in [:channels ch] dissoc (:requestId message))
                                                                                (update :interrupted-streams conj thread)))
                                                              (frame! ch {:_tag "Exit" :requestId (:requestId message)
                                                                          :exit {:_tag "Failure" :cause [{:_tag "Interrupt"}]}}))
                                                nil)))
                              :on-close (fn [ch _] (swap! state #(-> % (update :channels dissoc ch)
                                                                     (update :task-streams (fn [s] (into #{} (remove (comp #{ch} first)) s))))))}))))))

(defn- fake-pi!
  "Write a stand-in for `pi` that answers as the model would: the user's message, the second line of
  its prompt, as the title, and a sentence about it as the summary. It fails when the message says
  `please-fail`, and keeps each call's arguments and prompt in `pi-calls`."
  [dir]
  (let [path (str (fs/path dir "pi"))
        calls (fs/path dir "pi-calls")]
    (fs/create-dirs calls)
    (spit path (str "#!/bin/sh\n"
                    "prompt=$(cat)\n"
                    "call=" calls "/$(date +%s%N)\n"
                    "printf '%s\\n' \"$@\" > \"$call.args\"\n"
                    "printf '%s' \"$prompt\" > \"$call.prompt\"\n"
                    "case \"$prompt\" in *please-fail*) echo 'model down' >&2; exit 3;; esac\n"
                    "first=$(printf '%s\\n' \"$prompt\" | sed -n 2p)\n"
                    "case \"$prompt\" in *one-line*) printf 'Title: %s\\n' \"$first\"; exit 0;; esac\n"
                    "printf 'Title: %s\\nThe agent handled %s.\\n' \"$first\" \"$first\"\n"))
    (fs/set-posix-file-permissions path "rwxr-xr-x")
    path))

(defn- fake-cli! [dir]
  (let [path (str (fs/path dir "t3"))
        mints (str (fs/path dir "mints"))]
    (spit path (str "#!/bin/sh\n"
                    "case \"$3\" in\n"
                    "  issue) echo x >> " mints "; n=$(wc -l < " mints " | tr -d ' ');"
                    " printf '{\"sessionId\":\"s%s\",\"token\":\"tok-%s\"}\\n' \"$n\" \"$n\";;\n"
                    "  revoke) echo \"$4\" >> " (fs/path dir "revoked") ";;\n"
                    "esac\n"))
    (fs/set-posix-file-permissions path "rwxr-xr-x")
    path))

;; Fixture: one fake T3 and a bridge, restartable on the same state.

(def ^:dynamic *env* nil)

(defn- bridge-config [{:keys [dir t3-port cli pi]}]
  {:listen {:ip "127.0.0.1" :port 0}
   :phone-token-file (str (fs/path dir "phone-token"))
   :state-dir (str (fs/path dir "state"))
   :agent-name "T3 test"
   :agent-mcp {:port 0}
   :t3 {:url (str "http://127.0.0.1:" t3-port) :bin cli :read-timeout-seconds 3}
   :titles {:command pi :timeout-seconds 10}
   :chats {"owner" {:thread-id thread-id}}})

(defn- with-env [f]
  (let [dir (fs/create-temp-dir)
        state (fake-t3-state)
        stop-t3 (http/run-server (fake-t3-handler state) {:ip "127.0.0.1" :port 0})
        env {:dir dir :state state :t3-port (:local-port (meta stop-t3)) :cli (fake-cli! dir) :pi (fake-pi! dir)}
        _ (spit (str (fs/path dir "phone-token")) "phone-secret\n")
        running (atom (bridge/start! (bridge-config env)))]
    (try
      (binding [*env* (assoc env :bridge running)]
        (f))
      (finally
        (bridge/stop! @running)
        (stop-t3 :timeout 500)
        (fs/delete-tree dir)))))

(use-fixtures :each with-env)

(defn- restart-bridge!
  "Stop the bridge, call `while-stopped`, and start it again on the same state."
  ([] (restart-bridge! (fn [])))
  ([while-stopped]
   (let [running (:bridge *env*)]
     (bridge/stop! @running)
     (while-stopped)
     (reset! running (bridge/start! (bridge-config *env*))))))

(defn- phone-port [] (:phone-port @(:bridge *env*)))
(defn- agent-port [] (:agent-mcp-port @(:bridge *env*)))

(defn- t3-state [] @(:state *env*))

(defn- message-dispatches []
  (filterv #(= "message.dispatch" (:type %)) (:commands (t3-state))))

(defn- stop-commands []
  (filterv #(#{"thread.stop" "run.interrupt"} (:type %)) (:commands (t3-state))))

(defn- eventually
  "Return true once `pred` holds, or false after 15 s."
  [pred]
  (let [deadline (+ (System/currentTimeMillis) 15000)]
    (loop []
      (cond (pred) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 100) (recur))))))

;; Phone client: `{:frames :send! :close!}`, the JSON frames it received and
;; functions that send a text frame and close the connection.

(defn- connect!
  ([] (connect! "phone-secret"))
  ([token]
   (let [frames (LinkedBlockingQueue.)
         buffer (StringBuilder.)
         socket (ws/websocket {:uri (str "ws://127.0.0.1:" (phone-port) "/dots/ws")
                               :headers {"Authorization" (str "Bearer " token)}
                               :on-message (fn [_ data last?]
                                             (.append buffer (str data))
                                             (when last?
                                               (.put frames (json/parse-string (str buffer) true))
                                               (.setLength buffer 0)))})]
     {:frames frames
      :send! #(deref (ws/send! socket %))
      :close! #(deref (ws/close! socket))})))

;; java.net.http has no Unix sockets, so over one the test speaks RFC 6455 itself.

(defn- read-bytes! ^bytes [^SocketChannel ch n]
  (let [buf (ByteBuffer/allocate n)]
    (while (.hasRemaining buf)
      (when (neg? (.read ch buf)) (throw (java.io.EOFException.))))
    (.array buf)))

(defn- request!
  "Write the HTTP request `head` and `body` bytes on `ch`. Return the status of the reply, read without its body."
  ([ch head] (request! ch head (byte-array 0)))
  ([^SocketChannel ch ^String head ^bytes body]
   (.write ch (ByteBuffer/wrap (.getBytes head "UTF-8")))
   (.write ch (ByteBuffer/wrap body))
   (loop [reply ""]
     (if (str/ends-with? reply "\r\n\r\n")
       (parse-long (second (re-find #"^HTTP/1.1 (\d+)" reply)))
       (recur (str reply (char (aget (read-bytes! ch 1) 0))))))))

(defn- bearer-header [token]
  (when token (str "Authorization: Bearer " token "\r\n")))

(defn- upgrade!
  "Ask for the WebSocket at /dots/ws on `ch`, with bearer `token` unless nil. Return the HTTP status."
  [ch token]
  (request! ch (str "GET /dots/ws HTTP/1.1\r\nHost: localhost\r\n"
                    "Upgrade: websocket\r\nConnection: Upgrade\r\n"
                    "Sec-WebSocket-Key: " (b64 (.getBytes (subs (str (random-uuid)) 0 16) "UTF-8"))
                    "\r\nSec-WebSocket-Version: 13\r\n"
                    (bearer-header token)
                    "\r\n")))

(defn- put-head
  "The head of a PUT of `n` bytes to upload `id`, with bearer `token` unless nil."
  [id n token]
  (str "PUT /dots/uploads/" id " HTTP/1.1\r\nHost: localhost\r\nContent-Length: " n "\r\n"
       (bearer-header token) "\r\n"))

(defn- read-frame!
  "Read one unmasked server frame from `ch`. Return `[opcode fin? payload]`."
  [ch]
  (let [[b0 b1] (map #(bit-and % 0xff) (read-bytes! ch 2))
        n (case (bit-and b1 0x7f)
            126 (bit-and 0xffff (.getShort (ByteBuffer/wrap (read-bytes! ch 2))))
            127 (.getLong (ByteBuffer/wrap (read-bytes! ch 8)))
            (bit-and b1 0x7f))]
    [(bit-and b0 0x0f) (bit-test b0 7) (read-bytes! ch n)]))

(defn- write-text-frame!
  "Write `text` to `ch` as one masked text frame, as a client must."
  [^SocketChannel ch ^String text]
  (let [payload (.getBytes text "UTF-8")
        n (alength payload)
        mask (.getBytes (subs (str (random-uuid)) 0 4) "UTF-8")
        buf (ByteBuffer/allocate (+ 14 n))]
    (.put buf (unchecked-byte 0x81))
    (cond (< n 126) (.put buf (unchecked-byte (bit-or 0x80 n)))
          (< n 65536) (-> buf (.put (unchecked-byte 0xfe)) (.putShort (unchecked-short n)))
          :else (-> buf (.put (unchecked-byte 0xff)) (.putLong n)))
    (.put buf mask)
    (dotimes [i n] (.put buf (unchecked-byte (bit-xor (aget payload i) (aget mask (mod i 4))))))
    (.flip buf)
    (while (.hasRemaining buf) (.write ch buf))))

(defn- connect-unix!
  "Connect a phone to the bridge's Unix socket at `path`."
  [path]
  (let [ch (SocketChannel/open (UnixDomainSocketAddress/of (str path)))
        frames (LinkedBlockingQueue.)]
    (is (= 101 (upgrade! ch "phone-secret")))
    (future
      (try
        (loop [text (java.io.ByteArrayOutputStream.)]
          (let [[opcode fin? payload] (read-frame! ch)]
            (when (#{0 1} opcode)
              (.write text ^bytes payload)
              (when fin? (.put frames (json/parse-string (.toString text "UTF-8") true)))
              (recur (if fin? (java.io.ByteArrayOutputStream.) text)))))
        (catch java.io.IOException _)))
    {:frames frames
     :send! #(write-text-frame! ch %)
     :close! #(.close ch)}))

(defn- unix-status
  "Return the HTTP status of a WebSocket upgrade on the Unix socket at `path` with bearer `token`."
  [path token]
  (with-open [ch (SocketChannel/open (UnixDomainSocketAddress/of (str path)))]
    (upgrade! ch token)))

(defn- send-frame! [{:keys [send!]} frame]
  (send! (json/generate-string frame)))

(defn- close! [{:keys [close!]}]
  (close!))

(defn- await-frame
  "Return the first frame matching `pred`, dropping the frames before it, or nil after 5 s."
  [{:keys [^LinkedBlockingQueue frames]} pred]
  (let [deadline (+ (System/currentTimeMillis) 5000)]
    (loop []
      (let [frame (.poll frames (max 1 (- deadline (System/currentTimeMillis))) TimeUnit/MILLISECONDS)]
        (cond (nil? frame) nil
              (pred frame) frame
              :else (recur))))))

(defn- drain
  "Return every frame that arrives within `ms`."
  [{:keys [^LinkedBlockingQueue frames]} ms]
  (Thread/sleep ms)
  (let [out (java.util.ArrayList.)] (.drainTo frames out) (vec out)))

(defn- hello! [phone last-seq]
  (send-frame! phone {:type "hello" :last_seq last-seq :foreground true})
  (await-frame phone #(= "welcome" (:type %))))

(defn- typed [type] #(= type (:type %)))
(defn- message-with [text] #(and (= "message" (:type %)) (= text (:text %))))

(defn- agent-mcp-as
  "Make the JSON-RPC request `method` with `params` to the agent MCP server as
  the agent of the T3 thread `caller`, nil for a request that names none.
  Return its result, or nil."
  [caller method params]
  (let [response (http-client/post (str "http://127.0.0.1:" (agent-port) "/mcp")
                                   {:headers (cond-> {"content-type" "application/json"
                                                      "accept" "application/json, text/event-stream"
                                                      "mcp-protocol-version" "2025-06-18"}
                                               caller (assoc "t3-thread-id" caller))
                                    :throw false
                                    :body (json/generate-string {:jsonrpc "2.0" :id 1 :method method :params params})})
        data (some #(when (str/starts-with? % "data: ") (subs % 6)) (str/split-lines (str (:body response))))]
    (:result (json/parse-string data true))))

(defn- agent-mcp
  "Make the JSON-RPC request `method` with `params` as the main thread's agent."
  [method params]
  (agent-mcp-as thread-id method params))

(defn- agent-mcp-call [tool args]
  (agent-mcp "tools/call" {:name tool :arguments args}))

(defn- result-text [result]
  (str/join "\n" (map :text (:content result))))

;; Behaviour

(deftest refuses-phone-without-the-token
  (doseq [headers [{} {"authorization" "Bearer wrong"}]]
    (is (= 401 (:status (http-client/get (str "http://127.0.0.1:" (phone-port) "/dots/ws")
                                         {:headers headers :throw false}))))))

(deftest phone-message-reaches-t3-and-the-reply-comes-back
  (let [phone (connect!)
        welcome (hello! phone 0)]
    (is (= "T3 test" (:agent welcome)))
    (is (:reset welcome))
    (send-frame! phone {:type "message" :client_id "c1" :text "hello" :chat "owner"})
    (let [ack (await-frame phone (typed "ack"))
          reply (await-frame phone (message-with "echo: hello"))]
      (is (= "c1" (:client_id ack)))
      (is (= "agent" (:role reply)))
      (is (= (:id ack) (:turn reply)) "the reply names the phone message it answers")
      (is (= ["hello"] (:sends (t3-state)))))
    (testing "the phone's own message does not come back as a duplicate"
      (is (not-any? (message-with "hello") (drain phone 300))))
    (testing "a message typed in T3 shows on the phone once"
      (user-types-in-t3! (:state *env*) "typed at the desk")
      (is (= 1 (count (filter (message-with "typed at the desk") (drain phone 500)))))
      (is (= "user" (:role (first (filter (message-with "typed at the desk") (:history (hello! phone 0))))))))
    (close! phone)))

(deftest second-device-sees-messages-from-the-first
  (let [phone (connect!) tablet (connect!)]
    (hello! phone 0)
    (hello! tablet 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "from the phone"})
    (is (= "user" (:role (await-frame tablet (message-with "from the phone")))))
    (close! phone)
    (close! tablet)))

(deftest replays-what-the-phone-missed
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "first"})
    (let [{:keys [seq]} (await-frame phone (message-with "echo: first"))]
      (close! phone)
      (agent-says! (:state *env*) "while you were away")
      (Thread/sleep 300)
      (let [phone (connect!)
            welcome (hello! phone seq)]
        (is (false? (:reset welcome)))
        (is (= ["while you were away"] (map :text (:history welcome))))
        (close! phone)))))

(deftest restart-neither-duplicates-nor-drops
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "before restart"})
    (await-frame phone (message-with "echo: before restart"))
    (close! phone))
  (restart-bridge!)
  (agent-says! (:state *env*) "after restart")
  (Thread/sleep 300)
  (let [phone (connect!)
        texts (map :text (:history (hello! phone 0)))]
    (is (= ["before restart" "echo: before restart" "after restart"] texts))
    (testing "a message the app resends after a lost ack is not sent to T3 twice"
      (send-frame! phone {:type "message" :client_id "c1" :text "before restart"})
      (is (= "c1" (:client_id (await-frame phone (typed "ack")))))
      (Thread/sleep 300)
      (is (= ["before restart"] (:sends (t3-state)))))
    (close! phone)))

(deftest the-agent-sends-voice-notes-and-files
  (let [phone (connect!)
        pdf (.getBytes "%PDF-1.4 fake" "UTF-8")
        audio (byte-array (range 64))]
    (hello! phone 0)
    (testing "an audio file arrives as a voice note, any other file as a file"
      (let [voice-file (str (fs/path (:dir *env*) "reply.m4a"))
            doc-file (str (fs/path (:dir *env*) "report.pdf"))]
        (fs/write-bytes voice-file audio)
        (fs/write-bytes doc-file pdf)
        (is (not (:isError (agent-mcp-call "send_file" {:path voice-file}))))
        (let [voice (await-frame phone #(= "voice" (:kind %)))]
          (is (= "agent" (:role voice)))
          (send-frame! phone {:type "audio_get" :id (:id voice)})
          (is (= (seq audio) (seq (unb64 (:data (await-frame phone (typed "audio"))))))))
        (agent-mcp-call "send_file" {:path doc-file :caption "the report"})
        (is (= ["report.pdf" "the report" "application/pdf"]
               ((juxt :name :text :mime) (await-frame phone #(= "file" (:kind %))))))
        (is (:isError (agent-mcp-call "send_file" {:path "/nonexistent/file"})))))
    (close! phone)))

;; Files over HTTP: PUT and HEAD /dots/uploads/<id>, then a frame that names the upload.

(defn- upload-url [id]
  (str "http://127.0.0.1:" (phone-port) "/dots/uploads/" id))

(defn- auth [token]
  (if token {"authorization" (str "Bearer " token)} {}))

(defn- put-upload!
  "PUT `bytes` as upload `id`. Return `[status body]`, the body parsed when it is JSON."
  ([id bytes] (put-upload! id bytes "phone-secret"))
  ([id bytes token]
   (let [{:keys [status body]} (http-client/put (upload-url id) {:headers (auth token) :body bytes :throw false})]
     [status (try (json/parse-string body true) (catch Exception _ body))])))

(defn- head-upload
  "HEAD upload `id`. Return `[status size sha256]`."
  ([id] (head-upload id "phone-secret"))
  ([id token]
   (let [{:keys [status headers]} (http-client/head (upload-url id) {:headers (auth token) :throw false})]
     [status (some-> (get headers "x-dots-upload-size") parse-long) (get headers "x-dots-upload-sha256")])))

(defn- sha256 [^bytes bs]
  (apply str (map #(format "%02x" %) (.digest (java.security.MessageDigest/getInstance "SHA-256") bs))))

(defn- attachments-sent
  "Each file the agent got, as `[name mime bytes]`."
  []
  (map (juxt :name :mimeType (comp seq :bytes)) (mapcat :files (:attachment-sends (t3-state)))))

(deftest a-file-uploaded-over-http-is-sent-by-its-upload-id
  (let [phone (connect!)
        pdf (.getBytes "%PDF-1.4 uploaded" "UTF-8")
        audio (byte-array (range 100))]
    (hello! phone 0)
    (is (= [201 {:upload_id "u1" :size (alength pdf) :sha256 (sha256 pdf)}] (put-upload! "u1" pdf)))
    (send-frame! phone {:type "file" :client_id "f1" :upload_id "u1" :name "notes.pdf" :mime "application/pdf"
                        :caption "read this"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (is (eventually #(= [["notes.pdf" "application/pdf" (seq pdf)]] (attachments-sent))))
      (is (= "read this" (:message (first (:attachment-sends (t3-state))))))
      (send-frame! phone {:type "file_get" :id id})
      (is (= (seq pdf) (seq (unb64 (:data (await-frame phone (typed "file_data"))))))))
    (testing "a voice note goes the same way, and stays fetchable"
      (put-upload! "v1" audio)
      (send-frame! phone {:type "voice" :client_id "v1" :upload_id "v1" :mime "audio/mp4" :duration_ms 900})
      (let [{:keys [id]} (await-frame phone (typed "ack"))]
        (is (eventually #(= 2 (count (attachments-sent)))))
        (let [[name mime bytes] (last (attachments-sent))]
          (is (str/ends-with? name ".m4a"))
          (is (= ["audio/mp4" (seq audio)] [mime bytes])))
        (send-frame! phone {:type "audio_get" :id id})
        (is (= (seq audio) (seq (unb64 (:data (await-frame phone (typed "audio")))))))))
    (testing "a frame naming an upload the bridge does not have is refused, and nothing is stored"
      (send-frame! phone {:type "file" :client_id "f2" :upload_id "nope" :name "x.pdf" :mime "application/pdf"})
      (is (= {:type "error" :code "upload_missing" :client_id "f2" :upload_id "nope"} (await-frame phone (typed "error"))))
      (put-upload! "nope" pdf)
      (send-frame! phone {:type "file" :client_id "f2" :upload_id "nope" :name "x.pdf" :mime "application/pdf"})
      (is (= "f2" (:client_id (await-frame phone (typed "ack")))) "once uploaded, the same client id is accepted"))
    (close! phone)))

(deftest an-upload-takes-the-same-bytes-again-and-refuses-others
  (let [one (.getBytes "one" "UTF-8")]
    (is (= 201 (first (put-upload! "u1" one))))
    (is (= [200 {:upload_id "u1" :size 3 :sha256 (sha256 one)}] (put-upload! "u1" one)))
    (is (= 409 (first (put-upload! "u1" (.getBytes "two" "UTF-8")))))
    (is (= [200 3 (sha256 one)] (head-upload "u1")) "the first bytes stay")))

(deftest an-oversized-upload-is-refused-before-its-body-is-read
  (with-open [ch (SocketChannel/open (java.net.InetSocketAddress. "127.0.0.1" (int (phone-port))))]
    ;; Only the head is sent: a server that waited for the body would never answer.
    (is (= 413 (deref (future (request! ch (put-head "big" (inc t3/max-file-bytes) "phone-secret"))) 5000 :no-answer))))
  (is (= 404 (first (head-upload "big")))))

(deftest head-reports-a-finished-upload
  (is (= [404 nil nil] (head-upload "u1")))
  (let [bytes (byte-array (range 50))]
    (put-upload! "u1" bytes)
    (is (= [200 50 (sha256 bytes)] (head-upload "u1")))))

(deftest the-upload-path-needs-the-token
  (doseq [token [nil "wrong"]]
    (is (= 401 (first (put-upload! "u1" (.getBytes "x" "UTF-8") token))))
    (is (= 401 (first (head-upload "u1" token)))))
  (is (= 404 (first (head-upload "u1"))) "nothing was stored"))

(deftest a-file-uploaded-before-a-restart-is-sent-once
  (let [pdf (.getBytes "%PDF-1.4 before restart" "UTF-8")]
    (put-upload! "u1" pdf)
    (restart-bridge!)
    (is (= 200 (first (head-upload "u1"))))
    (let [phone (connect!)
          frame {:type "file" :client_id "f1" :upload_id "u1" :name "notes.pdf" :mime "application/pdf"}]
      (hello! phone 0)
      (send-frame! phone frame)
      (await-frame phone (typed "ack"))
      (is (eventually #(= [["notes.pdf" "application/pdf" (seq pdf)]] (attachments-sent))))
      (testing "the frame again, after a lost ack, sends nothing more"
        (send-frame! phone frame)
        (is (= "f1" (:client_id (await-frame phone (typed "ack")))))
        (Thread/sleep 500)
        (is (= 1 (count (message-dispatches)))))
      (close! phone))))

(deftest a-retried-dispatch-reuses-the-file-t3-already-has
  (with-redefs [t3/request-timeout-ms 1000]
    (let [state (:state *env*)
          phone (connect!)]
      (hello! phone 0)
      (put-upload! "u1" (.getBytes "kept" "UTF-8"))
      (swap! state assoc :withhold-dispatch-replies 1)
      (send-frame! phone {:type "file" :client_id "f1" :upload_id "u1" :name "a.txt" :mime "text/plain"})
      (await-frame phone (typed "ack"))
      (is (eventually #(= 2 (count (message-dispatches)))) "the bridge sends again when T3 does not answer")
      (is (= 1 (count (:uploads (t3-state)))) "T3 got the file once")
      (is (apply = (map #(mapv :id (:attachments %)) (message-dispatches))))
      (testing "a file T3 no longer has is uploaded again"
        (put-upload! "u2" (.getBytes "swept" "UTF-8"))
        (swap! state assoc :withhold-dispatch-replies 1)
        (send-frame! phone {:type "file" :client_id "f2" :upload_id "u2" :name "b.txt" :mime "text/plain"})
        (await-frame phone (typed "ack"))
        (is (eventually #(= 3 (count (message-dispatches)))))
        (swap! state assoc :uploads {})
        (is (eventually #(= 4 (count (message-dispatches)))))
        (is (= 1 (count (:uploads (t3-state)))))
        (is (= (:id (first (:attachments (last (message-dispatches)))))
               (key (first (:uploads (t3-state)))))))
      (close! phone))))

(def ^:private color-and-size
  [{:id "color" :header "Color" :question "Which color?"
    :options [{:label "Red" :description "" :value "red"} {:label "Blue" :description ""}]}
   {:id "size" :header "" :question "Which size?"
    :options [{:label "S" :description ""} {:label "L" :description ""}]}])

(defn- open-card
  "Match question card `card` shown open, waiting for a tap."
  [card]
  #(and (= (:id card) (:id %)) (= "clarify" (:type %)) (nil? (:answer %))))

(defn- answered-card
  "Match question card `card` shown answered with `answer`."
  [card answer]
  #(and (= (:id card) (:id %)) (= "clarify" (:type %)) (= answer (:answer %))))

(defn- closed-card
  "Match the event that replaces question card `card` once it is closed: no card, so no buttons."
  [card]
  #(and (= (:id card) (:id %)) (not= "clarify" (:type %))))

(defn- answer-commands []
  (filterv #(= "runtime-request.respond" (:type %)) (:commands (t3-state))))

(deftest t3-questions-become-cards-and-taps-go-back
  (let [phone (connect!)]
    (hello! phone 0)
    (ask! (:state *env*) "req-1" color-and-size)
    (let [cards [(await-frame phone (typed "clarify")) (await-frame phone (typed "clarify"))]
          by-question (into {} (map (juxt :question identity)) cards)]
      (is (= ["Red" "Blue"] (:choices (by-question "Color: Which color?"))))
      (is (= ["S" "L"] (:choices (by-question "Which size?"))))
      (send-frame! phone {:type "clarify" :client_id "tap-1" :clarify_id (:clarify_id (by-question "Which size?")) :response "L"})
      (Thread/sleep 300)
      (is (empty? (answer-commands)) "T3 gets nothing until every question is answered")
      (send-frame! phone {:type "clarify" :client_id "tap-2" :clarify_id (:clarify_id (by-question "Color: Which color?")) :response "Red"})
      (is (eventually #(= [{:color "red" :size "L"}] (:answers (t3-state)))))
      (Thread/sleep 300)
      (is (= 1 (count (answer-commands))) "the answers go in one command"))
    (close! phone)))

(deftest a-batch-of-queued-items-is-acked-in-order-and-delivered-once
  (let [state (:state *env*)
        phone (connect!)
        pdf (.getBytes "%PDF-1.4 queued" "UTF-8")]
    (hello! phone 0)
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))
          batch {:type "batch"
                 :items [{:type "message" :client_id "c1" :text "queued text"}
                         {:type "file" :client_id "f1" :upload_id "u1" :name "notes.pdf" :mime "application/pdf"}
                         {:type "clarify" :client_id "t1" :clarify_id (:clarify_id card) :response "Red"}]}
          acks #(mapv (fn [_] (:client_id (await-frame phone (typed "ack")))) (range 3))]
      (put-upload! "u1" pdf)
      (send-frame! phone batch)
      (is (= ["c1" "f1" "t1"] (acks)))
      (is (eventually #(and (= [{:color "red"}] (:answers (t3-state)))
                            (= ["queued text"] (:sends (t3-state)))
                            (= [["notes.pdf" "application/pdf" (seq pdf)]] (attachments-sent)))))
      (testing "the batch again, after lost acks, is acked again and sends nothing more"
        (send-frame! phone batch)
        (is (= ["c1" "f1" "t1"] (acks)))
        (Thread/sleep 500)
        (is (= [2 1] [(count (message-dispatches)) (count (answer-commands))])))
      (testing "an item the bridge refuses is answered by its client id, and the rest still go"
        (send-frame! phone {:type "batch" :items [{:type "file" :client_id "f2" :upload_id "gone" :name "x" :mime "text/plain"}
                                                  {:type "hello"}
                                                  {:type "message" :client_id "c2" :text "after"}]})
        (is (= {:type "error" :code "upload_missing" :client_id "f2" :upload_id "gone"} (await-frame phone (typed "error"))))
        (is (= "bad_batch_item" (:code (await-frame phone (typed "error")))))
        (is (= "c2" (:client_id (await-frame phone (typed "ack")))))))
    (close! phone)))

(deftest a-resent-tap-t3-refused-is-not-answered-again
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state assoc :failing-answers 1)
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))
          batch {:type "batch" :items [{:type "clarify" :client_id "t1" :clarify_id (:clarify_id card) :response "Red"}]}]
      (send-frame! phone batch)
      (let [ack (await-frame phone (typed "ack"))]
        (is (some? (await-frame phone (open-card card))) "T3 refuses, and the card waits again")
        (is (some? (await-frame phone #(str/includes? (str (:text %)) "answer again"))))
        ;; The ack never reached the phone, which sends its batch again.
        (send-frame! phone batch)
        (let [frames (drain phone 1000)]
          (is (= [ack] (filter (typed "ack") frames)) "the same ack again")
          (is (not-any? #(= (:id card) (:id %)) (remove (typed "ack") frames)) "the card does not change"))
        (is (= 1 (count (answer-commands))) "T3 is not answered again")
        (is (empty? (:answers (t3-state))))))
    (close! phone)))

(deftest a-resent-tap-on-a-closed-card-is-told-once
  (let [state (:state *env*)
        phone (connect!)
        closed? #(= "[bridge] That question is closed." (:text %))]
    (hello! phone 0)
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))
          batch {:type "batch" :items [{:type "clarify" :client_id "t1" :clarify_id (:clarify_id card) :response "Red"}]}]
      (answer-in-t3! state "req-1")
      (is (some? (await-frame phone (closed-card card))))
      (send-frame! phone batch)
      (is (= "t1" (:client_id (await-frame phone (typed "ack")))))
      (send-frame! phone batch)
      (let [frames (drain phone 1000)]
        (is (= ["t1"] (map :client_id (filter (typed "ack") frames))))
        (is (not-any? closed? frames) "the phone is told once")))
    (let [phone (connect!)]
      (is (= 1 (count (filter closed? (:history (hello! phone 0))))))
      (close! phone))
    (is (empty? (answer-commands)))
    (close! phone)))

(deftest a-multi-select-question-takes-several-choices
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (ask! state "req-1" [{:id "Which toppings?" :header "" :question "Which toppings?" :multiSelect true
                          :options [{:label "Cheese" :description "" :value "cheese"}
                                    {:label "Ham" :description ""} {:label "Olives" :description ""}]}])
    (let [card (await-frame phone (typed "clarify"))]
      (is (= [true ["Cheese" "Ham" "Olives"]] ((juxt :multi_select :choices) card)))
      (send-frame! phone {:type "clarify" :client_id "tap-3" :clarify_id (:clarify_id card)
                          :response "Cheese, Olives" :responses ["Cheese" "Olives"]})
      (is (some? (await-frame phone (answered-card card "Cheese, Olives"))))
      (is (eventually #(= [{(keyword "Which toppings?") ["cheese" "Olives"]}] (:answers (t3-state))))))
    (testing "a single-select question is not marked multi-select"
      (ask! state "req-2" (take 1 color-and-size))
      (is (not (contains? (await-frame phone (typed "clarify")) :multi_select))))
    (close! phone)))

(deftest a-tapped-card-keeps-its-answer
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))]
      (send-frame! phone {:type "clarify" :client_id "tap-4" :clarify_id (:clarify_id card) :response "Blue"})
      (is (some? (await-frame phone (answered-card card "Blue"))) "the phone sees the card answered")
      (is (eventually #(= [{:color "Blue"}] (:answers (t3-state)))))
      (close! phone)
      (doseq [last-seq [(:seq card) 0]]
        (let [phone (connect!)]
          (is (some (answered-card card "Blue") (:history (hello! phone last-seq)))
              (str "a phone reconnecting after " last-seq " sees it answered"))
          (testing "a second tap on a card T3 took changes nothing"
            (send-frame! phone {:type "clarify" :client_id "tap-5" :clarify_id (:clarify_id card) :response "Blue"})
            (is (not-any? #(str/includes? (str (:text %)) "closed") (drain phone 500)))
            (is (= 1 (count (answer-commands)))))
          (close! phone))))))

(deftest a-reaction-made-while-the-phone-was-away-shows-after-reconnect
  (let [phone (connect!)
        tablet (connect!)]
    (hello! phone 0)
    (hello! tablet 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "react later"})
    (let [{:keys [id seq]} (await-frame phone (typed "ack"))
          reply (await-frame phone (message-with "echo: react later"))]
      (close! phone)
      (agent-mcp-call "react" {:emoji "👍"})
      (send-frame! tablet {:type "reaction" :message_id (:id reply) :emoji "❤️"})
      (Thread/sleep 500)
      (let [phone (connect!)
            history (:history (hello! phone (:seq reply)))
            by-id (into {} (map (juxt :id identity)) history)]
        (is (= "👍" (:agent_reaction (by-id id))) "the agent's reaction on the phone's message")
        (is (= "❤️" (:user_reaction (by-id (:id reply)))) "the user's reaction from another device")
        (is (< seq (:seq reply)))
        (close! phone)))
    (close! tablet)))

(deftest a-question-without-choices-is-answered-in-t3
  (let [phone (connect!)]
    (hello! phone 0)
    (ask! (:state *env*) "req-1" [{:id "name" :header "" :question "What name?" :options []}])
    (let [notice (await-frame phone #(str/includes? (str (:text %)) "What name?"))]
      (is (= ["message" "agent"] ((juxt :type :role) notice)))
      (is (str/includes? (:text notice) "Answer this in T3")))
    (send-frame! phone {:type "message" :client_id "c1" :text "Rex"})
    (is (some? (await-frame phone (message-with "echo: Rex"))))
    (is (= ["Rex"] (:sends (t3-state))) "the next phone message is chat")
    (is (empty? (answer-commands)))
    (close! phone)))

(deftest a-request-with-a-question-without-choices-has-no-cards
  (let [phone (connect!)]
    (hello! phone 0)
    (ask! (:state *env*) "req-1" (conj color-and-size {:id "name" :header "" :question "What name?" :options []}))
    (let [notice (await-frame phone #(str/includes? (str (:text %)) "What name?"))]
      (is (every? #(str/includes? (:text notice) %) ["Color: Which color?" "Which size?" "Answer this in T3"]))
      (is (not-any? (typed "clarify") (drain phone 300)) "no question becomes a card")
      (send-frame! phone {:type "clarify" :client_id "tap-6" :clarify_id (:id notice) :response "Red"})
      (is (= "unknown_clarify" (:code (await-frame phone (typed "error"))))))
    (Thread/sleep 300)
    (is (empty? (answer-commands)))
    (close! phone)))

(deftest a-tap-t3-took-before-a-restart-is-answered-once
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))]
      ;; T3 takes the answer, but its reply never reaches the bridge.
      (swap! state assoc :withhold-answer-replies? true)
      (send-frame! phone {:type "clarify" :client_id "tap-7" :clarify_id (:clarify_id card) :response "Blue"})
      (is (eventually #(= [{:color "Blue"}] (:answers (t3-state)))))
      (close! phone)
      (restart-bridge! #(swap! state assoc :withhold-answer-replies? false))
      (is (eventually #(< 1 (count (answer-commands)))) "the bridge asks again with the same answer")
      (Thread/sleep 500)
      (is (= 1 (count (set (map :commandId (answer-commands))))) "under one command id")
      (is (= [{:color "Blue"}] (:answers (t3-state))))
      (is (empty? (message-dispatches)) "the tap never becomes chat")
      (let [phone (connect!)]
        (is (not-any? #(str/includes? (str (:text %)) "answer again") (:history (hello! phone 0))))
        (close! phone)))))

(deftest a-tap-whose-reply-t3-interrupts-is-not-asked-again
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))]
      ;; T3 takes the answer, then interrupts its reply, as it does when shutting down.
      (swap! state assoc :interrupt-answer-replies 1)
      (send-frame! phone {:type "clarify" :client_id "tap-8" :clarify_id (:clarify_id card) :response "Blue"})
      (is (eventually #(< 1 (count (answer-commands)))) "the bridge asks again")
      (Thread/sleep 500)
      (is (= 1 (count (set (map :commandId (answer-commands))))) "under one command id")
      (is (= [{:color "Blue"}] (:answers (t3-state))))
      (is (not-any? #(str/includes? (str (:text %)) "answer again") (drain phone 300))
          "the phone is not asked to tap again"))
    (close! phone)))

(deftest agent-reacts-to-the-latest-phone-message
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "nice"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (await-frame phone (message-with "echo: nice"))
      (is (not (:isError (agent-mcp-call "react" {:emoji "👍"}))))
      (is (= {:message_id id :emoji "👍"} (select-keys (await-frame phone (typed "reaction")) [:message_id :emoji]))))
    (close! phone)))

(deftest phone-reaction-reaches-other-devices
  (let [phone (connect!) tablet (connect!)]
    (hello! phone 0)
    (hello! tablet 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "react to me"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (send-frame! phone {:type "reaction" :message_id id :emoji "❤️"})
      (is (= "❤️" (:emoji (await-frame tablet (typed "reaction"))))))
    (close! phone)
    (close! tablet)))

(defn- activity-is [state] #(= {:type "activity" :chat "owner" :state state} (select-keys % [:type :chat :state])))

(deftest stop-interrupts-and-activity-follows-the-run
  (let [phone (connect!)]
    (hello! phone 0)
    (run-is! (:state *env*) "running")
    (is (some? (await-frame phone (activity-is "thinking"))))
    (send-frame! phone {:type "stop" :chat "owner"})
    (is (eventually #(= ["run-live"] (:interrupted (t3-state)))))
    (run-is! (:state *env*) "completed")
    (is (some? (await-frame phone (activity-is "idle"))))
    (close! phone)))

(deftest a-tool-call-shows-working-until-the-agent-goes-back-to-thinking
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-is! state "running")
    (is (some? (await-frame phone (activity-is "thinking"))))
    (tool-call-is! state "item-cmd" "running")
    (is (some? (await-frame phone (activity-is "working"))))
    (tool-call-is! state "item-cmd" "completed")
    (is (some? (await-frame phone (activity-is "thinking"))) "the agent writes its reply")
    (tool-call-is! state "item-cmd2" "pending")
    (is (some? (await-frame phone (activity-is "working"))) "a tool call waiting to run counts too")
    (run-is! state "interrupted")
    (is (some? (await-frame phone (activity-is "idle"))) "a stopped run is idle, not failed")
    (close! phone)))

(deftest a-failed-run-shows-failed-until-the-next-run-starts
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-is! state "running")
    (tool-call-is! state "item-cmd" "running")
    (is (some? (await-frame phone (activity-is "working"))))
    (run-is! state "failed")
    (is (some? (await-frame phone (activity-is "failed"))))
    (let [tablet (connect!)]
      (is (= "failed" (get-in (hello! tablet 0) [:activities :owner])) "a phone that connects now sees it")
      (close! tablet))
    (send-frame! phone {:type "message" :client_id "c1" :text "try again"})
    (is (some? (await-frame phone (activity-is "thinking"))) "the next run starts")
    (is (some? (await-frame phone (activity-is "idle"))) "and ends well")
    (close! phone)))

(defn- suggest! [replies]
  (agent-mcp-call "suggest_replies" {:replies replies}))

(defn- with-replies [id] #(and (= id (:id %)) (contains? % :replies)))

(defn- turn-says!
  "Start the live run and have the agent write `texts` in it, each a message. Return the last one
  as the phone got it."
  [phone texts]
  (let [state (:state *env*)]
    (run-is! state "running")
    (await-frame phone (activity-is "thinking"))
    (run! #(agent-says! state % "run-live") texts)
    (await-frame phone (message-with (last texts)))))

(defn- end-run!
  "End the live run in `status` and wait for the phone to see it."
  [phone status]
  (run-is! (:state *env*) status)
  (await-frame phone (activity-is (if (= "failed" status) "failed" "idle"))))

(defn- replies-shown
  "Map the text of each message that carries replies, after a full reload, to its replies."
  [phone]
  (into {} (keep #(when (:replies %) [(:text %) (:replies %)])) (:history (hello! phone 0))))

(defn- caught-up!
  "Have the agent write a message in a run of its own and wait for the phone to get it, so the
  bridge has handled every T3 event before it."
  [phone]
  (let [text (str "marker " (random-uuid))]
    (agent-says! (:state *env*) text)
    (await-frame phone (message-with text))))

(deftest suggested-replies-come-on-the-runs-last-message-when-it-completes
  (let [phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (turn-says! phone ["Checking the build." "The build is green. Next is the deploy."])]
      (is (str/starts-with? (result-text (suggest! ["Deploy it to dewey" "Show me the diff"])) "Queued."))
      (is (not-any? :replies (drain phone 300)) "nothing shows before the run ends")
      (run-is! (:state *env*) "completed")
      (let [resent (await-frame phone (with-replies id))]
        (is (= {:text "The build is green. Next is the deploy." :replies ["Deploy it to dewey" "Show me the diff"]}
               (select-keys resent [:text :replies])))))
    (close! phone)))

(deftest suggested-replies-come-back-in-replay-and-reload
  (let [phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id seq]} (turn-says! phone ["Done. Pick the next host."])]
      (suggest! ["Do anvil next" "Do cinder next"])
      (close! phone)
      (run-is! (:state *env*) "completed")
      (Thread/sleep 300)
      (let [phone (connect!)
            by-id (fn [welcome] (some #(when (= id (:id %)) %) (:history welcome)))]
        (is (= ["Do anvil next" "Do cinder next"] (:replies (by-id (hello! phone seq)))) "replay")
        (is (= ["Do anvil next" "Do cinder next"] (:replies (by-id (hello! phone 0)))) "full reload")
        (close! phone)))))

(deftest a-message-sent-before-the-run-ends-drops-the-replies
  (let [phone (connect!)]
    (hello! phone 0)
    (turn-says! phone ["Built it. Next is the deploy."])
    (suggest! ["Deploy it"])
    (send-frame! phone {:type "message" :client_id "c1" :text "wait, check the logs first"})
    (await-frame phone (typed "ack"))
    (agent-says! (:state *env*) "The logs are clean." "run-live")
    (await-frame phone (message-with "The logs are clean."))
    (end-run! phone "completed")
    (is (not-any? :replies (drain phone 300)))
    (is (empty? (replies-shown phone)))
    (close! phone)))

(deftest a-message-sent-before-the-call-refuses-it
  (let [phone (connect!)]
    (hello! phone 0)
    (turn-says! phone ["Ready to deploy."])
    (send-frame! phone {:type "message" :client_id "c1" :text "Hold the deploy"})
    (await-frame phone (typed "ack"))
    (let [result (suggest! ["Deploy it"])]
      (is (:isError result) "the call that crossed the message offers nothing")
      (is (str/includes? (result-text result) "during this turn") "and the agent learns why"))
    (agent-says! (:state *env*) "All checks passed." "run-live")
    (await-frame phone (message-with "All checks passed."))
    (end-run! phone "completed")
    (is (not-any? :replies (drain phone 300)))
    (is (empty? (replies-shown phone)))
    (close! phone)))

(deftest a-call-with-no-running-turn-is-refused
  (let [phone (connect!)]
    (hello! phone 0)
    (let [result (suggest! ["Deploy it"])]
      (is (:isError result) "an idle thread has no turn to end with replies")
      (is (str/includes? (result-text result) "No turn is running")))
    (testing "a call that comes after its run was stopped"
      (turn-says! phone ["Deploying."])
      (end-run! phone "interrupted")
      (is (:isError (suggest! ["Deploy it again"]))))
    (turn-says! phone ["A later turn that offers nothing."])
    (end-run! phone "completed")
    (caught-up! phone)
    (is (empty? (replies-shown phone)))
    (close! phone)))

(deftest a-message-typed-at-the-desk-during-the-run-drops-the-replies
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (testing "typed before the call"
      (turn-says! phone ["Ready to deploy."])
      (user-types-in-t3! state "Hold the deploy" "msg-desk-1" "run-live")
      (await-frame phone (message-with "Hold the deploy"))
      (is (:isError (suggest! ["Deploy it"])))
      (agent-says! state "Holding." "run-live")
      (end-run! phone "completed"))
    (testing "typed after the call"
      (turn-says! phone ["Ready to deploy again."])
      (suggest! ["Deploy it"])
      (user-types-in-t3! state "Not yet" "msg-desk-2" "run-live")
      (agent-says! state "Still holding." "run-live")
      (end-run! phone "completed"))
    (caught-up! phone)
    (is (empty? (replies-shown phone)))
    (testing "the message that started the run is no reason to drop them"
      (user-types-in-t3! state "Deploy it now" "msg-start" "run-desk")
      (run-event! state "run.created" "run-desk" "msg-start" "starting")
      (run-event! state "run.updated" "run-desk" "msg-start" "running")
      (await-frame phone (activity-is "thinking"))
      (agent-says! state "Deployed. Next is the cleanup." "run-desk")
      (let [{:keys [id]} (await-frame phone (message-with "Deployed. Next is the cleanup."))]
        (is (str/starts-with? (result-text (suggest! ["Clean up now"])) "Queued."))
        (run-event! state "run.updated" "run-desk" "msg-start" "completed")
        (is (= ["Clean up now"] (:replies (await-frame phone (with-replies id)))))))
    (close! phone)))

(deftest a-restart-puts-the-replies-on-the-text-that-came-while-the-bridge-was-down
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (turn-says! phone ["Progress"])
    (suggest! ["Deploy it"])
    (close! phone)
    (restart-bridge! #(do (agent-says! state "Final substantive answer" "run-live")
                          (run-is! state "completed")))
    (let [phone (connect!)]
      (hello! phone 0)
      (caught-up! phone)
      (is (= {"Final substantive answer" ["Deploy it"]} (replies-shown phone)))
      (testing "a message typed while the bridge was down drops them"
        (turn-says! phone ["More progress"])
        (suggest! ["Deploy it again"])
        (close! phone)
        (restart-bridge! #(do (user-types-in-t3! state "Hold it" "msg-desk" "run-live")
                              (agent-says! state "Holding." "run-live")
                              (run-is! state "completed")))
        (let [phone (connect!)]
          (hello! phone 0)
          (caught-up! phone)
          (is (= {"Final substantive answer" ["Deploy it"]} (replies-shown phone)))
          (close! phone))))))

(deftest a-pending-question-does-not-end-the-run
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (turn-says! phone ["Checking."])
    (suggest! ["Deploy it"])
    (ask! state "req-1" [{:id "q1" :question "Which host?" :options [{:label "dewey"} {:label "anvil"}]}])
    (await-frame phone (typed "clarify"))
    (is (not-any? :replies (drain phone 500)) "no replies while the question waits")
    (answer-in-t3! state "req-1")
    (agent-says! state "Done. Next is the deploy." "run-live")
    (let [{:keys [id]} (await-frame phone (message-with "Done. Next is the deploy."))]
      (run-is! state "completed")
      (is (= ["Deploy it"] (:replies (await-frame phone (with-replies id))))))
    (is (= {"Done. Next is the deploy." ["Deploy it"]} (replies-shown phone)))
    (close! phone)))

(deftest a-run-without-text-of-its-own-offers-nothing
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (turn-says! phone ["An earlier run's text."])
    (end-run! phone "completed")
    (run-event! state "run.created" "run-quiet" "msg-quiet" "running")
    (await-frame phone (activity-is "thinking"))
    (ask! state "req-1" [{:id "q1" :header "Color" :question "Which color?" :options [{:label "red"}]}])
    (await-frame phone (typed "clarify"))
    (answer-in-t3! state "req-1")
    (await-frame phone (message-with "Color: Which color?\n\n(This question is closed.)"))
    (is (str/starts-with? (result-text (suggest! ["Show the diff"])) "Queued."))
    (run-event! state "run.updated" "run-quiet" "msg-quiet" "completed")
    (await-frame phone (activity-is "idle"))
    (caught-up! phone)
    (is (empty? (replies-shown phone)) "neither the closed card nor the earlier run's text")
    (close! phone)))

(deftest a-failed-or-stopped-run-drops-the-replies
  (let [phone (connect!)]
    (hello! phone 0)
    (doseq [status ["failed" "interrupted"]]
      (testing status
        (turn-says! phone [(str "Deploying, then " status ".")])
        (suggest! ["Deploy it again"])
        (end-run! phone status)
        (turn-says! phone [(str "The run after the " status " one.")])
        (end-run! phone "completed")
        (caught-up! phone)
        (is (empty? (replies-shown phone)))))
    (close! phone)))

(deftest a-later-suggestion-in-the-run-replaces-the-earlier
  (let [phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (turn-says! phone ["Done. Next is the deploy."])]
      (suggest! ["Deploy it"])
      (suggest! ["Deploy it to dewey" "Deploy it everywhere"])
      (run-is! (:state *env*) "completed")
      (is (= ["Deploy it to dewey" "Deploy it everywhere"] (:replies (await-frame phone (with-replies id))))))
    (close! phone)))

(deftest a-refused-list-leaves-the-earlier-list
  (let [phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (turn-says! phone ["Done. Next is the deploy."])]
      (is (not (:isError (suggest! ["Deploy it"]))))
      (doseq [[replies why] [[[] "none"]
                             [["a" "b" "c" "d" "e"] "more than 4"]
                             [["Deploy it" " "] "a blank entry"]
                             [["Deploy it\nand then rest"] "more than one line"]
                             [[(apply str (repeat 41 "x"))] "longer than 40 characters"]
                             [[42] "not text"]
                             ["Deploy it" "not a list"]]]
        (let [result (suggest! replies)]
          (is (:isError result) why)
          (is (re-find #"(?i)repl" (result-text result)) (str why ": the error says what is wrong"))))
      (run-is! (:state *env*) "completed")
      (is (= ["Deploy it"] (:replies (await-frame phone (with-replies id))))
          "the refused calls left the list as it was"))
    (close! phone)))

(deftest a-reply-counts-characters-not-utf-16-units
  (let [forty "Send the update to the family chat now 🌱"
        phone (connect!)]
    (is (= 40 (.codePointCount forty 0 (count forty))))
    (hello! phone 0)
    (let [{:keys [id]} (turn-says! phone ["Drafted the update."])]
      (is (str/starts-with? (result-text (suggest! [forty])) "Queued.") "40 characters, an emoji among them")
      (let [result (suggest! [(str "x" forty)])]
        (is (:isError result))
        (is (str/includes? (result-text result) "is 41 characters")))
      (run-is! (:state *env*) "completed")
      (is (= [forty] (:replies (await-frame phone (with-replies id))))))
    (close! phone)))

(deftest a-call-while-t3-is-out-of-reach-is-refused
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (turn-says! phone ["Ready to deploy."])]
      (suggest! ["Deploy it"])
      (swap! state assoc :down? true)
      (drop-sockets! state)
      (is (eventually #(:isError (suggest! ["Deploy it"])))
          "without T3 the bridge cannot tell which turn the call ends")
      (is (str/includes? (result-text (suggest! ["Show me the diff"])) "reconnecting"))
      (swap! state assoc :down? false)
      (is (eventually #(not (:isError (suggest! ["Deploy it"])))) "the bridge takes calls again once caught up")
      (run-is! state "completed")
      (is (= ["Deploy it"] (:replies (await-frame phone (with-replies id))))
          "the refused call changed nothing"))
    (close! phone)))

(defn- offer-keys []
  (mapv :k (sqlite/query (str (fs/path (:dir *env*) "state" "bridge.sqlite"))
                         "SELECT k FROM kv WHERE k LIKE 'offer:%' ORDER BY k")))

(deftest an-offer-whose-run-ended-unseen-is-dropped-once-caught-up
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (turn-says! phone ["Progress"])
    (suggest! ["Deploy it"])
    (close! phone)
    (is (= ["offer:run-live"] (offer-keys)))
    ;; T3 answers the resume with a snapshot that already has the run completed, so the bridge
    ;; never sees it end. An offer of a run the thread does not have, such as one of a former
    ;; main thread, is left from before.
    (restart-bridge! #(do (agent-says! state "Final answer" "run-live")
                          (run-is! state "completed")
                          (swap! state assoc :snapshot-on-resume? true)
                          (sqlite/execute! (str (fs/path (:dir *env*) "state" "bridge.sqlite"))
                                           ["INSERT INTO kv (k, v) VALUES ('offer:run-elsewhere', '{\"void\":true}')"])))
    (let [phone (connect!)]
      (hello! phone 0)
      (caught-up! phone)
      (is (empty? (offer-keys)))
      (close! phone))))

(defn- delivery-after
  "The `delivery` of phone message `id` as a phone reconnecting after `last-seq` sees it."
  [id last-seq]
  (let [phone (connect!)
        delivery (some #(when (= id (:id %)) (:delivery %)) (:history (hello! phone last-seq)))]
    (close! phone)
    delivery))

(def ^:private receipt? (comp #{"delivered" "read"} :type))

(defn- send-while-run-is!
  "Set the live run to `status`, a status of a run under way, wait until `phone` sees
  the agent thinking, then send `text` from `phone` and return its ack."
  [phone status text]
  (run-is! (:state *env*) status)
  (await-frame phone (activity-is "thinking"))
  (send-frame! phone {:type "message" :client_id (str "c-" text) :text text})
  (await-frame phone (typed "ack")))

(defn- receipt-of [id] #(and (receipt? %) (= id (:id %))))

(deftest a-message-sent-right-after-stop-is-answered
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-is! state "running")
    (await-frame phone (activity-is "thinking"))
    ;; The worker waits for T3 to take this steer until Stop and the message after it are both in.
    (swap! state assoc :hold-dispatch-replies? true)
    (send-frame! phone {:type "message" :client_id "c0" :text "and also"})
    (is (eventually #(= 1 (count (message-dispatches)))))
    (send-frame! phone {:type "stop" :chat "owner"})
    (send-frame! phone {:type "message" :client_id "c1" :text "no, do this instead"})
    (let [{:keys [id]} (await-frame phone #(and (= "ack" (:type %)) (= "c1" (:client_id %))))]
      (release-replies! state)
      (is (= {:type "delivered" :id id} (await-frame phone (receipt-of id))) "T3 queued it behind the stopping run")
      (is (= ["and also" :stop "no, do this instead"]
             (map #(if (= "message.dispatch" (:type %)) (:text %) :stop) (:commands (t3-state))))
          "T3 got them in the order the phone sent them")
      (is (= ["run-live"] (:interrupted (t3-state))))
      (run-is! state "interrupted")
      (is (= {:type "read" :id id} (await-frame phone #(and (= "read" (:type %)) (= id (:id %)))))
          "its own turn starts once the run stops")
      (is (some? (await-frame phone (message-with "echo: no, do this instead")))))
    (close! phone)))

(deftest a-stop-with-no-running-turn-stops-nothing
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "stop" :chat "owner"})
    (is (some? (await-frame phone (message-with "[bridge] Nothing to stop: no turn is running."))))
    (is (empty? (stop-commands)))
    (close! phone)))

(deftest a-stop-delayed-past-its-run-does-not-stop-the-next
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-is! state "running")
    (await-frame phone (activity-is "thinking"))
    (swap! state assoc :down? true)
    (drop-sockets! state)
    (is (eventually #(empty? (:channels (t3-state)))))
    (send-frame! phone {:type "stop" :chat "owner"})
    (hello! phone 0)
    ;; While the bridge waits for T3, the run ends and the user starts the next at the desk.
    (run-is! state "completed")
    (run-event! state "run.created" "run-next" "msg-next" "running")
    (swap! state assoc :down? false)
    (is (eventually #(seq (stop-commands))))
    (is (some? (await-frame phone #(str/includes? (str (:text %)) "T3 refused stop"))))
    (is (= [] (:interrupted (t3-state))))
    (close! phone)))

(deftest a-stop-a-restart-cut-short-goes-again-under-its-command-id
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-is! state "running")
    (await-frame phone (activity-is "thinking"))
    (swap! state assoc :withhold-stop-replies? true)
    (send-frame! phone {:type "stop" :chat "owner"})
    (is (eventually #(= 1 (count (stop-commands)))))
    (close! phone)
    (restart-bridge! #(swap! state assoc :withhold-stop-replies? false))
    (is (eventually #(= 2 (count (stop-commands)))) "the bridge sends it again")
    (is (= 1 (count (set (map :commandId (stop-commands))))) "under the same command id")
    (is (= ["run-live"] (:interrupted (t3-state))) "so T3 stops the run once")))

(deftest a-queued-message-is-delivered-until-its-turn-starts
  (let [state (:state *env*)
        phone (connect!)
        tablet (connect!)]
    (hello! phone 0)
    (hello! tablet 0)
    (let [{:keys [id seq]} (send-while-run-is! phone "starting" "when you can")]
      (is (= "sent" (:delivery (await-frame tablet (message-with "when you can")))) "stored, not yet with T3")
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 queued it")
      (is (not-any? receipt? (drain phone 500)) "not read while it waits in the queue")
      (is (= "delivered" (delivery-after id seq)))
      (run-is! state "running")
      (is (not-any? receipt? (drain phone 500)) "not read while the turn ahead of it runs")
      (run-is! state "completed")
      (is (= {:type "read" :id id} (await-frame phone receipt?)) "read once its turn starts")
      (is (some? (await-frame phone (message-with "echo: when you can"))))
      (is (= "read" (delivery-after id seq)))
      (is (= "read" (delivery-after id 0))))
    (close! phone)
    (close! tablet)))

(def ^:private held-after-failure
  "[bridge] The run failed, so T3 is holding the queued messages. Sending a new message normally releases them.")

(def ^:private held-after-stop
  "[bridge] T3 is holding the queued messages. Sending a new message normally releases them.")

(defn- notices
  "Count the messages in the phone's history whose text matches `pred`."
  [pred]
  (let [phone (connect!)
        texts (map :text (:history (hello! phone 0)))]
    (close! phone)
    (count (filter pred texts))))

(defn- held-notice? [text] (str/includes? (str text) "T3 is holding"))

(deftest a-run-that-fails-holds-the-queue-until-the-phone-sends-again
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (send-while-run-is! phone "starting" "when you can")
          _ (await-frame phone (receipt-of id))
          {other :id} (send-while-run-is! phone "starting" "and this")]
      (is (= {:type "delivered" :id other} (await-frame phone (receipt-of other))) "T3 queued both")
      (run-is! state "running")
      (run-fails! state "provider_error")
      (is (some? (await-frame phone (message-with held-after-failure))))
      (is (not-any? receipt? (drain phone 500)) "the agent has neither")
      (is (= 1 (notices #{held-after-failure})) "the phone is told once for the whole queue")
      (send-frame! phone {:type "message" :client_id "c-go" :text "go on"})
      (is (= {:type "read" :id other} (await-frame phone (receipt-of other))) "read once its turn starts")
      (is (= ["go on" "when you can" "and this"] (:sends (t3-state))) "they follow the message that released them"))
    (close! phone)))

(deftest a-run-that-fails-validation-does-not-hold-the-queue
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (send-while-run-is! phone "starting" "when you can")]
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 queued it")
      (run-is! state "running")
      (run-fails! state "validation_error")
      (is (= {:type "read" :id id} (await-frame phone (receipt-of id))) "T3 runs it next")
      (is (= ["when you can"] (:sends (t3-state))))
      (is (zero? (notices held-notice?)) "the phone hears of no hold"))
    (close! phone)))

(deftest a-stop-from-the-phone-keeps-the-queued-messages-from-the-agent
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (send-while-run-is! phone "starting" "when you can")]
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 queued it")
      (run-is! state "running")
      (send-frame! phone {:type "stop" :chat "owner"})
      (is (eventually #(= ["run-live"] (:interrupted (t3-state)))))
      (run-is! state "interrupted")
      (is (= [] (:sends (t3-state))) "T3 holds it rather than run it"))
    (close! phone)))

(deftest messages-queued-before-a-stop-wait-until-the-phone-sends-again
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (send-while-run-is! phone "starting" "when you can")]
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 queued it")
      (run-is! state "running")
      (send-frame! phone {:type "stop" :chat "owner"})
      (is (eventually #(= ["run-live"] (:interrupted (t3-state)))))
      (run-is! state "interrupted")
      (is (some? (await-frame phone (message-with held-after-stop))))
      (is (not-any? receipt? (drain phone 500)) "the agent does not have it")
      (close! phone)
      (restart-bridge!)
      (is (= 1 (notices #{held-after-stop})) "a restart does not tell it again")
      (let [phone (connect!)]
        (hello! phone 0)
        (send-frame! phone {:type "message" :client_id "c-go" :text "go on"})
        (is (= {:type "read" :id id} (await-frame phone (receipt-of id))) "read once its turn starts")
        (close! phone)))))

(deftest a-steered-message-is-read-once-the-running-turn-takes-it
  (let [phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id seq]} (send-while-run-is! phone "running" "also this")]
      (is (= {:type "read" :id id} (await-frame phone (typed "read"))))
      (is (= ["also this"] (:sends (t3-state))) "the agent got it in the running turn")
      (is (not-any? receipt? (drain phone 500)) "and it stays read")
      (is (= "read" (delivery-after id seq))))
    (close! phone)))

(deftest a-steer-sent-during-a-tool-call-is-delivered-until-the-agent-takes-it
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state assoc :in-tool-call? true)
    (let [{:keys [id seq]} (send-while-run-is! phone "running" "and this")]
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 handed it to the running turn")
      (is (not-any? receipt? (drain phone 500)) "not read while the agent is in its tool call")
      (is (= "delivered" (delivery-after id seq)))
      (agent-takes-steers! state)
      (is (= {:type "read" :id id} (await-frame phone receipt?)) "read once the agent takes it")
      (is (= ["and this"] (:sends (t3-state))))
      (is (= "read" (delivery-after id seq))))
    (close! phone)))

(deftest a-steer-not-yet-taken-stays-delivered-across-a-restart
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state assoc :in-tool-call? true)
    (let [{:keys [id]} (send-while-run-is! phone "running" "still there?")]
      (await-frame phone receipt?)
      (close! phone)
      (restart-bridge!)
      (Thread/sleep 500)
      (is (= "delivered" (delivery-after id 0)) "the restarted bridge still waits for the agent")
      (agent-takes-steers! state)
      (is (eventually #(= "read" (delivery-after id 0)))))))

(deftest a-steer-the-agent-drops-is-never-read-before-its-own-turn-starts
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state assoc :drops-steers? true)
    (let [{:keys [id]} (send-while-run-is! phone "running" "too late")]
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)))
      (is (not-any? receipt? (drain phone 500)) "not read: the agent never took it")
      (run-is! state "completed")
      (is (= {:type "read" :id id} (await-frame phone receipt?)) "T3 requeues it, then runs it as its own turn")
      (is (some? (await-frame phone (message-with "echo: too late"))))
      (is (not-any? receipt? (drain phone 500)))
      (is (= "read" (delivery-after id 0))))
    (close! phone)))

(deftest a-message-whose-turn-started-while-the-bridge-was-down-is-read-after-restart
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (let [{:keys [id]} (send-while-run-is! phone "starting" "meanwhile")]
      (await-frame phone receipt?)
      (close! phone)
      (restart-bridge! #(run-is! state "completed"))
      (is (eventually #(= "read" (delivery-after id 0)))))))

(deftest a-message-sent-to-an-idle-thread-is-read
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "hi"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (is (= {:type "read" :id id} (await-frame phone (typed "read"))))
      (is (= "read" (delivery-after id 0))))
    (is (not-any? #(= "thread.unarchive" (:type %)) (:commands (t3-state))) "a thread not archived stays as it is")
    (close! phone)))

(defn- unarchives []
  (filterv #(= "thread.unarchive" (:type %)) (:commands (t3-state))))

(deftest a-message-sent-while-a-run-starts-on-an-archived-thread-is-answered
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (archive-in-t3! state)
    (let [{:keys [id]} (send-while-run-is! phone "starting" "still there?")]
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 queued it")
      (run-is! state "completed")
      (is (= {:type "read" :id id} (await-frame phone receipt?)) "its turn starts after the one ahead")
      (is (some? (await-frame phone (message-with "echo: still there?")))))
    (is (= 1 (count (unarchives))) "the phone brought the thread back")
    (is (false? (:archived? (t3-state))))
    (let [{:keys [id]} (send-while-run-is! phone "starting" "and this")]
      (await-frame phone receipt?)
      (run-is! state "completed")
      (is (= {:type "read" :id id} (await-frame phone receipt?))))
    (is (= 1 (count (unarchives))) "a thread no longer archived is not unarchived again")
    (close! phone)))

(deftest a-thread-archived-while-the-bridge-was-down-takes-the-next-message
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "before"})
    (await-frame phone (message-with "echo: before"))
    (close! phone)
    (restart-bridge! #(archive-in-t3! state))
    (let [phone (connect!)]
      (hello! phone 0)
      (run-is! state "starting")
      (await-frame phone #(= {:type "activity" :state "thinking"} (select-keys % [:type :state])))
      (send-frame! phone {:type "message" :client_id "c2" :text "after"})
      (let [{:keys [id]} (await-frame phone (typed "ack"))]
        (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 queued it")
        (run-is! state "completed")
        (is (= {:type "read" :id id} (await-frame phone receipt?)))
        (is (= ["before" "after"] (:sends (t3-state)))))
      (close! phone))))

(deftest a-message-waiting-for-t3-reaches-a-thread-archived-meanwhile
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state assoc :down? true)
    (drop-sockets! state)
    (send-frame! phone {:type "message" :client_id "c1" :text "are you there?"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (archive-in-t3! state)
      (run-is! state "starting")
      (swap! state assoc :down? false)
      (is (= {:type "delivered" :id id} (await-frame phone receipt?)) "T3 queued it")
      (run-is! state "completed")
      (is (= {:type "read" :id id} (await-frame phone receipt?)) "its turn starts after the one ahead")
      (is (some? (await-frame phone (message-with "echo: are you there?")))))
    (is (= 1 (count (unarchives))))
    (close! phone)))

(deftest a-stop-t3-never-answers-tells-the-phone
  (with-redefs [t3/request-timeout-ms 1000]
    (let [phone (connect!)]
      (hello! phone 0)
      (run-is! (:state *env*) "running")
      (await-frame phone (activity-is "thinking"))
      (swap! (:state *env*) assoc :withhold-stop-replies? true)
      (send-frame! phone {:type "stop" :chat "owner"})
      (is (some? (await-frame phone #(str/includes? (str (:text %)) "T3 refused stop"))))
      (close! phone))))

(deftest unsupported-frames-get-an-error-and-the-connection-lives
  (let [phone (connect!)]
    (send-frame! phone {:type "screen_watch" :on true})
    (is (= "unknown_type" (:code (await-frame phone (typed "error")))))
    (send-frame! phone {:type "message" :client_id "bad" :text "  "})
    (is (= "bad_message" (:code (await-frame phone (typed "error")))))
    (is (some? (hello! phone 0)))
    (close! phone)))

;; An error that answers a phone frame names it: its client_id, and its own id.

(deftest a-tap-on-an-unknown-card-names-the-card-and-the-tap
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "clarify" :client_id "t9" :clarify_id "no-such-card" :response "Red"})
    (is (= {:type "error" :code "unknown_clarify" :client_id "t9" :clarify_id "no-such-card"}
           (await-frame phone (typed "error"))))
    (close! phone)))

(deftest a-frame-naming-a-missing-upload-is-refused-by-its-upload
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "voice" :client_id "v9" :upload_id "nope" :mime "audio/mp4"})
    (is (= {:type "error" :code "upload_missing" :client_id "v9" :upload_id "nope"} (await-frame phone (typed "error"))))
    (close! phone)))

(deftest a-frame-without-a-client-id-is-refused
  (let [phone (connect!)]
    (hello! phone 0)
    (put-upload! "u9" (.getBytes "uploaded" "UTF-8"))
    (doseq [[frame error] [[{:type "message" :text "hi"} {:type "error" :code "bad_message"}]
                           [{:type "file" :upload_id "u9" :name "x.pdf"} {:type "error" :code "bad_file" :upload_id "u9"}]
                           [{:type "voice" :upload_id "u9"} {:type "error" :code "bad_voice" :upload_id "u9"}]
                           [{:type "clarify" :clarify_id "c9" :response "Red"} {:type "error" :code "bad_clarify" :clarify_id "c9"}]]]
      (send-frame! phone frame)
      (is (= error (await-frame phone (typed "error"))) (:type frame)))
    (Thread/sleep 300)
    (is (empty? (:sends (t3-state))) "nothing reaches T3")
    (close! phone)))

(deftest a-broken-file-or-voice-frame-names-its-upload
  (let [phone (connect!)]
    (send-frame! phone {:type "file" :client_id "f9" :upload_id "not an id" :name "x.pdf"})
    (is (= {:type "error" :code "bad_file" :client_id "f9" :upload_id "not an id"} (await-frame phone (typed "error"))))
    (send-frame! phone {:type "voice" :client_id "v9" :upload_id "not an id"})
    (is (= {:type "error" :code "bad_voice" :client_id "v9" :upload_id "not an id"} (await-frame phone (typed "error"))))
    (close! phone)))

(deftest a-frame-for-an-unknown-chat-names-its-upload
  (let [phone (connect!)]
    (send-frame! phone {:type "file" :chat "nobody" :client_id "f9" :upload_id "u9" :name "x.pdf"})
    (is (= {:type "error" :code "unknown_chat" :client_id "f9" :upload_id "u9"} (await-frame phone (typed "error"))))
    (close! phone)))

(deftest an-unsupported-frame-names-its-client-id
  (let [phone (connect!)]
    (send-frame! phone {:type "screen_watch" :client_id "s9"})
    (is (= {:type "error" :code "unknown_type" :client_id "s9"} (await-frame phone (typed "error"))))
    (close! phone)))

;; The Activity screen: a snapshot of the main chat with its scheduled tasks, and usage windows.

(defn- snapshot! [phone]
  (send-frame! phone {:type "activity_get"})
  (await-frame phone (typed "activity_snapshot")))

(deftest activity-get-answers-with-the-main-chats-activity
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (is (= {:type "activity_snapshot" :crons [] :turn nil :state "idle" :label nil :needs nil :browser nil} (snapshot! phone)))
    (user-types-in-t3! state "deploy dewey" "msg-live" "run-live")
    (let [{:keys [id]} (await-frame phone (message-with "deploy dewey"))]
      (run-is! state "running")
      (await-frame phone (activity-is "thinking"))
      (is (= {:type "activity_snapshot" :crons [] :turn id :state "thinking" :label nil :needs nil :browser nil} (snapshot! phone))
          "the turn is the phone event of the message the run answers")
      (tool-call-is! state "item-cmd" "running")
      (await-frame phone (activity-is "working"))
      (is (= {:turn id :state "working"} (select-keys (snapshot! phone) [:turn :state]))))
    (run-fails! state nil)
    (await-frame phone (activity-is "failed"))
    (is (= {:turn nil :state "failed"} (select-keys (snapshot! phone) [:turn :state])))
    (close! phone)))

(def ^:private day-ms (* 24 3600 1000))

(deftest a-usage-window-keeps-its-last-40-days
  (let [phone (connect!)
        to 1765660000000]
    (send-frame! phone {:type "usage_get" :from (- to (* 30 day-ms)) :to to})
    (is (= {:type "usage" :from (- to (* 30 day-ms)) :to to :hours [] :top_runs []}
           (select-keys (await-frame phone (typed "usage")) [:type :from :to :hours :top_runs])))
    (send-frame! phone {:type "usage_get" :from (- to (* 90 day-ms)) :to to})
    (is (= {:from (- to (* 40 day-ms)) :to to} (select-keys (await-frame phone (typed "usage")) [:from :to])))
    (close! phone)))

(deftest a-broken-usage-window-is-refused
  (let [phone (connect!)]
    (doseq [frame [{:client_id "u1"} {:client_id "u1" :from 5 :to "later"} {:client_id "u1" :from 9 :to 5}]]
      (send-frame! phone (assoc frame :type "usage_get"))
      (is (= {:type "error" :code "bad_usage" :client_id "u1"} (await-frame phone (typed "error"))) (pr-str frame)))
    (close! phone)))

;; Scheduled tasks: the main thread's, from T3's scheduled-task stream.

(defn- crons-by-id [snapshot]
  (into {} (map (juxt :id identity)) (:crons snapshot)))

(defn- epoch [iso] (.toEpochMilli (java.time.Instant/parse iso)))

(deftest the-snapshot-carries-the-scheduled-tasks-of-the-chats-thread
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (schedule-in-t3! state (task "task-a" "Morning digest" {:schedule {:type "fixed_time" :timeOfDay "06:00"
                                                                       :weekdays [5 1 2 3 4]}}))
    (schedule-in-t3! state (task "task-b" "Poll the queue" {:schedule {:type "interval" :everyMs 1800000}
                                                             :enabled false :nextRunAt nil}))
    (schedule-in-t3! state (task "task-c" "Remind me" {:schedule {:type "once" :runAt "2026-12-13T09:00:00+01:00"}
                                                        :nextRunAt nil :lastRunAt "2026-12-13T08:00:00.000Z"
                                                        :lastRunStatus "succeeded" :runCount 1}))
    (schedule-in-t3! state (task "task-other" "Another chat's" {:threadId "mcp:other-thread"}))
    (schedule-in-t3! state (task "task-new" "Starts its own thread" {:threadId nil :threadMode "new_thread"}))
    (is (eventually #(= 3 (count (:crons (snapshot! phone))))))
    (let [crons (crons-by-id (snapshot! phone))]
      (is (= #{"task-a" "task-b" "task-c"} (set (keys crons))) "only the tasks that run in the chat's thread")
      (is (= {:id "task-a" :title "Morning digest" :prompt "Do Morning digest" :kind "fixed_time"
              :schedule "weekdays at 06:00" :state "active" :enabled true
              :next_run_at (epoch "2026-12-15T05:00:00.000Z") :last_run_at nil :last_status "never" :last_error nil
              :run_count 0 :runs_as {:model "claude-opus-5-5" :runtime_mode "full-access" :thread_mode "continue"}}
             (crons "task-a")))
      (is (= {:schedule "every 30 minutes" :state "paused" :enabled false :next_run_at nil}
             (select-keys (crons "task-b") [:schedule :state :enabled :next_run_at])))
      (is (= {:schedule "once" :state "completed" :last_status "succeeded" :run_count 1
              :last_run_at (epoch "2026-12-13T08:00:00.000Z")}
             (select-keys (crons "task-c") [:schedule :state :last_status :run_count :last_run_at]))
          "a one-time task that ran is done"))
    (testing "a change in T3 reaches every app as a new snapshot"
      (change-tasks! state (partial mapv #(cond-> % (= "task-a" (:id %)) (assoc :lastRunStatus "failed" :lastRunError "provider down"))))
      (is (= {:last_status "failed" :last_error "provider down"}
             (-> (await-frame phone #(= "failed" (get-in (crons-by-id %) ["task-a" :last_status])))
                 crons-by-id (get "task-a") (select-keys [:last_status :last_error])))))
    (testing "a task created while the bridge was down shows after a restart"
      (close! phone)
      (restart-bridge! #(schedule-in-t3! state (task "task-d" "Weekly report" {:schedule {:type "fixed_time" :timeOfDay "18:30" :weekdays [5]}})))
      (let [phone (connect!)]
        (is (eventually #(= "Fri at 18:30" (get-in (crons-by-id (snapshot! phone)) ["task-d" :schedule]))))
        (close! phone)))))

(defn- cron-action!
  "Send `action` on task `id` and return the answer, dropping the snapshots that came before it."
  [phone id action]
  (drain phone 200)
  (send-frame! phone {:type "cron_action" :id id :action action})
  (await-frame phone #(#{"activity_snapshot" "error"} (:type %))))

(deftest the-phone-runs-pauses-resumes-and-deletes-a-task
  (let [state (:state *env*)
        phone (connect!)
        desk (connect!)]
    (hello! phone 0)
    (hello! desk 0)
    (schedule-in-t3! state (task "task-a" "Morning digest" {}))
    (is (eventually #(seq (:crons (snapshot! phone)))))
    (drain desk 300)
    (is (= {:last_status "running" :run_count 1}
           (select-keys (first (:crons (cron-action! phone "task-a" "run"))) [:last_status :run_count])))
    (is (= {:state "paused" :enabled false} (select-keys (first (:crons (cron-action! phone "task-a" "pause"))) [:state :enabled])))
    (is (= {:state "active" :enabled true} (select-keys (first (:crons (cron-action! phone "task-a" "resume"))) [:state :enabled])))
    (is (= [] (:crons (cron-action! phone "task-a" "delete"))))
    (is (= [["scheduledTasks.runNow" "task-a"] ["scheduledTasks.setEnabled" "task-a"] ["scheduledTasks.setEnabled" "task-a"]
            ["scheduledTasks.delete" "task-a"]]
           (:task-calls (t3-state))))
    (is (= [] (:crons (await-frame desk #(and (= "activity_snapshot" (:type %)) (empty? (:crons %))))))
        "the other app sees the task go")
    (close! phone)
    (close! desk)))

(deftest a-cron-action-t3-refuses-says-why
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (schedule-in-t3! state (task "task-w" "On push" {:schedule {:type "webhook" :signature nil} :nextRunAt nil}))
    (schedule-in-t3! state (task "task-other" "Another chat's" {:threadId "mcp:other-thread"}))
    (is (eventually #(seq (:crons (snapshot! phone)))))
    (send-frame! phone {:type "cron_action" :client_id "k1" :id "task-w" :action "run"})
    (is (= {:type "error" :code "cron_refused" :client_id "k1" :id "task-w"
            :message "Webhook tasks run when their URL receives a request."}
           (await-frame phone (typed "error"))))
    (testing "a task of another thread, or none, is not this chat's"
      (doseq [id ["task-other" "task-gone"]]
        (is (= {:type "error" :code "unknown_cron" :id id} (cron-action! phone id "delete"))))
      (is (= [["scheduledTasks.runNow" "task-w"]] (:task-calls (t3-state)))))
    (testing "a broken frame"
      (doseq [frame [{:id "task-w" :action "explode"} {:action "run"} {:id "" :action "run"}]]
        (send-frame! phone (assoc frame :type "cron_action" :client_id "k2"))
        (is (= "bad_cron" (:code (await-frame phone (typed "error")))) (pr-str frame))))
    (close! phone)))

;; The Activity tab: the main thread's runs, a run's steps as MAIN and per subagent, titles from the
;; model, and the header's status line.

(defn- item!
  "Report turn item `item` of run `run-id` in thread `thread`, by default the main thread, as T3
  reports a tool call: completed, unless `item` says otherwise."
  ([state run-id item] (item! state thread-id run-id item))
  ([state thread run-id item]
   (emit-in! state thread "turn-item.updated"
             (merge {:threadId thread :runId run-id :ordinal 0 :status "completed" :title nil
                     :startedAt (clock state) :completedAt (clock state) :updatedAt (clock state)}
                    item))))

(defn- provider-turn!
  "Record provider turn `turn` of run `run-id` in thread `thread`, with the provider turn fields
  `fields`, through the run attempt it belongs to, as T3 does. It started now unless `fields` say
  otherwise."
  [state thread run-id turn fields]
  (let [attempt (str "attempt-" turn)]
    (emit-in! state thread "run-attempt.created" {:id attempt :runId run-id :attemptOrdinal 1 :status "running"})
    (emit-in! state thread "provider-turn.updated"
              (merge {:id turn :runAttemptId attempt :ordinal 1 :status "completed" :startedAt (clock state)}
                     fields))))

(defn- usage!
  "Record provider turn `turn` of run `run-id` in thread `thread` with token counts `usage`, which
  started at `at` (epoch ms), by default now."
  ([state thread run-id turn usage] (usage! state thread run-id turn usage nil))
  ([state thread run-id turn usage at]
   (provider-turn! state thread run-id turn
                   (cond-> {:turnTokenUsage (merge {:usageScope "main_agent" :hasSubagents false :usageStatus "complete"} usage)}
                     at (assoc :startedAt (str (java.time.Instant/ofEpochMilli at)))))))

(defn- subagent!
  "Report subagent `subagent` of run `run-id` in the main thread, by default a native one that runs."
  [state run-id subagent]
  (emit! state "subagent.updated"
         (merge {:threadId thread-id :runId run-id :parentNodeId "node-root" :origin "provider_native"
                 :createdBy "agent" :driver "claudeAgent" :providerInstanceId "claudeAgent" :providerThreadId nil
                 :childThreadId nil :nativeTaskRef nil :prompt "" :title nil :model nil :status "running"
                 :result nil :startedAt (clock state) :completedAt nil :updatedAt (clock state)}
                subagent)))

(defn- run-in-t3!
  "Run `run-id` for message `text` typed at the desk: it starts, `during` does its work, the agent
  answers `answer` and the run completes."
  [state run-id text answer during]
  (let [message-id (str "msg-" run-id)]
    (user-types-in-t3! state text message-id run-id)
    (run-event! state "run.created" run-id message-id "starting")
    (run-event! state "run.updated" run-id message-id "running")
    (during)
    (agent-says! state answer run-id)
    (run-event! state "run.updated" run-id message-id "completed")))

(defn- runs! [phone frame]
  (send-frame! phone (assoc frame :type "runs_get"))
  (await-frame phone (typed "runs")))

(defn- sheet! [phone frame]
  (send-frame! phone (assoc frame :type "run_get"))
  (await-frame phone #(#{"run" "error"} (:type %))))

(defn- run-update [run-id pred]
  #(and (= "run_update" (:type %)) (= run-id (get-in % [:run :id])) (pred (:run %))))

(defn- titled [run-id] (run-update run-id (comp some? :summary)))

(defn- pi-calls
  "Return the arguments of each call the bridge made to the fake pi."
  []
  (mapv #(str/split-lines (slurp (str %))) (fs/glob (fs/path (:dir *env*) "pi-calls") "*.args")))

(defn- step-view [step] (select-keys step [:title :status :detail :kind]))

;; Usage: the main thread's tokens per hour, by source.

(def ^:private hour-ms (* 3600 1000))

(defn- run-from!
  "Run `run-id`, started at `at` (epoch ms) by a message with the extra fields `message`, which spends
  `tokens` in one provider turn and does `during`."
  [state run-id at message tokens during]
  (let [message-id (str "msg-" run-id)
        started (str (java.time.Instant/ofEpochMilli at))]
    (emit! state "message.updated" (merge {:id message-id :role "user" :runId run-id :text (str "start " run-id)
                                           :streaming false :attachments [] :createdAt started}
                                          message))
    (run-event! state "run.created" run-id message-id "starting" {:requestedAt started})
    (run-event! state "run.updated" run-id message-id "running" {:requestedAt started :startedAt started})
    (during)
    (usage! state thread-id run-id (str "turn-" run-id) tokens at)
    (agent-says! state "Done." run-id)
    (run-event! state "run.updated" run-id message-id "completed" {:requestedAt started :startedAt started})))

(defn- usage-of! [phone from to]
  (send-frame! phone {:type "usage_get" :from from :to to})
  (await-frame phone (typed "usage")))

(deftest usage-counts-new-input-and-output-per-hour-by-source
  (let [state (:state *env*)
        phone (connect!)
        h (quot t3-epoch hour-ms)
        at (fn [hour minute] (+ (* hour hour-ms) (* minute 60000)))]
    (hello! phone 0)
    (run-from! state "run-you" (at (- h 2) 1) {}
               {:inputTokens 1200 :cachedInputTokens 1000 :outputTokens 300 :otherUsage {:inputTokens 90000 :outputTokens 9}}
               #(do (subagent! state "run-you" {:id "sub-d" :origin "app_owned" :childThreadId "child-d" :title "Check mali"
                                                :status "completed" :startedAt (str (java.time.Instant/ofEpochMilli (at (- h 1) 30)))})
                    (usage! state "child-d" "child-run-d" "turn-d" {:inputTokens 1500 :cachedInputTokens 1000 :outputTokens 200}
                            (at (- h 1) 30))
                    (subagent! state "run-you" {:id "sub-n" :childThreadId "child-n" :status "completed"})))
    (run-from! state "run-sched" (at (- h 1) 5) {:scheduledTaskId "task-a" :createdBy "system"}
               {:inputTokens 600 :outputTokens 100} #())
    (run-from! state "run-wake" (at (- h 1) 10) {:delegatedCompletion {:taskId "sub-d"} :createdBy "system"}
               {:inputTokens 50 :outputTokens 20} #())
    (run-from! state "run-agent" (at (- h 1) 20) {:senderThreadId "mcp:other-thread" :createdBy "agent"}
               {:inputTokens 10 :outputTokens 5} #())
    (await-frame phone (run-update "run-agent" #(= "completed" (:status %))))
    (let [from (* (- h 3) hour-ms)
          to (+ t3-epoch hour-ms)
          ;; The bridge reads the ended delegated task's thread in the background.
          _ (is (eventually #(false? (get-in (usage-of! phone from to) [:sources :subagents :partial]))))
          {:keys [hours totals sources top_runs] :as reply} (usage-of! phone from to)]
      (is (= {:from from :to to} (select-keys reply [:from :to])))
      (is (= [[(- h 2) 200 300 1000 1 0]
              [(- h 1) 1160 325 1000 3 1485]]
             hours)
          "an hour holds new input, output, cache reads, the runs started and the tokens not yours; a delegated task counts when it was launched")
      (is (= {:in 1360 :out 625 :cached 2000 :cache_hit 0.595 :partial false} totals)
          "a native subagent's otherUsage counts nowhere")
      (is (= {:you {:in 200 :out 300 :cached 1000 :cache_hit 0.833 :partial false}
              :scheduled {:in 600 :out 100 :cached 0 :cache_hit 0.0 :partial false}
              :subagents {:in 500 :out 200 :cached 1000 :cache_hit 0.667 :partial false}
              :wakes {:in 60 :out 25 :cached 0 :cache_hit 0.0 :partial false}}
             sources)
          "a wake and another agent's message both count as wakes")
      (is (= ["run-you" "run-sched" "run-wake" "run-agent"] (mapv :id top_runs))
          "the runs that spent the most, their delegated tasks included")
      (is (= {:in 200 :out 300 :subagents 700} (select-keys (:tokens (first top_runs)) [:in :out :subagents]))))
    (testing "a window counts the turns that started in it"
      (let [{:keys [hours sources top_runs]} (usage-of! phone (* (- h 1) hour-ms) (+ t3-epoch hour-ms))]
        (is (= [(- h 1)] (mapv first hours)))
        (is (= {:in 0 :out 0} (select-keys (:you sources) [:in :out])))
        (is (= 700 (+ (get-in sources [:subagents :in]) (get-in sources [:subagents :out]))))
        (is (= ["run-sched" "run-you" "run-wake" "run-agent"] (mapv :id top_runs))
            "a run that started before the window counts by its delegated task's turns in it")
        (is (= {:in 0 :out 0 :subagents 700} (select-keys (:tokens (second top_runs)) [:in :out :subagents])))))
    (close! phone)))

;; Scheduled tasks and usage, review round 1: turns counted when each started, the window's own
;; top runs, partial windows, usage reads bounded by the window, task lists off T3's socket, and the
;; settings a task runs with.

(defn- iso [ms] (str (java.time.Instant/ofEpochMilli ms)))

(def ^:private minute-ms 60000)

(defn- yesterday-midnight
  "Return when yesterday started in the local time zone, in ms since the epoch."
  []
  (let [zone (java.time.ZoneId/systemDefault)]
    (-> (java.time.LocalDate/now zone) (.minusDays 1) (.atStartOfDay zone) .toInstant .toEpochMilli)))

(deftest a-turn-counts-in-the-hour-it-started
  (let [state (:state *env*)
        phone (connect!)
        midnight (yesterday-midnight)
        late (- midnight (* 5 minute-ms))]
    (hello! phone 0)
    (run-from! state "run-late" late {} {:inputTokens 500 :outputTokens 50}
               #(do (usage! state thread-id "run-late" "turn-late-2" {:inputTokens 300 :outputTokens 30}
                            (+ midnight (* 10 minute-ms)))
                    (subagent! state "run-late" {:id "sub-late" :origin "app_owned" :childThreadId "child-late"
                                                 :title "Overnight" :status "completed"
                                                 :startedAt (iso (- midnight (* 2 minute-ms)))})
                    (usage! state "child-late" "child-run-late" "turn-late-d1" {:inputTokens 40 :outputTokens 4}
                            (- midnight minute-ms))
                    (usage! state "child-late" "child-run-late" "turn-late-d2" {:inputTokens 70 :outputTokens 7}
                            (+ midnight (* 20 minute-ms)))))
    (await-frame phone (run-update "run-late" #(= "completed" (:status %))))
    (let [day-before (- midnight day-ms)
          day-after (+ midnight day-ms)]
      (is (eventually #(false? (get-in (usage-of! phone day-before midnight) [:sources :subagents :partial]))))
      (let [before (usage-of! phone day-before midnight)
            after (usage-of! phone midnight day-after)]
        (is (= [[(quot late hour-ms) 540 54 0 1 44]] (:hours before))
            "the run's first turn and its delegate's first turn count before midnight")
        (is (= [[(quot midnight hour-ms) 370 37 0 0 77]] (:hours after))
            "the turns that started after midnight count after it, though the run started before")
        (is (= {:you {:in 300 :out 30} :subagents {:in 70 :out 7}}
               (update-vals (select-keys (:sources after) [:you :subagents]) #(select-keys % [:in :out]))))))
    (close! phone)))

(deftest top-runs-rank-what-each-run-spent-in-the-window
  (let [state (:state *env*)
        phone (connect!)
        w (- (quot t3-epoch hour-ms) 10)
        at #(* % hour-ms)]
    (hello! phone 0)
    (run-from! state "run-p" (at (- w 20)) {} {:inputTokens 1000 :outputTokens 100}
               #(do (subagent! state "run-p" {:id "sub-p" :origin "app_owned" :childThreadId "child-p" :title "Long job"
                                              :status "completed" :startedAt (iso (at (- w 19)))})
                    (usage! state "child-p" "child-run-p" "turn-p" {:inputTokens 600 :outputTokens 60} (at (+ w 1)))))
    (run-from! state "run-q" (at (+ w 2)) {} {:inputTokens 200 :outputTokens 20}
               #(do (subagent! state "run-q" {:id "sub-q" :origin "app_owned" :childThreadId "child-q" :title "Later job"
                                              :status "completed" :startedAt (iso (at (+ w 3)))})
                    (usage! state "child-q" "child-run-q" "turn-q" {:inputTokens 5000 :outputTokens 500} (at (+ w 5)))))
    (await-frame phone (run-update "run-q" #(= "completed" (:status %))))
    (is (eventually #(false? (get-in (usage-of! phone (at w) (at (+ w 4))) [:sources :subagents :partial]))))
    (let [{:keys [top_runs]} (usage-of! phone (at w) (at (+ w 4)))]
      (is (= ["run-p" "run-q"] (mapv :id top_runs))
          "a run that started before the window ranks by its delegated task's turns in it")
      (is (= [{:in 0 :out 0 :subagents 660} {:in 200 :out 20}]
             (mapv #(select-keys (:tokens %) [:in :out :subagents]) top_runs))
          "each run shows what it spent in the window"))
    (is (= {:in 200 :out 20 :subagents 5500}
           (select-keys (get-in (sheet! phone {:run "run-q"}) [:run :tokens]) [:in :out :subagents]))
        "the run sheet keeps the run's lifetime totals")
    (close! phone)))

(deftest a-turn-that-ended-without-counts-leaves-the-window-partial
  (let [state (:state *env*)
        phone (connect!)
        start (* (dec (quot t3-epoch hour-ms)) hour-ms)]
    (hello! phone 0)
    (run-from! state "run-c" start {} {:inputTokens 100 :outputTokens 10}
               ;; T3's recovery cancels a turn that started, before the provider counted it.
               #(provider-turn! state thread-id "run-c" "turn-c-lost" {:status "cancelled" :startedAt (iso (+ start 1000))
                                                                       :completedAt (iso (+ start 2000))}))
    (await-frame phone (run-update "run-c" #(= "completed" (:status %))))
    (let [{:keys [totals sources]} (usage-of! phone (- start hour-ms) (+ t3-epoch hour-ms))]
      (is (= {:in 100 :out 10 :partial true} (select-keys totals [:in :out :partial])))
      (is (= {:you true :scheduled false} (update-vals (select-keys sources [:you :scheduled]) :partial))))
    (is (true? (get-in (runs! phone {}) [:runs 0 :tokens :partial])) "the run's own total is partial too")
    (close! phone)))

(deftest a-window-before-the-bridges-history-is-partial
  (let [phone (connect!)
        now (System/currentTimeMillis)]
    (hello! phone 0)
    (is (eventually #(false? (get-in (usage-of! phone (- now (* 10 day-ms)) now) [:totals :partial])))
        "the bridge holds the thread's runs of the last 30 days")
    (let [{:keys [totals sources]} (usage-of! phone (- now (* 35 day-ms)) now)]
      (is (true? (:partial totals)) "it does not hold the runs before")
      (is (every? :partial (vals sources))))
    (close! phone)))

(deftest a-top-run-is-partial-while-its-delegate-read-is-pending
  (let [state (:state *env*)
        phone (connect!)
        start (* (dec (quot t3-epoch hour-ms)) hour-ms)
        window [(- start hour-ms) (+ t3-epoch hour-ms)]]
    (hello! phone 0)
    (swap! state update :hold-reads-of conj "child-h")
    (run-from! state "run-h" start {} {:inputTokens 100 :outputTokens 10}
               #(do (usage! state "child-h" "cr-h" "turn-h" {:inputTokens 60 :outputTokens 6} (+ start 1000))
                    (subagent! state "run-h" {:id "sub-h" :origin "app_owned" :childThreadId "child-h"
                                              :title "Held" :status "completed"})))
    (await-frame phone (run-update "run-h" #(= "completed" (:status %))))
    (is (eventually #(seq (:held-reads (t3-state)))) "T3 holds the delegate's read")
    (let [{:keys [sources top_runs]} (apply usage-of! phone window)]
      (is (true? (get-in sources [:subagents :partial])))
      (is (= [["run-h" true]] (mapv (juxt :id (comp :partial :tokens)) top_runs))
          "the run whose delegate is unread is partial"))
    (release-reads! state)
    (is (eventually #(= [["run-h" false 66]]
                        (mapv (juxt :id (comp :partial :tokens) (comp :subagents :tokens))
                              (:top_runs (apply usage-of! phone window))))))
    (close! phone)))

(defn- query-plan
  "Return the lines of SQLite's plan for `sql` in the bridge's database, as `EXPLAIN QUERY PLAN`
  prints them."
  [sql]
  (let [db (sqlite/open (str (fs/path (:dir *env*) "state" "bridge.sqlite")) {})
        params (count (re-seq #"\?" (str/replace sql #"'[^']*'" "")))]
    (try (mapv :detail (sqlite/query db (into [(str "EXPLAIN QUERY PLAN " sql)] (repeat params 1))))
         (finally (sqlite/close! db)))))

(deftest a-usage-read-walks-only-its-window
  (let [statements (some-> (resolve 't3-dots-bridge.store/window-sql) deref)]
    (is (= #{:turns :delegate-turns :runs-started :unread-delegate} (set (keys statements))))
    (doseq [[k sql] statements
            :let [plan (query-plan sql)
                  subqueries (set (keep #(second (re-find #"^(?:CO-ROUTINE|MATERIALIZE) (\w+)" %)) plan))]]
      (is (re-find #"[<>]\?" (first (filter #(re-find #"^(SEARCH|SCAN) " %) plan)))
          (str k " starts from a range of the window's timestamps: " plan))
      (is (every? #(subqueries (second (re-find #"^SCAN (\w+)" %))) (filter #(str/starts-with? % "SCAN ") plan))
          (str k " scans no table: " plan)))))

(deftest a-task-list-never-holds-up-t3s-socket
  (let [state (:state *env*)
        store-lock (:lock (:store @(:bridge *env*)))
        phone (connect!)]
    (hello! phone 0)
    (schedule-in-t3! state (task "task-a" "Morning digest" {}))
    (is (eventually #(seq (:crons (snapshot! phone)))))
    (let [busy (promise)
          done (promise)
          holder (future (locking store-lock (deliver busy true) @done))
          acks (count (:acks (t3-state)))]
      @busy
      (try
        (schedule-in-t3! state (task "task-b" "Poll the queue" {}))
        (schedule-in-t3! state (task "task-c" "Weekly report" {}))
        (is (eventually #(<= (+ acks 2) (count (:acks (t3-state)))))
            "T3's task lists are acknowledged while the store is busy")
        (finally (deliver done true) @holder)))
    (is (eventually #(= #{"task-a" "task-b" "task-c"} (set (map :id (:crons (snapshot! phone)))))))
    (close! phone)))

(defn- thread-settings-in-t3!
  "Change the thread's model and runtime mode at the desk; T3 sends the whole thread with the event."
  [state model runtime-mode]
  (emit! state "thread.model-selection-updated" {:id thread-id :archivedAt nil :runtimeMode runtime-mode
                                                 :modelSelection {:instanceId "pi" :model model}}))

(deftest a-task-runs-as-its-chat-runs-now
  (let [state (:state *env*)
        phone (connect!)
        runs-as #(get-in (crons-by-id %) ["task-a" :runs_as])]
    (hello! phone 0)
    (schedule-in-t3! state (task "task-a" "Morning digest" {:modelSelection {:instanceId "claudeAgent" :model "claude-sonnet-5-5"}
                                                             :runtimeMode "approval-required"}))
    (is (eventually #(= {:model "claude-opus-5-5" :runtime_mode "full-access" :thread_mode "continue"} (runs-as (snapshot! phone))))
        "T3 runs a task bound to the chat with the thread's model and mode, not the task's")
    (thread-settings-in-t3! state "gpt-6.2-astra" "approval-required")
    (is (= {:model "gpt-6.2-astra" :runtime_mode "approval-required" :thread_mode "continue"}
           (runs-as (await-frame phone #(= "gpt-6.2-astra" (:model (runs-as %))))))
        "a change at the desk reaches the app")
    (close! phone)
    (restart-bridge!)
    (let [phone (connect!)]
      (is (eventually #(= "gpt-6.2-astra" (:model (runs-as (snapshot! phone))))) "and holds after a restart")
      (close! phone))))

(deftest runs-come-newest-first-with-titles-the-model-wrote
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "check the backups"})
    (let [{ack-id :id} (await-frame phone (typed "ack"))
          {first-run :run} (await-frame phone (titled (get-in (await-frame phone (typed "run_update")) [:run :id])))]
      (is (= {:title "check the backups" :summary "The agent handled check the backups." :status "completed"
              :origin "you" :message_id ack-id}
             (select-keys first-run [:title :summary :status :origin :message_id]))
          "the title and summary are the model's; the message is the phone's")
      (run-in-t3! state "run-2" "deploy dewey\nwith the new kernel" "Deployed." #())
      (is (= {:title "deploy dewey" :summary "The agent handled deploy dewey."}
             (select-keys (:run (await-frame phone (titled "run-2"))) [:title :summary])))
      (let [{:keys [runs before]} (runs! phone {})]
        (is (= ["run-2" (:id first-run)] (mapv :id runs)) "newest first")
        (is (nil? before) "one page holds them all")
        (is (every? #(and (:started_at %) (:ended_at %) (<= (:started_at %) (:ended_at %))) runs)))
      (testing "pi runs headless with the configured provider and model"
        (is (= 2 (count (pi-calls))))
        (is (every? #(and (= "-p" (first %)) (some #{"--no-session"} %) (some #{"--no-tools"} %)
                          (= ["--provider" "cliproxy" "--model" "claude-haiku-5-5"]
                             (take 4 (drop-while (complement #{"--provider"}) %))))
                    (pi-calls))))
      (testing "a restart keeps the runs and their titles, and asks the model nothing again"
        (close! phone)
        (restart-bridge!)
        (let [phone (connect!)]
          (is (= ["deploy dewey" "check the backups"] (mapv :title (:runs (runs! phone {})))))
          (Thread/sleep 500)
          (is (= 2 (count (pi-calls))))
          (close! phone))))))

(deftest a-run-the-model-cannot-title-keeps-the-first-line-of-the-message
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-in-t3! state "run-f" "please-fail the deploy\nand more" "It failed halfway.\nDetails follow." #())
    (is (= {:title "please-fail the deploy" :summary "It failed halfway."}
           (select-keys (:run (await-frame phone (titled "run-f"))) [:title :summary])))
    (close! phone)))

(deftest runs-come-thirty-a-page
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (doseq [i (range 1 36)]
      (run-event! state "run.created" (str "run-" i) (str "msg-" i) "queued"))
    (await-frame phone (run-update "run-35" (constantly true)))
    (let [{:keys [runs before]} (runs! phone {:limit 100})]
      (is (= (mapv #(str "run-" %) (range 35 5 -1)) (mapv :id runs)))
      (is (every? #(= "queued" (:status %)) runs))
      (is (= (mapv #(str "run-" %) (range 5 0 -1)) (mapv :id (:runs (runs! phone {:before before})))))
      (is (nil? (:before (runs! phone {:before before})))))
    (is (= ["run-35" "run-34"] (mapv :id (:runs (runs! phone {:limit 2})))))
    (close! phone)))

(deftest a-run-sheet-groups-its-steps-as-main-and-per-subagent
  (let [state (:state *env*)
        phone (connect!)
        long-prompt (str "Look at every snapshot on mali and tell me which ones are older than ninety days, "
                         "since the pool is nearly full\nand more")]
    (hello! phone 0)
    (run-in-t3! state "run-s" "why is mali full" "Mali's pool was full."
                #(do (item! state "run-s" {:id "i1" :type "command_execution" :title "Ran zfs list" :input "zfs list" :exitCode 0})
                     (item! state "run-s" {:id "i2" :type "command_execution" :input "zfs destroy tank@old" :exitCode 1})
                     (item! state "run-s" {:id "i3" :type "file_change" :fileName "hosts/mali/zrepl.nix" :additions 4 :deletions 1})
                     (subagent! state "run-s" {:id "sub-d" :origin "app_owned" :childThreadId "child-d"
                                               :title "Check mali pool usage" :model "claude-sonnet-5-5" :status "completed"})
                     (item! state "child-d" "child-run-d" {:id "c1" :type "command_execution" :title "Ran zpool list" :input "zpool list"})
                     (usage! state "child-d" "child-run-d" "turn-d" {:inputTokens 1500 :cachedInputTokens 1000 :outputTokens 200})
                     (subagent! state "run-s" {:id "sub-n" :prompt long-prompt :childThreadId "child-n" :status "completed"
                                               :model "claude-haiku-5-5"})
                     (item! state "child-n" nil {:id "n1" :type "file_search" :pattern "*.nix" :results [{:fileName "a.nix"}]})
                     (usage! state thread-id "run-s" "turn-s" {:inputTokens 52000 :cachedInputTokens 50000
                                                               :cacheCreationTokens 400 :outputTokens 900
                                                               :otherUsage {:inputTokens 90000 :outputTokens 9}})))
    (await-frame phone (titled "run-s"))
    (let [{:keys [run result groups more_groups]} (sheet! phone {:run "run-s"})
          [main delegated native] groups]
      (is (= {:steps 3 :failed_steps 1 :subagents 2
              :tokens {:in 2000 :out 900 :cached 50000 :cache_hit 0.962 :partial false :subagents 700}}
             (select-keys run [:steps :failed_steps :subagents :tokens]))
          "new input and output; cache reads apart; subagents counts the delegated task's own turns")
      (is (= "Mali's pool was full." result))
      (is (nil? more_groups))
      (is (= {:key "main" :label "MAIN" :model "claude-opus-5-5" :status "completed" :earlier nil}
             (select-keys main [:key :label :model :status :earlier])))
      (is (= [{:kind "command" :status "completed" :title "Ran zfs list" :detail "zfs list"}
              {:kind "command" :status "failed" :title "Ran zfs destroy tank@old" :detail "exit 1: zfs destroy tank@old"}
              {:kind "edit" :status "completed" :title "Edited hosts/mali/zrepl.nix" :detail "hosts/mali/zrepl.nix +4 -1"}]
             (mapv step-view (:steps main))))
      (is (= {:key "sub-d" :label "SUBAGENT 01" :title "Check mali pool usage" :model "claude-sonnet-5-5"
              :status "completed" :tokens {:in 500 :out 200 :cached 1000 :cache_hit 0.667 :partial false}}
             (select-keys delegated [:key :label :title :model :status :tokens]))
          "a delegated task's tokens are its child thread's turns")
      (is (= ["Ran zpool list"] (mapv :title (:steps delegated))))
      (is (= {:key "sub-n" :label "SUBAGENT 02" :tokens nil
              :title "Look at every snapshot on mali and tell me which ones are older than ninety d..."}
             (select-keys native [:key :label :title :tokens]))
          "a native subagent has no tokens of its own, and no title but its prompt")
      (is (= [{:kind "search" :status "completed" :title "Searched files" :detail "*.nix (1 results)"}]
             (mapv step-view (:steps native)))))
    (testing "an ended child is read once"
      (sheet! phone {:run "run-s"})
      (is (= 1 (count (filter #(= "child-d" (:threadId %)) (:subscriptions (t3-state))))))
      (is (eventually #(= #{"child-d" "child-n"} (disj (set (:interrupted-streams (t3-state))) thread-id)))
          "each read is a one-time snapshot; the main thread was read once for its history"))
    (close! phone)))

(deftest earlier-steps-come-a-page-at-a-time
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-in-t3! state "run-p" "many steps" "Done."
                #(dotimes [i 45]
                   (item! state "run-p" {:id (str "p" i) :type "command_execution" :title (str "step " i) :input "true" :ordinal i})))
    (await-frame phone (titled "run-p"))
    (let [main (first (:groups (sheet! phone {:run "run-p"})))
          page (sheet! phone {:run "run-p" :group "main" :before (:earlier main)})]
      (is (= (mapv #(str "step " %) (range 5 45)) (mapv :title (:steps main))) "the newest 40, oldest first")
      (is (= "main" (:group page)))
      (is (= [(mapv #(str "step " %) (range 0 5))] (mapv #(mapv :title (:steps %)) (:groups page))))
      (is (nil? (:earlier (first (:groups page))))))
    (close! phone)))

(deftest a-watched-run-streams-its-steps-and-its-running-subagent
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (user-types-in-t3! state "watch me" "msg-w" "run-w")
    (run-event! state "run.created" "run-w" "msg-w" "starting")
    (run-event! state "run.updated" "run-w" "msg-w" "running")
    (await-frame phone (run-update "run-w" #(= "running" (:status %))))
    (send-frame! phone {:type "run_watch" :run "run-w"})
    (is (= "running" (get-in (sheet! phone {:run "run-w"}) [:run :status])))
    (item! state "run-w" {:id "w1" :type "command_execution" :title "Ran nix build" :input "nix build"
                          :status "running" :completedAt nil})
    (is (= {:type "run_steps" :run "run-w" :group "main"
            :header {:key "main" :label "MAIN" :title nil :model "claude-opus-5-5" :status "running"}
            :steps [{:id "w1" :kind "command" :status "running" :title "Ran nix build" :detail "nix build"}]}
           (update (await-frame phone (typed "run_steps")) :steps (partial mapv #(dissoc % :at)))))
    (subagent! state "run-w" {:id "sub-w" :origin "app_owned" :childThreadId "child-w" :title "Review the change"})
    (is (= {:group "sub-w" :header {:key "sub-w" :label "SUBAGENT 01" :title "Review the change" :model nil
                                    :status "running" :tokens nil}
            :steps []}
           (select-keys (await-frame phone #(= "sub-w" (:group %))) [:group :header :steps])))
    (is (eventually #(some (comp #{"child-w"} :threadId) (:subscriptions (t3-state))))
        "the bridge follows the running subagent's thread")
    (Thread/sleep 300)
    (item! state "child-w" "child-run-w" {:id "cw1" :type "web_search" :patterns ["nix flake docs"] :status "running"})
    (is (= [{:kind "web" :status "running" :title "Searched the web" :detail "nix flake docs"}]
           (mapv step-view (:steps (await-frame phone #(and (= "sub-w" (:group %)) (seq (:steps %))))))))
    (testing "closing the sheet stops the live steps and the child's subscription"
      (send-frame! phone {:type "run_watch" :run nil})
      (is (eventually #(some #{"child-w"} (:interrupted-streams (t3-state)))))
      (item! state "run-w" {:id "w2" :type "command_execution" :input "ls"})
      (is (not-any? (typed "run_steps") (drain phone 500))))
    (close! phone)))

(deftest the-header-names-the-running-step-and-what-the-agent-needs
  (let [state (:state *env*)
        phone (connect!)
        activity #(await-frame phone (fn [f] (and (= "activity" (:type f)) (% f))))]
    (hello! phone 0)
    (user-types-in-t3! state "deploy" "msg-live" "run-live")
    (run-is! state "running")
    (tool-call-is! state "item-cmd" "running")
    (is (= {:state "working" :label "Ran ls" :needs nil}
           (select-keys (activity #(= "working" (:state %))) [:state :label :needs])))
    (emit! state "runtime-request.updated" {:id "req-1" :kind "command" :status "pending"})
    (is (some? (activity #(= "approval" (:needs %)))) "an approval waits")
    (emit! state "runtime-request.updated" {:id "req-1" :kind "command" :status "resolved"})
    (is (some? (activity #(nil? (:needs %)))))
    (ask! state "req-2" [{:id "q" :header "Pick" :question "Which host?" :options [{:label "dewey" :description "d"}]}])
    (is (= {:state "idle" :needs "answer"} (select-keys (activity #(= "answer" (:needs %))) [:state :needs])))
    (close! phone)))

(deftest a-sheet-shows-eight-subagents-and-fits-in-64-kib
  (let [state (:state *env*)
        phone (connect!)
        long-title (apply str (repeat 300 "x"))]
    (hello! phone 0)
    (run-in-t3! state "run-b" "fan out" "Done."
                #(doseq [n (range 10)
                         :let [child (str "child-" n)]]
                   (subagent! state "run-b" {:id (str "sub-" n) :childThreadId child :title (str "agent " n) :status "completed"})
                   (dotimes [i 40]
                     (item! state child (str "child-run-" n)
                            {:id (str "s" n "-" i) :type "command_execution" :title long-title :input long-title :ordinal i}))))
    (await-frame phone (titled "run-b"))
    (let [reply (sheet! phone {:run "run-b"})]
      (is (<= (count (.getBytes ^String (json/generate-string reply) "UTF-8")) (* 64 1024)))
      (is (= (into ["main"] (map #(str "sub-" %) (range 8))) (mapv :key (:groups reply))))
      (is (= ["sub-8" "sub-9"] (mapv :key (:more_groups reply))) "the rest arrive on request")
      (is (every? #(<= (count (:title %)) 120) (mapcat :steps (:groups reply))))
      (is (every? #(<= (count (:detail %)) 240) (mapcat :steps (:groups reply))))
      (is (every? :earlier (rest (:groups reply))) "a shortened group says where its earlier steps start")
      (let [{:keys [groups group]} (sheet! phone {:run "run-b" :group "sub-9"})]
        (is (= "sub-9" group))
        (is (= ["sub-9"] (mapv :key groups)))
        (is (seq (:steps (first groups))))))
    (close! phone)))

(deftest a-sheet-for-an-unknown-run-or-cursor-is-refused
  (let [phone (connect!)]
    (is (= {:type "error" :code "unknown_run" :run "nope"} (sheet! phone {:run "nope"})))
    (send-frame! phone {:type "runs_get" :before "%%%"})
    (is (= {:type "error" :code "bad_cursor"} (await-frame phone (typed "error"))))
    (send-frame! phone {:type "run_get" :client_id "r1"})
    (is (= {:type "error" :code "bad_run" :client_id "r1"} (await-frame phone (typed "error"))))
    (close! phone)))

;; Review round 1 of the Activity tab: delegate follow-ups, history before T3's window, late
;; snapshots, failed and slow child reads, run totals, titles and frame budgets.

(defn- child-run!
  "Report run `run-id` of child thread `child` in `status`: a follow-up of delegated task `task`, or
  the thread's original task when nil, as T3 marks them (Orchestrator.ts:11106)."
  [state child run-id task status]
  (emit-in! state child "run.updated"
            (cond-> {:id run-id :threadId child :ordinal 1 :status status :userMessageId (str "msg-" run-id)
                     :modelSelection {:instanceId "claudeAgent" :model "claude-sonnet-5-5"}
                     :requestedAt (clock state) :startedAt (clock state)
                     :completedAt (when (= "completed" status) (clock state))}
              task (assoc :delegatedTaskId task))))

(defn- group-totals
  "Map each subagent group of sheet `groups` to its step titles and its new input plus output."
  [groups]
  (into {} (for [{:keys [key steps tokens]} groups :when (not= "main" key)]
             [key {:steps (mapv :title steps) :tokens (some-> tokens ((juxt :in :out)) (->> (apply +)))}])))

(deftest a-delegate-follow-up-has-its-own-steps-and-tokens
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-in-t3! state "run-f" "review twice" "Reviewed."
                #(do (usage! state thread-id "run-f" "turn-f" {:inputTokens 100 :outputTokens 1})
                     (subagent! state "run-f" {:id "sub-a" :origin "app_owned" :childThreadId "child-r"
                                               :title "Review" :status "completed"})
                     (child-run! state "child-r" "cr-1" nil "completed")
                     (item! state "child-r" "cr-1" {:id "r1" :type "command_execution" :title "Ran the review" :input "a"})
                     (usage! state "child-r" "cr-1" "turn-r1" {:inputTokens 6 :outputTokens 4})
                     (subagent! state "run-f" {:id "sub-b" :origin "app_owned" :childThreadId "child-r"
                                               :title "Review" :status "completed"})
                     (child-run! state "child-r" "cr-2" "sub-b" "completed")
                     (item! state "child-r" "cr-2" {:id "r2" :type "command_execution" :title "Ran the follow-up" :input "b"})
                     (usage! state "child-r" "cr-2" "turn-r2" {:inputTokens 20 :outputTokens 10})))
    (await-frame phone (titled "run-f"))
    (let [{:keys [run groups]} (sheet! phone {:run "run-f"})]
      (is (= {"sub-a" {:steps ["Ran the review"] :tokens 10} "sub-b" {:steps ["Ran the follow-up"] :tokens 30}}
             (group-totals groups)))
      (is (= 40 (get-in run [:tokens :subagents]))))
    (testing "a running follow-up's live steps reach its own group"
      (subagent! state "run-f" {:id "sub-c" :origin "app_owned" :childThreadId "child-r" :title "Review"})
      (child-run! state "child-r" "cr-3" "sub-c" "running")
      (send-frame! phone {:type "run_watch" :run "run-f"})
      (is (eventually #(some (comp #{"child-r"} :threadId) (:subscriptions (t3-state)))))
      (Thread/sleep 300)
      (item! state "child-r" "cr-3" {:id "r3" :type "command_execution" :title "Ran the third" :input "c" :status "running"})
      (is (= "sub-c" (:group (await-frame phone #(and (= "run_steps" (:type %)) (= "r3" (get-in % [:steps 0 :id]))))))))
    (close! phone)))

(defn- drop-activity-tables!
  "Drop every table but those the bridge kept before it served the Activity tab, as an existing
  bridge's state looks when this version first starts on it."
  []
  (let [db (sqlite/open (str (fs/path (:dir *env*) "state" "bridge.sqlite")) {})]
    (try
      (doseq [{:keys [name]} (sqlite/query db "SELECT name FROM sqlite_master WHERE type = 'table'")
              :when (not (#{"events" "kv" "outbox" "uploads" "sqlite_sequence"} name))]
        (sqlite/execute! db (str "DROP TABLE " name)))
      (sqlite/execute! db "DELETE FROM kv WHERE k NOT LIKE 'cursor:%'")
      (finally (sqlite/close! db)))))

(deftest an-existing-bridge-reads-the-runs-before-t3s-window
  (let [state (:state *env*)
        phone (connect!)
        old (str (java.time.Instant/ofEpochMilli (- (System/currentTimeMillis) (* 40 day-ms))))]
    (hello! phone 0)
    (run-event! state "run.created" "run-old" "msg-old" "completed" {:requestedAt old :startedAt old :completedAt old})
    (doseq [i (range 1 6)]
      (run-in-t3! state (str "run-" i) (str "task " i) "Done." #(item! state (str "run-" i) {:id (str "h" i) :type "web_search" :patterns ["x"]})))
    (await-frame phone (titled "run-5"))
    (close! phone)
    (restart-bridge! #(do (drop-activity-tables!) (swap! state assoc :projection-window 2)))
    (let [phone (connect!)]
      (is (eventually #(= (mapv (partial str "task ") (range 5 0 -1)) (mapv :title (:runs (runs! phone {})))))
          "the runs of the last 30 days, with their text, those before T3's window too")
      (is (= [{:kind "web" :status "completed" :title "Searched the web" :detail "x"}]
             (mapv step-view (:steps (first (:groups (sheet! phone {:run "run-1"})))))))
      (close! phone))))

(deftest a-late-history-read-never-undoes-a-newer-subagent
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (user-types-in-t3! state "fan out" "msg-r" "run-r")
    (run-event! state "run.created" "run-r" "msg-r" "starting")
    (run-event! state "run.updated" "run-r" "msg-r" "running")
    (subagent! state "run-r" {:id "sub-r" :title "Look around"})
    (await-frame phone (run-update "run-r" #(= "running" (:status %))))
    (close! phone)
    (restart-bridge! #(do (drop-activity-tables!) (swap! state update :hold-reads-of conj thread-id)))
    (is (eventually #(seq (:held-reads (t3-state)))) "T3 has the history read, as of a running subagent")
    (let [phone (connect!)
          sub-status #(get-in (vec (:groups (sheet! phone {:run "run-r"}))) [1 :status])]
      (subagent! state "run-r" {:id "sub-r" :title "Look around" :status "completed" :completedAt (clock state)})
      (is (eventually #(= "completed" (sub-status))))
      (release-reads! state)
      (Thread/sleep 1000)
      (is (= "completed" (sub-status)))
      (close! phone))))

(deftest a-late-child-snapshot-never-undoes-a-newer-step
  (let [state (:state *env*)
        phone (connect!)
        started (clock state)
        step {:id "l1" :type "command_execution" :title "Ran nix build" :input "nix build" :startedAt started}]
    (hello! phone 0)
    (user-types-in-t3! state "build it" "msg-l" "run-l")
    (run-event! state "run.created" "run-l" "msg-l" "starting")
    (run-event! state "run.updated" "run-l" "msg-l" "running")
    (subagent! state "run-l" {:id "sub-l" :origin "app_owned" :childThreadId "child-l" :title "Build"})
    (child-run! state "child-l" "cr-l" nil "running")
    (item! state "child-l" "cr-l" (assoc step :status "running" :completedAt nil))
    (await-frame phone (run-update "run-l" #(= "running" (:status %))))
    (send-frame! phone {:type "run_watch" :run "run-l"})
    (is (eventually #(some (comp #{"child-l"} :threadId) (:subscriptions (t3-state)))))
    (Thread/sleep 300)
    (swap! state update :hold-reads-of conj "child-l")
    (send-frame! phone {:type "run_get" :run "run-l"})
    (is (eventually #(seq (:held-reads (t3-state)))) "T3 has the sheet's read, as of a running step")
    (item! state "child-l" "cr-l" (assoc step :status "completed"))
    (await-frame phone #(and (= "sub-l" (:group %)) (= "completed" (get-in % [:steps 0 :status]))))
    (agent-says! state "Built." "run-l")
    (run-event! state "run.updated" "run-l" "msg-l" "completed")
    (await-frame phone (run-update "run-l" #(= "completed" (:status %))))
    (release-reads! state)
    (let [{:keys [run groups]} (await-frame phone (typed "run"))]
      (is (= {:run "completed" :step "completed"}
             {:run (:status run) :step (get-in (vec groups) [1 :steps 0 :status])})))
    (is (= "completed" (get-in (vec (:groups (sheet! phone {:run "run-l"}))) [1 :steps 0 :status])))
    (close! phone)))

(deftest a-subagent-t3-cannot-read-says-so
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state update :refuse-reads-of conj "child-x")
    (run-in-t3! state "run-x" "delegate it" "Delegated."
                #(do (usage! state thread-id "run-x" "turn-x" {:inputTokens 100 :outputTokens 1})
                     (subagent! state "run-x" {:id "sub-x" :origin "app_owned" :childThreadId "child-x"
                                               :title "Work" :status "completed"})
                     (item! state "child-x" "cr-x" {:id "x1" :type "command_execution" :input "true"})))
    (await-frame phone (titled "run-x"))
    (let [{:keys [run groups]} (sheet! phone {:run "run-x"})
          group (second groups)]
      (is (= {:key "sub-x" :steps []} (select-keys group [:key :steps])))
      (is (string? (:error group)) "not an empty, complete group")
      (is (true? (get-in run [:tokens :partial])) "the delegate's tokens are missing from the total"))
    (testing "a slow read ends with the sheet's wait, and T3 is told to stop it"
      (swap! state assoc :refuse-reads-of #{})
      (subagent! state "run-x" {:id "sub-y" :origin "app_owned" :childThreadId "child-y" :title "Slow"})
      (is (eventually #(= 2 (:subagents (first (:runs (runs! phone {})))))))
      (swap! state update :hold-reads-of conj "child-y")
      (let [{:keys [groups]} (sheet! phone {:run "run-x"})]
        (is (= [["sub-x" false] ["sub-y" true]] (mapv (juxt :key (comp string? :error)) (rest groups)))
            "the refused read is tried again, and the slow one reported"))
      (is (eventually #(some #{"child-y"} (:interrupted-streams (t3-state))))))
    (close! phone)))

(deftest run-totals-count-every-delegate-without-opening-a-sheet
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-in-t3! state "run-n" "fan out" "Done."
                #(do (usage! state thread-id "run-n" "turn-n" {:inputTokens 100 :outputTokens 1})
                     (doseq [n (range 9)
                             :let [child (str "child-" n)]]
                       (subagent! state "run-n" {:id (str "sub-" n) :origin "app_owned" :childThreadId child
                                                 :title (str "agent " n) :status "completed"})
                       (usage! state child (str "cr-" n) (str "turn-c" n) {:inputTokens 6 :outputTokens 4}))))
    (is (eventually #(= {:subagents 90 :partial false}
                        (select-keys (:tokens (first (:runs (runs! phone {})))) [:subagents :partial]))))
    (close! phone)))

(deftest a-run-is-titled-only-once-its-text-is-in
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-event! state "run.created" "run-t" "msg-t" "starting")
    (run-event! state "run.updated" "run-t" "msg-t" "completed")
    (Thread/sleep 1000)
    (user-types-in-t3! state "deploy dewey" "msg-t" "run-t")
    (agent-says! state "Deployed." "run-t")
    (is (= {:title "deploy dewey" :summary "The agent handled deploy dewey."}
           (select-keys (:run (await-frame phone (titled "run-t"))) [:title :summary])))
    (is (every? #(str/includes? (slurp (str %)) "deploy dewey")
                (fs/glob (fs/path (:dir *env*) "pi-calls") "*.prompt"))
        "pi never titles a run from an empty prompt")
    (close! phone)))

(defn- pi-prompts
  "Return the prompt of each call the bridge made to the fake pi."
  []
  (mapv #(slurp (str %)) (fs/glob (fs/path (:dir *env*) "pi-calls") "*.prompt")))

(deftest a-run-is-titled-from-its-own-message-not-a-later-steer
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-event! state "run.created" "run-s" "msg-s" "starting")
    (run-event! state "run.updated" "run-s" "msg-s" "running")
    (user-types-in-t3! state "Do it tomorrow" "msg-steer" "run-s")
    (agent-says! state "Rescheduled." "run-s")
    (run-event! state "run.updated" "run-s" "msg-s" "completed")
    (Thread/sleep 1000)
    (user-types-in-t3! state "Reschedule the backup" "msg-s" "run-s")
    (is (= "Reschedule the backup" (:title (:run (await-frame phone (titled "run-s"))))))
    (is (not-any? #(str/includes? % "Do it tomorrow") (pi-prompts)) "pi never reads a steer as the run's message")
    (close! phone)))

(deftest a-delegates-partial-tokens-leave-its-runs-total-partial
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-in-t3! state "run-p" "delegate it" "Done."
                #(do (usage! state thread-id "run-p" "turn-p" {:inputTokens 100 :outputTokens 1})
                     (usage! state "child-p" "cr-p" "turn-cp" {:inputTokens 20 :outputTokens 10 :usageStatus "partial"})
                     (subagent! state "run-p" {:id "sub-p" :origin "app_owned" :childThreadId "child-p"
                                               :title "Work" :status "completed"})))
    (is (eventually #(= {:subagents 30 :partial true}
                        (select-keys (:tokens (first (:runs (runs! phone {})))) [:subagents :partial]))))
    (close! phone)))

(deftest a-delegate-read-lost-to-a-t3-outage-is-read-once-t3-is-back
  (with-redefs [t3/request-timeout-ms 1000
                runs/read-retry-ms 60000]
    (let [state (:state *env*)
          phone (connect!)]
      (hello! phone 0)
      (swap! state update :hold-reads-of conj "child-o")
      (run-in-t3! state "run-o" "delegate it" "Done."
                  #(do (usage! state thread-id "run-o" "turn-o" {:inputTokens 100 :outputTokens 1})
                       (usage! state "child-o" "cr-o" "turn-co" {:inputTokens 6 :outputTokens 4})
                       (subagent! state "run-o" {:id "sub-o" :origin "app_owned" :childThreadId "child-o"
                                                 :title "Work" :status "completed"})))
      (is (eventually #(seq (:held-reads (t3-state)))) "T3 has the delegate's read when it goes down")
      (swap! state assoc :down? true :held-reads {})
      (drop-sockets! state)
      (Thread/sleep 2000)
      (swap! state assoc :down? false)
      (is (eventually #(= {:subagents 10 :partial false}
                          (select-keys (:tokens (first (:runs (runs! phone {})))) [:subagents :partial]))))
      (close! phone))))

(deftest a-failed-delegate-read-is-tried-again-later
  (with-redefs [runs/read-retry-ms 200]
    (let [state (:state *env*)
          phone (connect!)]
      (hello! phone 0)
      (swap! state update :refuse-reads-of conj "child-b")
      (run-in-t3! state "run-b" "delegate it" "Done."
                  #(do (usage! state thread-id "run-b" "turn-b" {:inputTokens 100 :outputTokens 1})
                       (usage! state "child-b" "cr-b" "turn-cb" {:inputTokens 6 :outputTokens 4})
                       (subagent! state "run-b" {:id "sub-b" :origin "app_owned" :childThreadId "child-b"
                                                 :title "Work" :status "completed"})))
      (is (eventually #(some (comp #{"child-b"} :threadId) (:subscriptions (t3-state)))) "T3 refused the first read")
      (swap! state assoc :refuse-reads-of #{})
      (is (eventually #(= {:subagents 10 :partial false}
                          (select-keys (:tokens (first (:runs (runs! phone {})))) [:subagents :partial]))))
      (close! phone))))

;; Review round 3: one read schedule per delegate, titles from the run's current message, and
;; snapshot prompts by message.

(defn- reads-of
  "Return how many times the bridge read thread `thread` whole from T3."
  [thread]
  (count (filter #(and (= thread (:threadId %)) (nil? (:afterSequence %))) (:subscriptions (t3-state)))))

(deftest a-reconnect-tries-a-waiting-delegate-read-at-once-instead-of-later
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state update :refuse-reads-of conj "child-b")
    (run-in-t3! state "run-b" "delegate it" "Done."
                #(do (usage! state thread-id "run-b" "turn-b" {:inputTokens 100 :outputTokens 1})
                     (usage! state "child-b" "cr-b" "turn-cb" {:inputTokens 6 :outputTokens 4})
                     (subagent! state "run-b" {:id "sub-b" :origin "app_owned" :childThreadId "child-b"
                                               :title "Work" :status "completed"})))
    (is (eventually #(= 1 (reads-of "child-b"))) "T3 refused the first read")
    (Thread/sleep 300)
    (drop-sockets! state)
    (is (eventually #(= 2 (reads-of "child-b"))) "the reconnect tries the waiting read at once")
    (Thread/sleep 7000)
    (is (= 2 (reads-of "child-b")) "the wait it replaced, of 5 s, tries nothing")
    (swap! state assoc :refuse-reads-of #{})
    (is (eventually #(= {:subagents 10 :partial false}
                        (select-keys (:tokens (first (:runs (runs! phone {})))) [:subagents :partial])))
        "the read is tried again after twice the wait")
    (is (= 3 (reads-of "child-b")))
    (close! phone)))

(deftest a-run-restarted-on-another-message-is-titled-from-that-message
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (user-types-in-t3! state "Old model task" "msg-old" "run-m")
    (run-event! state "run.created" "run-m" "msg-old" "starting")
    (run-event! state "run.updated" "run-m" "msg-old" "running")
    (agent-says! state "Done." "run-m")
    (run-event! state "run.updated" "run-m" "msg-new" "completed")
    (Thread/sleep 1000)
    (user-types-in-t3! state "New model task" "msg-new" "run-m")
    (is (= "New model task" (:title (:run (await-frame phone (titled "run-m"))))))
    (is (not-any? #(str/includes? % "Old model task") (pi-prompts)) "pi never titles from the replaced message")
    (close! phone)))

(deftest a-queued-run-promoted-to-a-steer-keeps-its-message-in-a-snapshot
  (let [state (:state *env*)]
    (restart-bridge! #(do (user-types-in-t3! state "deploy" "msg-live" "run-live")
                          (run-is! state "running")
                          (run-event! state "run.created" "run-q" "msg-q" "queued")
                          (user-types-in-t3! state "check the logs" "msg-q" "run-q")
                          ;; T3 stops the queued run and moves its message to the running turn.
                          (run-event! state "run.updated" "run-q" "msg-q" "cancelled")
                          (user-types-in-t3! state "check the logs" "msg-q" "run-live")
                          (agent-says! state "Deployed." "run-live")
                          (run-is! state "completed")
                          (fs/delete-tree (fs/path (:dir *env*) "state"))))
    (let [phone (connect!)
          title #(some (fn [run] (when (= "run-q" (:id run)) (:title run))) (:runs (runs! phone {})))]
      (is (eventually #(= "check the logs" (title))))
      (close! phone))))

(deftest a-fresh-bridge-keeps-the-newest-recent-runs-of-t3s-snapshot
  (with-redefs [runs/max-history-runs 3]
    (let [state (:state *env*)
          old (str (java.time.Instant/ofEpochMilli (- (System/currentTimeMillis) (* 40 day-ms))))
          run! #(run-in-t3! state (str "run-" %) (str "task " %) "Done." (fn []))]
      (restart-bridge! #(do (run! 1)
                            (run! 2)
                            (user-types-in-t3! state "task old" "msg-old" "run-old")
                            (run-event! state "run.created" "run-old" "msg-old" "completed"
                                        {:requestedAt old :startedAt old :completedAt old})
                            (run! 3)
                            (run! 4)
                            (fs/delete-tree (fs/path (:dir *env*) "state"))
                            (swap! state assoc :subscriptions [])))
      (let [phone (connect!)]
        (is (eventually #(<= 3 (count (pi-calls)))))
        (Thread/sleep 1000)
        (is (= ["run-4" "run-3" "run-2"] (mapv :id (:runs (runs! phone {}))))
            "the newest runs of the last 30 days, at most as many as the history keeps")
        (is (= #{"task 2" "task 3" "task 4"} (set (map #(second (str/split-lines %)) (pi-prompts))))
            "pi titles only the runs the bridge keeps")
        (is (= 1 (count (filter #(and (= thread-id (:threadId %)) (nil? (:afterSequence %)))
                                (:subscriptions (t3-state)))))
            "the bridge reads the whole thread once")
        (close! phone)))))

(deftest the-header-label-is-cut-to-120-characters
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (user-types-in-t3! state "deploy" "msg-live" "run-live")
    (run-is! state "running")
    (emit! state "turn-item.updated" {:id "item-long" :type "command_execution" :runId "run-live" :title nil
                                      :input (apply str (repeat 66000 "a")) :status "running"
                                      :startedAt (clock state) :updatedAt (clock state)})
    (let [{:keys [label]} (await-frame phone #(and (= "activity" (:type %)) (= "working" (:state %))))]
      (is (= 120 (count label))))
    (close! phone)))

(deftest a-sheet-with-hundreds-of-subagents-fits-in-64-kib
  (let [state (:state *env*)]
    ;; The bridge reads them in one snapshot, as it would the history of a long run.
    (restart-bridge! #(do (swap! state assoc :snapshot-on-resume? true)
                          (run-in-t3! state "run-h" "fan out wide" (apply str (repeat 4000 "y"))
                                      (fn [] (dotimes [n 320]
                                               (subagent! state "run-h" {:id (format "sub-%03d" n)
                                                                         :title (apply str (repeat 300 "é"))
                                                                         :status "completed"}))))))
    (let [phone (connect!)]
      (hello! phone 0)
      (is (eventually #(= 320 (:subagents (first (:runs (runs! phone {})))))))
      (let [{:keys [more_groups more_groups_omitted] :as reply} (sheet! phone {:run "run-h"})]
        (is (<= (count (.getBytes ^String (json/generate-string reply) "UTF-8")) (* 64 1024)))
        (is (pos? more_groups_omitted))
        (is (= 312 (+ (count more_groups) more_groups_omitted)) "the headers left out are counted"))
      (close! phone))))

(deftest a-queued-delegate-is-not-shown-done
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (user-types-in-t3! state "queue it" "msg-q" "run-q")
    (run-event! state "run.created" "run-q" "msg-q" "starting")
    (run-event! state "run.updated" "run-q" "msg-q" "running")
    (subagent! state "run-q" {:id "sub-q" :origin "app_owned" :childThreadId "child-q" :title "Follow-up"
                              :status "idle" :completedAt nil})
    (await-frame phone (run-update "run-q" #(= "running" (:status %))))
    (is (eventually #(= "queued" (get-in (vec (:groups (sheet! phone {:run "run-q"}))) [1 :status]))))
    (close! phone)))

(deftest a-one-line-title-keeps-the-answer-as-summary-and-is-asked-again
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (run-in-t3! state "run-o" "one-line sort the list" "Sorted the list.\nMore." #())
    (is (= {:title "one-line sort the list" :summary "Sorted the list."}
           (select-keys (:run (await-frame phone (titled "run-o"))) [:title :summary])))
    (is (= 1 (count (pi-calls))))
    (close! phone)
    (restart-bridge!)
    (is (eventually #(= 2 (count (pi-calls)))) "the model is asked for the summary again")))

(deftest expired-t3-token-is-replaced
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "one"})
    (await-frame phone (message-with "echo: one"))
    (swap! (:state *env*) update :rejected into (:tokens-seen (t3-state)))
    (drop-sockets! (:state *env*))
    (send-frame! phone {:type "message" :client_id "c2" :text "two"})
    (is (some? (await-frame phone (message-with "echo: two"))))
    (close! phone)))

(deftest resumes-after-a-dropped-t3-socket
  (let [phone (connect!)
        state (:state *env*)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "before the drop"})
    (await-frame phone (message-with "echo: before the drop"))
    (swap! state assoc :down? true)
    (drop-sockets! state)
    (agent-says! state "while the socket was down")
    (Thread/sleep 300)
    (swap! state assoc :down? false)
    (let [frames (drain phone 2500)]
      (is (= 1 (count (filter (message-with "while the socket was down") frames))))
      (is (not-any? (message-with "echo: before the drop") frames)))
    (is (some? (:afterSequence (last (:subscriptions (t3-state))))) "the bridge resumes, not restarts, the subscription")
    (send-frame! phone {:type "message" :client_id "c2" :text "after the drop"})
    (is (some? (await-frame phone (message-with "echo: after the drop"))))
    (is (= ["before the drop" "after the drop"] (:sends (t3-state))))
    (close! phone)))

(deftest acknowledged-messages-reach-t3-after-a-restart-during-an-outage
  (let [state (:state *env*)
        phone (connect!)
        notes (.getBytes "buy milk" "UTF-8")]
    (hello! phone 0)
    (swap! state assoc :down? true)
    (drop-sockets! state)
    (send-frame! phone {:type "message" :client_id "c1" :text "sent during the outage"})
    (put-upload! "f1" notes)
    (send-frame! phone {:type "file" :client_id "f1" :upload_id "f1" :name "notes.txt" :mime "text/plain"})
    (is (= #{"c1" "f1"} (set (map :client_id [(await-frame phone (typed "ack")) (await-frame phone (typed "ack"))]))))
    (close! phone)
    (restart-bridge!)
    (swap! state assoc :down? false)
    (is (eventually #(= 2 (count (message-dispatches)))))
    (Thread/sleep 500)
    (is (= 2 (count (message-dispatches))) "T3 gets each message once")
    (is (= ["sent during the outage"] (:sends (t3-state))))
    (is (= [["notes.txt" (seq notes)]]
           (map (juxt :name (comp seq :bytes)) (mapcat :files (:attachment-sends (t3-state))))))))

(deftest an-answer-t3-does-not-take-leaves-the-question-open
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state assoc :failing-answers 1)
    (ask! state "req-1" [{:id "color" :header "" :question "Which color?"
                          :options [{:label "Red" :description ""} {:label "Blue" :description ""}]}])
    (let [card (await-frame phone (typed "clarify"))]
      (send-frame! phone {:type "clarify" :client_id "tap-9" :clarify_id (:clarify_id card) :response "Red"})
      (is (some? (await-frame phone (open-card card))) "the card comes back unanswered")
      (is (some? (await-frame phone #(str/includes? (str (:text %)) "answer again"))))
      (send-frame! phone {:type "clarify" :client_id "tap-10" :clarify_id (:clarify_id card) :response "Blue"})
      (is (eventually #(= [{:color "Blue"}] (:answers (t3-state))))))
    (close! phone)))

(deftest a-connecting-phone-gets-its-welcome-before-live-events
  (let [state (:state *env*)
        phone (connect!)]
    (agent-says! state "before hello")
    (Thread/sleep 300)
    (let [talker (future (dotimes [i 20] (agent-says! state (str "live " i))))]
      (send-frame! phone {:type "hello" :last_seq 0 :foreground true})
      @talker)
    (is (eventually #(some (message-with "live 19") (seq (:frames phone)))))
    (let [[welcome & later] (drain phone 100)
          live (filter (typed "message") later)]
      (is (= "welcome" (:type welcome)))
      (is (every? #(> (:seq %) (:seq welcome)) live))
      (is (= (cons "before hello" (map #(str "live " %) (range 20)))
             (map :text (concat (:history welcome) live)))))
    (close! phone)))

(deftest a-crash-while-importing-a-reply-does-not-duplicate-it
  (let [state (:state *env*)
        db (str (fs/path (:dir *env*) "state" "bridge.sqlite"))]
    ;; The disk refuses the write that records which T3 message a phone event came from.
    (sqlite/execute! db "CREATE TRIGGER crash BEFORE INSERT ON kv WHEN NEW.k LIKE 'msg:%' BEGIN SELECT RAISE(ABORT, 'disk gone'); END")
    (agent-says! state "only once")
    (Thread/sleep 500)
    (restart-bridge! #(sqlite/execute! db "DROP TRIGGER crash"))
    (Thread/sleep 500)
    (let [phone (connect!)]
      (is (= ["only once"] (filter #{"only once"} (map :text (:history (hello! phone 0))))))
      (close! phone))))

(deftest a-question-closed-in-t3-closes-its-card
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))]
      (answer-in-t3! state "req-1")
      (is (= (:seq card) (:seq (await-frame phone (closed-card card)))) "the phone sees the card closed in its place"))
    (testing "a question closed while the bridge was down"
      (ask! state "req-2" (take 1 color-and-size))
      (let [card (await-frame phone (typed "clarify"))]
        (close! phone)
        (restart-bridge! #(answer-in-t3! state "req-2"))
        (let [phone (connect!)
              welcome (hello! phone 0)]
          (is (or (some (closed-card card) (:history welcome)) (await-frame phone (closed-card card))))
          (close! phone))))
    (is (empty? (answer-commands)) "T3 gets no answer")))

(deftest a-reconnecting-phone-sees-a-card-change-it-missed
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (swap! state assoc :failing-answers 1)
    (ask! state "req-1" [{:id "color" :header "" :question "Which color?"
                          :options [{:label "Red" :description ""} {:label "Blue" :description ""}]}])
    (let [card (await-frame phone (typed "clarify"))]
      ;; The app disables the card on the tap, then loses its connection.
      (send-frame! phone {:type "clarify" :client_id "tap-11" :clarify_id (:clarify_id card) :response "Red"})
      (close! phone)
      (is (eventually #(= 1 (count (answer-commands)))))
      (Thread/sleep 300)
      (let [phone (connect!)
            welcome (hello! phone (:seq card))]
        (is (= [["clarify" nil]] (map (juxt :type :answer) (filter #(= (:id card) (:id %)) (:history welcome))))
            "the card comes back open")
        (close! phone)
        (answer-in-t3! state "req-1")
        (Thread/sleep 500)
        (let [phone (connect!)]
          (is (some (closed-card card) (:history (hello! phone (:seq welcome)))) "the card comes back closed")
          (close! phone))))))

(deftest a-card-closed-while-the-phone-was-away-keeps-its-place
  (let [state (:state *env*)
        phone (connect!)
        neighbour (fn [text] (agent-says! state text) (await-frame phone (message-with text)))]
    (hello! phone 0)
    (neighbour "before")
    (ask! state "req-1" (take 1 color-and-size))
    (let [card (await-frame phone (typed "clarify"))
          after (neighbour "after")]
      (close! phone)
      (Thread/sleep 50)
      (answer-in-t3! state "req-1")
      (Thread/sleep 500)
      (let [phone (connect!)
            welcome (hello! phone (:seq after))]
        (is (= [[(:id card) (:seq card) (:ts card)]] (map (juxt :id :seq :ts) (:history welcome)))
            "the reconnecting phone gets the change, with the card's own seq and time")
        (is ((closed-card card) (first (:history welcome))))
        (is (< (:seq after) (:seq welcome)) "the welcome's seq covers the change")
        (is (empty? (:history (hello! phone (:seq welcome)))) "a phone that has the change gets nothing more")
        (let [history (:history (hello! phone 0))]
          (is (= ["before" (:id card) "after"]
                 (keep #(if (= (:id card) (:id %)) (:id card) (#{"before" "after"} (:text %))) history)))
          (is (= [(:seq card) (:ts card)] ((juxt :seq :ts) (first (filter (closed-card card) history)))))
          (is (apply < (map :seq history))))
        (close! phone)))))

(deftest agent-sends-a-file-without-an-extension
  (let [phone (connect!)
        makefile (str (fs/path (:dir *env*) "Makefile"))]
    (hello! phone 0)
    (spit makefile "all:\n\ttrue\n")
    (is (not (:isError (agent-mcp-call "send_file" {:path makefile}))))
    (is (= ["Makefile" "application/octet-stream"]
           ((juxt :name :mime) (await-frame phone #(= "file" (:kind %))))))
    (close! phone)))

(def ^:private other-thread "Another T3 thread on the same account, such as a delegated subagent's."
  "mcp:other-thread")

(deftest only-the-main-threads-agent-reaches-the-phone
  (let [phone (connect!)
        file (str (fs/path (:dir *env*) "notes.txt"))
        send-as #(agent-mcp-as % "tools/call" {:name "send_file" :arguments {:path file :caption %2}})]
    (hello! phone 0)
    (spit file "notes")
    (let [result (send-as other-thread "from another thread")]
      (is (:isError result))
      (is (= "These phone tools belong to the main conversation; this thread cannot use them."
             (result-text result))))
    (let [result (send-as nil "from no thread")]
      (is (:isError result))
      (is (str/includes? (result-text result) "did not say which T3 thread it is")))
    (is (seq (:tools (agent-mcp-as other-thread "tools/list" {})))
        "another thread still lists the tools, so it learns why a call fails")
    (is (not (:isError (send-as thread-id "from the main thread"))))
    (is (= "from the main thread" (:text (await-frame phone #(= "file" (:kind %)))))
        "the refused calls sent the phone nothing")
    (close! phone)))

(defn- stdio-session
  "Run `t3-dots-bridge mcp` for the agent MCP server with `T3CODE_THREAD_ID` set
  to `caller`, or unset when nil, send it `messages`, close its stdin, and
  return the replies it wrote."
  [caller messages]
  (let [proc (process/process [(System/getenv "T3_DOTS_BRIDGE_BIN") "mcp" "--port" (str (agent-port))]
                              {:env (cond-> {"PATH" (System/getenv "PATH")
                                             "LD_LIBRARY_PATH" (str (System/getenv "LD_LIBRARY_PATH"))
                                             "HOME" (str (fs/path (:dir *env*) "home"))}
                                      caller (assoc "T3CODE_THREAD_ID" caller))
                               :in (str/join (map #(str (json/generate-string %) "\n") messages))
                               :out :string :err :inherit})]
    (mapv #(json/parse-string % true) (str/split-lines (:out @proc)))))

(def ^:private stdio-handshake
  [{:jsonrpc "2.0" :id 1 :method "initialize"
    :params {:protocolVersion "2025-06-18" :capabilities {} :clientInfo {:name "test" :version "1"}}}
   {:jsonrpc "2.0" :method "notifications/initialized"}])

(deftest the-stdio-server-names-the-agents-thread
  (let [phone (connect!)
        file (str (fs/path (:dir *env*) "notes.txt"))
        call (fn [caller caption]
               (let [replies (stdio-session caller (conj stdio-handshake
                                                         {:jsonrpc "2.0" :id 2 :method "tools/call"
                                                          :params {:name "send_file"
                                                                   :arguments {:path file :caption caption}}}))]
                 (is (= [1 2] (map :id replies)) "one reply to each request, none to the notification")
                 (is (= "t3-dots-bridge" (get-in (first replies) [:result :serverInfo :name])))
                 (:result (second replies))))]
    (hello! phone 0)
    (spit file "notes")
    (is (= "These phone tools belong to the main conversation; this thread cannot use them."
           (result-text (call other-thread "from another thread"))))
    (is (str/includes? (result-text (call nil "from no thread")) "did not say which T3 thread it is"))
    (is (not (:isError (call thread-id "from the main thread"))))
    (is (= "from the main thread" (:text (await-frame phone #(= "file" (:kind %))))))
    (close! phone)))

(deftest the-server-tells-agents-to-delegate-through-t3
  (let [[init] (stdio-session thread-id stdio-handshake)]
    (is (str/includes? (get-in init [:result :instructions])
                       "Never start native subagents (the Agent or Task tool, Codex workers); when you need a subagent, use T3's delegate_task so the user can see it on their phone."))))

(deftest the-stdio-server-answers-a-request-the-bridge-cannot-take
  (with-open [down (reserve-port)]
    (let [proc (process/process [(System/getenv "T3_DOTS_BRIDGE_BIN") "mcp" "--port" (str (.getLocalPort down))]
                                {:env {"PATH" (System/getenv "PATH")
                                       "LD_LIBRARY_PATH" (str (System/getenv "LD_LIBRARY_PATH"))
                                       "HOME" (str (fs/path (:dir *env*) "home"))
                                       "T3CODE_THREAD_ID" thread-id}
                                 :in (str (json/generate-string (first stdio-handshake)) "\nnot json\n")
                                 :out :string :err :inherit})
          [unreachable unparsed] (mapv #(json/parse-string % true) (str/split-lines (:out @proc)))]
      (is (= 1 (:id unreachable)))
      (is (str/includes? (get-in unreachable [:error :message]) "not reachable"))
      (is (= -32700 (get-in unparsed [:error :code]))))))

(deftest the-stdio-server-gives-up-on-a-bridge-that-stalls
  (doseq [[stall respond] {"accepts the connection and never answers" (fn [_])
                           "starts its event stream and never finishes it"
                           (fn [^java.net.Socket socket]
                             (doto (.getOutputStream socket)
                               (.write (.getBytes "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"))
                               (.flush)))}]
    (testing stall
      (with-open [listener (ServerSocket. 0)]
        (let [accepted (future (let [socket (.accept listener)] (respond socket) socket))
              proc (process/process [(System/getenv "T3_DOTS_BRIDGE_BIN") "mcp" "--port" (str (.getLocalPort listener))
                                     "--timeout" "1"]
                                    {:env {"PATH" (System/getenv "PATH")
                                           "LD_LIBRARY_PATH" (str (System/getenv "LD_LIBRARY_PATH"))
                                           "HOME" (str (fs/path (:dir *env*) "home"))
                                           "T3CODE_THREAD_ID" thread-id}
                                     :in (str (json/generate-string (first stdio-handshake)) "\n")
                                     :out :string :err :inherit})
              done (deref proc 20000 ::running)]
          (some-> ^java.net.Socket (deref accepted 0 nil) .close)
          (.setSoTimeout listener 500)
          (is (thrown? java.net.SocketTimeoutException (.close (.accept listener)))
              "the proxy never sends the request again")
          (if (= ::running done)
            (do (process/destroy-tree proc)
                (is false "the proxy kept running after its stdin closed"))
            (let [[reply & more] (map #(json/parse-string % true) (str/split-lines (:out done)))]
              (is (= 0 (:exit done)))
              (is (= 1 (:id reply)))
              (is (str/includes? (get-in reply [:error :message]) "did not answer within 1 s"))
              (is (nil? more)))))))))

(deftest agent-reacts-to-the-phone-not-to-the-desk
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "from the phone"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (await-frame phone (message-with "echo: from the phone"))
      (user-types-in-t3! (:state *env*) "typed at the desk")
      (await-frame phone (message-with "typed at the desk"))
      (agent-mcp-call "react" {:emoji "👍"})
      (is (= id (:message_id (await-frame phone (typed "reaction"))))))
    (close! phone)))

;; Rendered HTML: the agent's page as a message of kind html, fetched with file_get.

(defn- rendered-html? [message] (= "html" (:kind message)))

(defn- shown? [result]
  (str/starts-with? (result-text result) "Shown on the phone"))

(defn- fetch-html
  "Return `[mime page]` of rendered HTML message `id`, fetched as the app does."
  [phone id]
  (send-frame! phone {:type "file_get" :id id})
  (let [{:keys [mime data]} (await-frame phone #(and (= "file_data" (:type %)) (= id (:id %))))]
    [mime (String. (unb64 data) "UTF-8")]))

(defn- render-tool []
  (some #(when (= "render_html" (:name %)) %) (:tools (agent-mcp "tools/list" {}))))

(deftest an-agent-renders-html-and-the-phone-gets-it
  (let [phone (connect!)
        page "<div class=\"mc-card\">Backups: 6 of 7</div>"]
    (hello! phone 0)
    (let [result (agent-mcp-call "render_html" {:html page :title "Backups this week"})
          message (await-frame phone rendered-html?)
          [mime stored] (fetch-html phone (:id message))]
      (is (shown? result))
      (is (str/includes? (result-text result) (:id message)) "the result names the id that replaces it")
      (is (= ["agent" "Backups this week" 1] ((juxt :role :title :rev) message)))
      (is (= "text/html" mime))
      (is (str/includes? stored page))
      (is (str/includes? stored "--mc-accent:") "the kit comes with the page"))
    (testing "from a file, the kit goes into the page's head before its own styles"
      (let [file (str (fs/path (:dir *env*) "report.html"))]
        (spit file "<!doctype html><html><head><style>p{color:red}</style></head><body><p>From disk</p></body></html>")
        (is (shown? (agent-mcp-call "render_html" {:path file :title "Report"})))
        (let [[_ stored] (fetch-html phone (:id (await-frame phone rendered-html?)))]
          (is (str/starts-with? stored "<!doctype html><html><head>"))
          (is (< (str/index-of stored "--mc-accent:") (str/index-of stored "p{color:red}")))
          (is (str/includes? stored "<p>From disk</p>")))))
    (testing "a call that names no page, two pages, no title or an unknown render is refused"
      (doseq [args [{:title "Nothing"}
                    {:html page :path "/tmp/x.html" :title "Both"}
                    {:html page :title " "}
                    {:html page :title "Unknown" :replace "no-such-id"}]]
        (is (:isError (agent-mcp-call "render_html" args)) (pr-str args)))
      (is (not-any? rendered-html? (drain phone 300))))
    (close! phone)))

(deftest a-replaced-render-updates-in-place
  (let [phone (connect!)]
    (hello! phone 0)
    (agent-mcp-call "render_html" {:html "<p>Run 1 of 3</p>" :title "Progress"})
    (let [{:keys [id seq]} (await-frame phone rendered-html?)]
      (is (shown? (agent-mcp-call "render_html" {:html "<p>Run 3 of 3</p>" :title "Done" :replace id})))
      (is (= [seq "Done" 2] ((juxt :seq :title :rev) (await-frame phone #(= id (:id %))))) "it keeps its place")
      (is (str/includes? (second (fetch-html phone id)) "Run 3 of 3"))
      (close! phone)
      (testing "a reconnecting phone sees the latest, by replay and by a full reload"
        (let [phone (connect!)
              latest (fn [welcome] (map (juxt :id :rev :title) (filter rendered-html? (:history welcome))))]
          (is (= [[id 2 "Done"]] (latest (hello! phone seq))))
          (is (= [[id 2 "Done"]] (latest (hello! phone 0))))
          (is (str/includes? (second (fetch-html phone id)) "Run 3 of 3"))
          (close! phone))))))

(deftest a-fetch-that-crosses-a-replace-names-the-revision-it-holds
  (let [phone (connect!)
        read-blob store/read-blob
        paused? (atom false)
        reading (promise)
        resume (promise)
        file-data (fn [] (let [{:keys [rev data]} (await-frame phone (typed "file_data"))]
                           [rev (re-find #"Run \d of 3" (String. (unb64 data) "UTF-8"))]))]
    (hello! phone 0)
    (agent-mcp-call "render_html" {:html "<p>Run 1 of 3</p>" :title "Progress"})
    (let [{:keys [id]} (await-frame phone rendered-html?)]
      (with-redefs [store/read-blob (fn [store blob-name]
                                      (when (compare-and-set! paused? false true)
                                        (deliver reading true)
                                        (deref resume 5000 nil))
                                      (read-blob store blob-name))]
        (send-frame! phone {:type "file_get" :id id})
        (is (deref reading 5000 false) "the first fetch is reading revision 1")
        (agent-mcp-call "render_html" {:html "<p>Run 2 of 3</p>" :title "Progress" :replace id})
        (is (= 2 (:rev (await-frame phone #(and (rendered-html? %) (= id (:id %)))))))
        (deliver resume true)
        (is (= [1 "Run 1 of 3"] (file-data)) "the late reply says it holds revision 1, so the app can drop it")
        (send-frame! phone {:type "file_get" :id id})
        (is (= [2 "Run 2 of 3"] (file-data))))
      (close! phone))))

(deftest the-kit-goes-into-the-real-head
  (testing "a head tag in a script's string is text: the kit goes before the script, which is unchanged"
    (let [script "<script>const sample = \"<head>\";</script>"
          out (html/page (str script "<p>hi</p>"))]
      (is (str/starts-with? out "<!doctype html><meta charset=\"utf-8\">"))
      (is (str/ends-with? out (str "</style>" script "<p>hi</p>")))))
  (testing "a comment that mentions a head tag stays a comment, and the kit opens the real head"
    (let [comment "<!-- the <head> goes here -->"
          out (html/page (str comment "<html lang=\"en\"><head><title>T</title></head><body>x</body></html>"))]
      (is (str/starts-with? out (str "<!doctype html>" comment "<html lang=\"en\"><head><meta charset=")))
      (is (str/ends-with? out "</style><title>T</title></head><body>x</body></html>"))))
  (testing "a leading byte order mark is dropped, and the page keeps its one doctype"
    (let [out (html/page "\uFEFF<!DOCTYPE html><html><head></head><body>x</body></html>")]
      (is (str/starts-with? out "<!DOCTYPE html><html><head><meta charset="))
      (is (= [1 false] [(count (re-seq #"(?i)<!doctype" out)) (str/includes? out "\uFEFF")])))))

(def ^:private dark-phone {:width 383 :height 780 :density 2.75 :appearance "dark"})

(deftest the-phones-viewport-reaches-the-agent
  (testing "before a phone reports one, the agent is told to assume a width"
    (is (str/includes? (:description (render-tool)) "has not reported its viewport")))
  (let [phone (connect!)
        said "383 x 780 CSS px, density 2.75, dark"]
    (send-frame! phone {:type "hello" :last_seq 0 :foreground true :viewport dark-phone})
    (await-frame phone (typed "welcome"))
    (is (str/includes? (:description (render-tool)) said))
    (is (str/includes? (result-text (agent-mcp-call "render_html" {:html "<p>hi</p>" :title "Hi"})) said))
    (testing "a refused render repeats it too"
      (let [result (agent-mcp-call "render_html" {:path (str (fs/path (:dir *env*) "missing.html")) :title "Hi"})]
        (is (:isError result))
        (is (str/includes? (result-text result) said))))
    (testing "a hello with a broken viewport keeps the last one"
      (send-frame! phone {:type "hello" :last_seq 0 :foreground true :viewport {:width "wide"}})
      (await-frame phone (typed "welcome"))
      (is (str/includes? (:description (render-tool)) said)))
    (testing "the latest hello wins and outlives a restart"
      (send-frame! phone {:type "hello" :last_seq 0 :foreground true :viewport (assoc dark-phone :width 411 :appearance "light")})
      (await-frame phone (typed "welcome"))
      (close! phone)
      (restart-bridge!)
      (is (str/includes? (:description (render-tool)) "411 x 780 CSS px, density 2.75, light")))))

(deftest a-page-of-html-fits-and-an-oversized-one-is-refused
  (let [phone (connect!)
        ;; Quotes grow in JSON: a page of 250,000 bytes is a request of 290,000.
        page (fn [n] (apply str (repeat n "<b class=\"mc-num\">\"x\"</b>")))]
    (hello! phone 0)
    (is (shown? (agent-mcp-call "render_html" {:html (page 10000) :title "Big"})))
    (is (= "Big" (:title (await-frame phone rendered-html?))))
    (let [result (agent-mcp-call "render_html" {:html (page 11000) :title "Too big"})]
      (is (:isError result))
      (is (str/includes? (result-text result) "275000 bytes")))
    (testing "a file has the same limit, and the refusal gives its exact size"
      (let [file (str (fs/path (:dir *env*) "big.html"))]
        (spit file (apply str (repeat (inc html/max-bytes) "x")))
        (let [result (agent-mcp-call "render_html" {:path file :title "Too big"})]
          (is (:isError result))
          (is (str/includes? (result-text result) "262145 bytes")))))
    (is (not-any? rendered-html? (drain phone 300)))
    (close! phone)))

(deftest refuses-to-start-against-another-t3-protocol
  (swap! (:state *env*) assoc :refuse-protocol? true)
  (let [config (assoc (bridge-config *env*) :state-dir (str (fs/path (:dir *env*) "other-state"))
                      :listen {:ip "127.0.0.1" :port 0} :agent-mcp {:port 0})
        error (try (bridge/start! config) nil (catch clojure.lang.ExceptionInfo e e))]
    (is (re-find #"HTTP 426.*version" (str (ex-message error))))))

;; Web Push: a fake push server, a phone's UnifiedPush keys, and a clock the test moves.

(def ^:private push-subject "mailto:test@example.invalid")
(def ^:private clock-start 1765584000000)

(defn- b64url ^String [^bytes bs] (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) bs))
(defn- unb64url ^bytes [s] (.decode (Base64/getUrlDecoder) (str s)))
(defn- cat-bytes ^bytes [& arrays] (byte-array (mapcat seq arrays)))
(defn- hex-bytes ^bytes [s] (byte-array (map #(unchecked-byte (Integer/parseInt (apply str %) 16)) (partition 2 s))))

(defn- ec-public [^bytes raw]
  (.generatePublic (KeyFactory/getInstance "EC")
                   (X509EncodedKeySpec. (cat-bytes (hex-bytes "3059301306072a8648ce3d020106082a8648ce3d030107034200") raw))))

(defn- ec-private [^bytes d]
  (.generatePrivate (KeyFactory/getInstance "EC")
                    (PKCS8EncodedKeySpec. (cat-bytes (hex-bytes "3041020100301306072a8648ce3d020106082a8648ce3d030107042730250201010420") d))))

(defn- phone-keys
  "A phone's UnifiedPush keys: its P-256 pair and auth secret."
  []
  (let [pair (.generateKeyPair (doto (KeyPairGenerator/getInstance "EC") (.initialize (ECGenParameterSpec. "secp256r1"))))
        der (.getEncoded (.getPublic pair))
        auth (byte-array 16)]
    (.nextBytes (java.security.SecureRandom.) auth)
    {:private (.getPrivate pair) :public (Arrays/copyOfRange der (- (alength der) 65) (alength der)) :auth auth}))

(defn- hkdf ^bytes [salt ikm ^bytes info n]
  (let [mac #(.doFinal (doto (Mac/getInstance "HmacSHA256") (.init (SecretKeySpec. %1 "HmacSHA256"))) ^bytes %2)]
    (Arrays/copyOf ^bytes (mac (mac salt ikm) (cat-bytes info [1])) (int n))))

(defn- decrypt
  "The plaintext of the aes128gcm push `body`, decrypted with the phone's own `keys`."
  [{:keys [private public auth]} ^bytes body]
  (let [salt (Arrays/copyOfRange body 0 16)
        id-length (aget body 20)
        sender (Arrays/copyOfRange body 21 (+ 21 id-length))
        ecdh (.generateSecret (doto (KeyAgreement/getInstance "ECDH") (.init private) (.doPhase (ec-public sender) true)))
        ikm (hkdf auth ecdh (cat-bytes (.getBytes "WebPush: info\u0000") public sender) 32)
        cek (hkdf salt ikm (.getBytes "Content-Encoding: aes128gcm\u0000") 16)
        nonce (hkdf salt ikm (.getBytes "Content-Encoding: nonce\u0000") 12)
        padded (.doFinal (doto (Cipher/getInstance "AES/GCM/NoPadding")
                           (.init Cipher/DECRYPT_MODE (SecretKeySpec. cek "AES") (GCMParameterSpec. 128 nonce)))
                         (Arrays/copyOfRange body (+ 21 id-length) (alength body)))]
    (is (= 2 (aget padded (dec (alength padded)))) "one record, the last")
    (String. (Arrays/copyOf padded (dec (alength padded))) "UTF-8")))

(defn- vapid-claims
  "The claims of the VAPID `authorization` header and its key, `[claims k]`, or nil when its ES256 signature does not verify."
  [authorization]
  (let [[_ token k] (re-matches #"vapid t=([^,]+), k=(\S+)" (str authorization))
        [head claims signature] (str/split (str token) #"\.")
        verifier (doto (Signature/getInstance "SHA256withECDSAinP1363Format")
                   (.initVerify (ec-public (unb64url k)))
                   (.update (.getBytes (str head "." claims) "UTF-8")))]
    (when (and (= {:typ "JWT" :alg "ES256"} (json/parse-string (String. (unb64url head) "UTF-8") true))
               (.verify verifier (unb64url signature)))
      [(json/parse-string (String. (unb64url claims) "UTF-8") true) k])))

(defn- push-server!
  "Start a fake push server on `port`, or a free port. It answers each push with the next of `replies`,
  then 201. Return `{:url :pushes :stop}`; `pushes` holds each request's path, headers and body bytes."
  ([] (push-server! []))
  ([replies] (push-server! replies 0))
  ([replies port]
   (let [pushes (atom [])
         replies (atom replies)
         stop (http/run-server (fn [{:keys [uri headers body]}]
                                 (swap! pushes conj {:path uri :headers headers
                                                     :body (some-> ^java.io.InputStream body .readAllBytes)})
                                 (let [[reply] (swap-vals! replies #(vec (rest %)))]
                                   (or (first reply) {:status 201})))
                               {:ip "127.0.0.1" :port port})]
     {:url (str "http://127.0.0.1:" (:local-port (meta stop))) :pushes pushes :stop stop})))

(defn- push-config [] (assoc (bridge-config *env*) :push {:subject push-subject} :agent-id "agent-1"))

(defn- restart-pushing!
  "Stop the bridge, call `while-stopped`, and start it again on the same state with Web Push on and the test's clock."
  ([] (restart-pushing! (fn [])))
  ([while-stopped]
   (let [running (:bridge *env*)
         clock (:clock *env*)]
     (bridge/stop! @running)
     (while-stopped)
     (reset! running (bridge/start! (push-config) {:now #(deref clock)})))))

(defn- with-push-server
  "Call `(f server)` with a push server replying `replies` and a bridge with Web Push on."
  [replies f]
  (let [server (push-server! replies)]
    (try
      (binding [*env* (assoc *env* :clock (atom clock-start))]
        (restart-pushing!)
        (f server))
      (finally ((:stop server))))))

(defn- advance! [ms] (swap! (:clock *env*) + ms))

(defn- subscribe!
  "Register a phone with `keys` at `path` on `server` over a connection that says it is in the
  background, then close it. Return the endpoint."
  [server keys path]
  (let [phone (connect!)
        endpoint (str (:url server) path)]
    (hello! phone 0)
    (send-frame! phone {:type "push_register" :endpoint endpoint
                        :p256dh (b64url (:public keys)) :auth (b64url (:auth keys))})
    (send-frame! phone {:type "presence" :foreground false})
    (Thread/sleep 200)
    (close! phone)
    endpoint))

(defn- pushes-after
  "The pushes `server` has once `ms` of real time pass, for the push thread to run."
  [server ms]
  (Thread/sleep ms)
  @(:pushes server))

(defn- await-pushes
  "The pushes `server` has once it has `n`, or after 15 s."
  [server n]
  (eventually #(>= (count @(:pushes server)) n))
  @(:pushes server))

(deftest push-encryption-matches-the-rfc-8291-vector
  (let [salt (unb64url "DGv6ra1nlYgDCS1FRnbzlw")
        sender (unb64url "BP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A8")
        body (push/encrypt (unb64url "V2hlbiBJIGdyb3cgdXAsIEkgd2FudCB0byBiZSBhIHdhdGVybWVsb24")
                           (unb64url "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4")
                           (unb64url "BTBZMqHH6r4Tts7J_aSIgg")
                           {:salt salt
                            :key-pair {:private (ec-private (unb64url "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw"))
                                       :public sender}})]
    (is (= (b64url (cat-bytes salt (hex-bytes "0000100041") sender
                              (unb64url "8pfeW0KbunFT06SuDKoJH9Ql87S1QUrdirN6GcG7sFz1y1sqLgVi1VhjVkHsUoEsbI_0LpXMuGvnzQ")))
           (b64url body))
        "RFC 8291 Appendix A: header, then the ciphertext")))

(deftest a-rendered-page-is-pushed-by-its-title
  (is (= "Backups this week"
         (:body (dots/push-summary (dots/html-message {:id "h1" :chat "owner" :title "Backups this week"
                                                       :blob-name "b1" :size 10 :rev 1}))))))

(deftest a-push-payload-is-cut-to-its-budget
  (let [config {:agent-id "t3" :agent-name "T3"}
        pending (fn [body] {:count 1 :latest {:kind "message" :id "e1" :seq 7 :body body}})
        short (json/parse-string (dots/push-payload config "owner" (pending "hi")) true)
        long (json/parse-string (dots/push-payload config "owner" (pending (apply str (repeat 300 "x")))) true)
        wide (dots/push-payload config "owner" (pending (apply str (repeat 240 "中文é"))))]
    (is (= {:v 1 :agent "t3" :kind "message" :id "e1" :chat "owner" :title "" :name "T3" :seq 7 :count 1 :body "hi"} short))
    (is (= (str (apply str (repeat 240 "x")) "…") (:body long)) "240 code points and an ellipsis")
    (is (<= (alength (.getBytes ^String wide "UTF-8")) dots/max-push-bytes))
    (is (str/ends-with? (:body (json/parse-string wide true)) "…"))))

(deftest a-push-registration-survives-a-restart
  (testing "without a subject the bridge offers no push"
    (let [phone (connect!)]
      (is (not (contains? (hello! phone 0) :push)))
      (send-frame! phone {:type "push_register" :endpoint "https://push.example.invalid/x" :p256dh "x" :auth "x"})
      (is (= "push_disabled" (:code (await-frame phone (typed "error")))))
      (send-frame! phone {:type "push_unregister" :endpoint "https://push.example.invalid/x"})
      (is (= "push_disabled" (:code (await-frame phone (typed "error")))) "push_unregister is refused too")
      (close! phone)))
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            phone (connect!)
            vapid (get-in (hello! phone 0) [:push :vapid])]
        (is (= 87 (count vapid)))
        (testing "a subscription that is not https, nor http on loopback, is refused"
          (send-frame! phone {:type "push_register" :endpoint "http://push.example.invalid/x"
                              :p256dh (b64url (:public keys)) :auth (b64url (:auth keys))})
          (is (= "invalid_push" (:code (await-frame phone (typed "error"))))))
        (close! phone)
        (subscribe! server keys "/sub/1")
        (restart-pushing!)
        (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions (fs/path (:dir *env*) "state" "vapid.json")))) "the private key is the bridge's alone")
        (let [phone (connect!)]
          (is (= vapid (get-in (hello! phone 0) [:push :vapid])) "the key pair is kept")
          (send-frame! phone {:type "presence" :foreground false})
          (Thread/sleep 200)
          (agent-says! (:state *env*) "after the restart")
          (Thread/sleep 300)
          (advance! push/debounce-ms)
          (let [[push] (await-pushes server 1)]
            (is (= "/sub/1" (:path push)))
            (is (= "after the restart" (:body (json/parse-string (decrypt keys (:body push)) true)))))
          (close! phone))))))

(deftest an-empty-push-config-turns-push-off
  (let [path (str (fs/path (:dir *env*) "config.edn"))
        running (:bridge *env*)]
    (spit path (pr-str (assoc (bridge-config *env*) :push {})))
    (bridge/stop! @running)
    (reset! running (bridge/start! (bridge/read-config path)))
    (let [phone (connect!)]
      (is (not (contains? (hello! phone 0) :push)))
      (send-frame! phone {:type "push_register" :endpoint "https://push.example.invalid/x" :p256dh "x" :auth "x"})
      (is (= "push_disabled" (:code (await-frame phone (typed "error")))))
      (close! phone))))

(deftest a-refused-push-frame-names-its-endpoint
  (let [endpoint "https://push.example.invalid/x"]
    (testing "without push"
      (let [phone (connect!)]
        (send-frame! phone {:type "push_register" :client_id "p9" :endpoint endpoint :p256dh "x" :auth "x"})
        (is (= {:type "error" :code "push_disabled" :client_id "p9" :endpoint endpoint} (await-frame phone (typed "error"))))
        (send-frame! phone {:type "push_unregister" :endpoint endpoint})
        (is (= {:type "error" :code "push_disabled" :endpoint endpoint} (await-frame phone (typed "error"))))
        (send-frame! phone {:type "push_register" :endpoint "http://push.example.invalid/x" :p256dh "x" :auth "x"})
        (is (= {:type "error" :code "invalid_push" :endpoint "http://push.example.invalid/x"} (await-frame phone (typed "error"))))
        (close! phone)))
    (with-push-server []
      (fn [_]
        (testing "with push, broken keys"
          (let [phone (connect!)]
            (hello! phone 0)
            (send-frame! phone {:type "push_register" :client_id "p9" :endpoint endpoint :p256dh "x" :auth "x"})
            (is (= {:type "error" :code "invalid_push" :client_id "p9" :endpoint endpoint} (await-frame phone (typed "error"))))
            (close! phone)))))))

(deftest a-message-while-no-phone-is-present-is-pushed-once
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            _ (subscribe! server keys "/sub/once")
            vapid (fn [] (get-in (let [phone (connect!)] (try (hello! phone 0) (finally (close! phone)))) [:push :vapid]))]
        (agent-says! (:state *env*) "the build is green")
        (is (empty? (pushes-after server 500)) "the push waits for the debounce")
        (advance! push/debounce-ms)
        (let [[push :as pushes] (await-pushes server 1)
              payload (json/parse-string (decrypt keys (:body push)) true)
              [claims k] (vapid-claims (get-in push [:headers "authorization"]))]
          (is (= 1 (count pushes)))
          (is (= {:v 1 :agent "agent-1" :kind "message" :chat "owner" :title "" :name "T3 test" :count 1
                  :body "the build is green"}
                 (dissoc payload :id :seq)))
          (is (= {:aud (:url server) :sub push-subject} (dissoc claims :exp)) "a valid VAPID JWT")
          (is (< (quot @(:clock *env*) 1000) (:exp claims) (+ (quot @(:clock *env*) 1000) (* 24 3600))))
          (is (= {"content-encoding" "aes128gcm" "ttl" "43200" "topic" "owner" "urgency" "normal"}
                 (select-keys (:headers push) ["content-encoding" "ttl" "topic" "urgency"])))
          (testing "the next welcome carries the key that signed it"
            (advance! 1000)
            (Thread/sleep 300)
            (is (= k (vapid)))))
        (advance! (* 5 push/interval-ms))
        (is (= 1 (count (pushes-after server 500))) "and none after")))))

(deftest a-foreground-phone-gets-no-push
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            _ (subscribe! server keys "/sub/fg")
            phone (connect!)]
        (hello! phone 0)
        (agent-says! (:state *env*) "you are looking")
        (await-frame phone (message-with "you are looking"))
        (advance! (* 2 push/interval-ms))
        (is (empty? (pushes-after server 500)))
        (testing "a push still waiting is cancelled once the phone comes to the foreground"
          (send-frame! phone {:type "presence" :foreground false})
          (Thread/sleep 200)
          (agent-says! (:state *env*) "while you look away")
          (await-frame phone (message-with "while you look away"))
          (send-frame! phone {:type "presence" :foreground true})
          (Thread/sleep 200)
          (advance! (* 2 push/interval-ms))
          (is (empty? (pushes-after server 500))))
        (close! phone)))))

(deftest a-backgrounded-phone-still-connected-gets-a-push
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            _ (subscribe! server keys "/sub/bg")
            phone (connect!)]
        (hello! phone 0)
        (send-frame! phone {:type "presence" :foreground false})
        (Thread/sleep 200)
        (ask! (:state *env*) "req-push" color-and-size)
        (is (await-frame phone (typed "clarify")) "the open socket still gets the card")
        (advance! push/debounce-ms)
        (let [[push] (await-pushes server 1)]
          (is (= {:kind "clarify" :count 2 :body "Which size?"}
                 (select-keys (json/parse-string (decrypt keys (:body push)) true) [:kind :count :body]))
              "the card and its sibling coalesce into one push")
          (is (= "high" (get-in push [:headers "urgency"])) "a question is urgent"))
        (close! phone)))))

(deftest away-pushes-coalesce-and-update-once-a-minute-per-chat
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            state (:state *env*)
            payloads #(mapv (fn [push] (select-keys (json/parse-string (decrypt keys (:body push)) true) [:count :body]))
                            @(:pushes server))]
        (subscribe! server keys "/sub/coalesce")
        (agent-says! state "one")
        (agent-says! state "two")
        (Thread/sleep 300)
        (advance! push/debounce-ms)
        (await-pushes server 1)
        (is (= [{:count 2 :body "two"}] (payloads)) "a turn's messages go out as one push")
        (agent-says! state "three")
        (Thread/sleep 300)
        (advance! (quot push/interval-ms 2))
        (is (= 1 (count (pushes-after server 500))) "no second push within the minute")
        (agent-says! state "four")
        (Thread/sleep 300)
        (advance! (quot push/interval-ms 2))
        (await-pushes server 2)
        (is (= [{:count 2 :body "two"} {:count 4 :body "four"}] (payloads))
            "a minute after the first, the newest event and the count since the phone last looked")
        (is (= ["owner" "owner"] (map #(get-in % [:headers "topic"]) @(:pushes server)))
            "each replaces the last at the push server")
        (advance! (* 5 push/interval-ms))
        (is (= 2 (count (pushes-after server 500))) "nothing new, nothing sent")))))

(deftest a-gone-endpoint-is-dropped
  (with-push-server [{:status 410}]
    (fn [server]
      (let [keys (phone-keys)
            state (:state *env*)]
        (subscribe! server keys "/sub/gone")
        (agent-says! state "first")
        (Thread/sleep 300)
        (advance! push/debounce-ms)
        (await-pushes server 1)
        (agent-says! state "second")
        (Thread/sleep 300)
        (advance! (* 2 push/interval-ms))
        (is (= 1 (count (pushes-after server 500))) "the endpoint is never used again")))))

(deftest a-busy-push-server-is-retried-when-it-says
  (with-push-server [{:status 429 :headers {"Retry-After" "20"}}]
    (fn [server]
      (let [keys (phone-keys)]
        (subscribe! server keys "/sub/busy")
        (agent-says! (:state *env*) "try again")
        (Thread/sleep 300)
        (advance! push/debounce-ms)
        (await-pushes server 1)
        (advance! 10000)
        (is (= 1 (count (pushes-after server 500))) "Retry-After wins over the 5 s first retry")
        (advance! 10000)
        (let [pushes (await-pushes server 2)]
          (is (= 2 (count pushes)))
          (is (= "try again" (:body (json/parse-string (decrypt keys (:body (second pushes))) true)))))
        (advance! (* 5 push/interval-ms))
        (is (= 2 (count (pushes-after server 500))) "the push it took is not sent again")))))

(deftest an-unreachable-push-server-backs-off-without-holding-up-the-others
  (with-push-server []
    (fn [server]
      (with-open [closed (reserve-port)]
        (let [keys (phone-keys)
              closed-port (.getLocalPort closed)]
          (subscribe! {:url (str "http://127.0.0.1:" closed-port)} keys "/sub/closed")
          (subscribe! server keys "/sub/open")
          (agent-says! (:state *env*) "anyone there?")
          (Thread/sleep 300)
          (advance! push/debounce-ms)
          (is (= ["/sub/open"] (map :path (await-pushes server 1))) "the reachable endpoint gets its push")
          (let [late (push-server! [] closed-port)]
            (try
              (is (empty? (pushes-after late 500)) "the refused push waits for its retry")
              (advance! 5000)
              (is (= ["/sub/closed"] (map :path (await-pushes late 1))) "and is retried once it is due")
              (is (= 1 (count (pushes-after late 500))))
              (finally ((:stop late)))))
          (is (= 1 (count @(:pushes server))) "the reachable endpoint is not pushed again"))))))

(deftest a-restart-neither-repeats-nor-loses-a-push
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            state (:state *env*)]
        (subscribe! server keys "/sub/restart")
        (agent-says! state "said before the restart")
        (Thread/sleep 300)
        (restart-pushing!)
        (advance! push/debounce-ms)
        (let [[push] (await-pushes server 1)]
          (is (= "said before the restart" (:body (json/parse-string (decrypt keys (:body push)) true))) "not lost"))
        (restart-pushing!)
        (advance! (* 5 push/interval-ms))
        (is (= 1 (count (pushes-after server 500))) "not repeated")))))

;; Phone over a Unix socket

(defn- socket-path [] (str (fs/path (:dir *env*) "phone.sock")))

(defn- start-on-socket!
  "Stop the bridge and start it again on the same state, listening on the Unix socket at [[socket-path]]."
  []
  (let [running (:bridge *env*)]
    (bridge/stop! @running)
    (reset! running (bridge/start! (assoc (bridge-config *env*) :listen {:socket (socket-path)})))))

(deftest the-phone-talks-over-a-unix-socket
  (start-on-socket!)
  (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions (socket-path)))))
  (is (not-any? #(str/starts-with? (fs/file-name %) ".sock-") (fs/list-dir (:dir *env*)))
      "the private directory the socket was bound in is gone")
  (is (= [401 401] [(unix-status (socket-path) nil) (unix-status (socket-path) "wrong")]))
  (testing "a file uploads over the socket too"
    (with-open [ch (SocketChannel/open (UnixDomainSocketAddress/of (socket-path)))]
      (is (= 401 (request! ch (put-head "u1" 3 nil) (.getBytes "abc" "UTF-8")))))
    (with-open [ch (SocketChannel/open (UnixDomainSocketAddress/of (socket-path)))]
      (is (= 201 (request! ch (put-head "u1" 3 "phone-secret") (.getBytes "abc" "UTF-8"))))))
  (let [phone (connect-unix! (socket-path))
        long-text (str/join " " (repeat 200 "long"))]
    (is (= "T3 test" (:agent (hello! phone 0))))
    (send-frame! phone {:type "message" :client_id "c1" :text long-text})
    (is (= "c1" (:client_id (await-frame phone (typed "ack")))))
    (is (some? (await-frame phone (message-with (str "echo: " long-text)))))
    (close! phone))
  (bridge/stop! @(:bridge *env*))
  (is (not (fs/exists? (socket-path) {:nofollow-links true})) "a clean stop removes the socket")
  (reset! (:bridge *env*) (bridge/start! (bridge-config *env*))))

(deftest a-stale-socket-is-replaced
  (doto (ServerSocketChannel/open StandardProtocolFamily/UNIX)
    (.bind (UnixDomainSocketAddress/of (socket-path)))
    (.close))
  (is (fs/exists? (socket-path)) "a closed server leaves its socket file behind")
  (start-on-socket!)
  (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions (socket-path)))))
  (let [phone (connect-unix! (socket-path))]
    (is (some? (hello! phone 0)))
    (close! phone)))

(defn- start-error
  "Start a second bridge on its own state, listening on the Unix socket at `path`. Return the message it
  fails with, or stop it and return nil."
  [path]
  (let [config (assoc (bridge-config *env*) :state-dir (str (fs/path (:dir *env*) "other-state"))
                      :listen {:socket (str path)} :agent-mcp {:port 0})]
    (try (bridge/stop! (bridge/start! config)) nil (catch Exception e (ex-message e)))))

(deftest a-file-at-the-socket-path-stops-the-start
  (doseq [make! [#(spit (socket-path) "keep me") #(fs/create-dir (socket-path))]]
    (make!)
    (is (re-find #"exists and is not a socket" (str (start-error (socket-path)))))
    (is (or (fs/directory? (socket-path)) (= "keep me" (slurp (socket-path)))) "the file is left alone")
    (fs/delete-tree (socket-path))))

(deftest a-second-bridge-on-a-live-socket-fails-to-start
  (start-on-socket!)
  (is (re-find #"another process is listening on .*phone\.sock" (str (start-error (socket-path)))))
  (let [phone (connect-unix! (socket-path))]
    (is (= "T3 test" (:agent (hello! phone 0))) "the first bridge still answers the phone")
    (close! phone))
  (testing "a bridge stopping leaves a socket that replaced its own"
    (fs/delete (socket-path))
    (with-open [_other (doto (ServerSocketChannel/open StandardProtocolFamily/UNIX)
                         (.bind (UnixDomainSocketAddress/of (socket-path))))]
      (bridge/stop! @(:bridge *env*))
      (is (fs/exists? (socket-path) {:nofollow-links true})))
    (reset! (:bridge *env*) (bridge/start! (bridge-config *env*)))))

(defn- path-of-length
  "Return a socket path of `n` bytes named `name` in a new directory under the test directory."
  [n name]
  (let [dir (fs/path (:dir *env*) "d")
        dir (str dir (apply str (repeat (- n (count (str dir)) 1 (count name)) "d")))]
    (fs/create-dir dir {:posix-file-permissions "rwx------"})
    (str (fs/path dir name))))

(deftest a-socket-path-of-90-bytes-binds-and-a-longer-one-is-refused
  (let [path (path-of-length 90 "s")
        running (:bridge *env*)]
    (is (= 90 (count path)))
    (bridge/stop! @running)
    (reset! running (bridge/start! (assoc (bridge-config *env*) :listen {:socket path})))
    (let [phone (connect-unix! path)]
      (is (= "T3 test" (:agent (hello! phone 0))))
      (close! phone)))
  (let [path (path-of-length 91 "phone.sock")]
    (is (re-find #"is 91 bytes long; a socket path may be at most 90" (str (start-error path))))
    (is (empty? (fs/list-dir (fs/parent path))) "nothing is left in its directory")))

(deftest a-socket-directory-others-can-write-stops-the-start
  (let [shared (fs/path (:dir *env*) "shared")
        link (fs/path (:dir *env*) "link")]
    (fs/create-dir shared {:posix-file-permissions "rwxrwx---"})
    (fs/set-posix-file-permissions shared "rwxrwx---")
    (fs/create-sym-link link (:dir *env*))
    (doseq [[dir problem] [[shared #"writable by group or others.*chmod go-w"]
                           [link #"is a symlink"]
                           [(fs/path (:dir *env*) "missing") #"does not exist"]]]
      (is (re-find problem (str (start-error (fs/path dir "phone.sock")))) (str dir))
      (is (not (fs/exists? (fs/path dir "phone.sock") {:nofollow-links true}))))))

(deftest a-socket-directory-another-user-owns-stops-the-start
  ;; "/" stands in for a directory another user owns; when it is ours, as when the tests run as root,
  ;; there is nothing to check.
  (if (= (str (fs/owner "/")) (System/getProperty "user.name"))
    (println "skipped: / is owned by the test user")
    (is (re-find #"is owned by uid \d+, not this user" (str (start-error "/t3-dots-bridge-test.sock"))))))

(defn- read-listen
  "Write the test config with `:listen` set to `listen`, or without it for `::omitted`, and return the
  `:listen` that [[bridge/read-config]] gives back, or its error message."
  [listen]
  (let [path (str (fs/path (:dir *env*) "config.edn"))]
    (spit path (pr-str (if (= ::omitted listen)
                         (dissoc (bridge-config *env*) :listen)
                         (assoc (bridge-config *env*) :listen listen))))
    (try (:listen (bridge/read-config path)) (catch clojure.lang.ExceptionInfo e (ex-message e)))))

(deftest config-listens-on-exactly-one-of-a-socket-or-a-port
  (is (= {:socket "/run/dots/phone.sock"} (read-listen {:socket "/run/dots/phone.sock"})))
  (is (= {:ip "0.0.0.0" :port 9000} (read-listen {:ip "0.0.0.0" :port 9000})))
  (doseq [listen [{:socket "/run/dots/phone.sock" :ip "127.0.0.1" :port 8787} {:socket "/run/dots/phone.sock" :port 8787}
                  {:socket "/run/dots/phone.sock" :ip "127.0.0.1"} {:ip "127.0.0.1" :port "8787"} "127.0.0.1:8787"]]
    (is (re-find #"^Config :listen must be either" (str (read-listen listen))) (pr-str listen))))

(deftest the-phone-listener-defaults-to-loopback
  (is (= {:ip "127.0.0.1" :port 8787} (read-listen ::omitted)))
  (is (= {:ip "0.0.0.0" :port 8787} (read-listen {:ip "0.0.0.0"})))
  (let [running (:bridge *env*)
        listen (read-listen {:port 0})]
    (is (= {:ip "127.0.0.1" :port 0} listen))
    (bridge/stop! @running)
    (reset! running (bridge/start! (assoc (bridge-config *env*) :listen listen)))
    (let [phone (connect!)]
      (is (= "T3 test" (:agent (hello! phone 0))))
      (close! phone))))

;; Default locations: XDG base directories

(defn- mode [path] (fs/posix->str (fs/posix-file-permissions path)))

(deftest with-no-config-path-the-bridge-uses-the-xdg-directories
  (let [xdg (fs/path (:dir *env*) "xdg")
        config-dir (fs/path xdg "config" "t3-dots-bridge")
        state-dir (fs/path xdg "state" "t3-dots-bridge")
        ;; A short path of its own: a socket path may be at most 90 bytes.
        runtime-dir (fs/create-temp-dir {:prefix "r" :posix-file-permissions "rwx------"})
        socket (fs/path runtime-dir "t3-dots-bridge" "phone.sock")
        _ (fs/create-dirs config-dir)
        _ (spit (str (fs/path config-dir "phone-token")) "phone-secret\n")
        _ (spit (str (fs/path config-dir "config.edn"))
                (pr-str (-> (bridge-config *env*)
                            (dissoc :state-dir :phone-token-file)
                            (assoc :listen :socket :agent-mcp {:port 0}))))
        proc (process/process [(System/getenv "T3_DOTS_BRIDGE_BIN")]
                              {:env {"PATH" (System/getenv "PATH")
                                     "LD_LIBRARY_PATH" (str (System/getenv "LD_LIBRARY_PATH"))
                                     "HOME" (str (fs/path xdg "home"))
                                     "XDG_CONFIG_HOME" (str (fs/path xdg "config"))
                                     "XDG_STATE_HOME" (str (fs/path xdg "state"))
                                     "XDG_RUNTIME_DIR" (str runtime-dir)}
                               :out :inherit :err :inherit})]
    (try
      (is (eventually #(fs/exists? socket {:nofollow-links true})) "the phone socket is in the runtime directory")
      (let [phone (connect-unix! socket)]
        (is (= "T3 test" (:agent (hello! phone 0))) "the phone token comes from the config directory")
        (send-frame! phone {:type "message" :client_id "c1" :text "xdg"})
        (is (some? (await-frame phone (message-with "echo: xdg"))))
        (close! phone))
      (is (fs/exists? (fs/path state-dir "bridge.sqlite")) "the state is in the state directory")
      (is (= ["rwx------" "rwx------" "rwx------"]
             (map mode [(fs/parent socket) state-dir (fs/path state-dir "blobs")]))
          "the directories the bridge creates are private")
      (finally
        (process/destroy-tree proc)
        @proc
        (fs/delete-tree runtime-dir)))))

(deftest explicit-locations-win-over-the-xdg-defaults
  (let [path (str (fs/path (:dir *env*) "explicit.edn"))
        explicit (bridge-config *env*)]
    (spit path (pr-str explicit))
    (is (= (select-keys explicit [:state-dir :phone-token-file :listen])
           (select-keys (bridge/read-config path) [:state-dir :phone-token-file :listen])))))

;; Pairing: the string and QR code `t3-dots-bridge pair` prints.

(defn- pairing-fields
  "The query fields of pairing string `s`, decoded as the app decodes them."
  [s]
  (let [uri (URI. s)]
    (assoc (into {} (map (fn [field]
                           (let [[k v] (str/split field #"=" 2)]
                             [(keyword k) (URLDecoder/decode v "UTF-8")])))
                 (str/split (.getRawQuery uri) #"&"))
           :scheme (.getScheme uri) :host (.getHost uri))))

(defn- pair-with!
  "What [[bridge/pair]] prints for the test config plus `config` and the token `token`, or its error message."
  [config token url]
  (let [path (str (fs/path (:dir *env*) "pair.edn"))]
    (spit (str (fs/path (:dir *env*) "phone-token")) (str token "\n"))
    (spit path (pr-str (merge (bridge-config *env*) config)))
    (try (bridge/pair path url) (catch clojure.lang.ExceptionInfo e (ex-message e)))))

(defn- scan
  "The text `zbarimg` reads from the QR code in `printed`, drawn as a black-on-white image."
  [printed]
  (let [lines (->> (str/split-lines printed)
                   (filter #(str/includes? % "\033[38;2;0;0;0;48;2;255;255;255m"))
                   (map #(str/replace % #"\033\[[0-9;]*m" "")))
        rows (mapcat (fn [line] [(map #(if (#{\█ \▀} %) 1 0) line) (map #(if (#{\█ \▄} %) 1 0) line)]) lines)
        scale 4
        image (str (fs/path (:dir *env*) "qr.pbm"))]
    (spit image (str "P1\n" (* scale (count (first rows))) " " (* scale (count rows)) "\n"
                     (str/join "\n" (for [row rows _ (range scale)] (str/join " " (mapcat #(repeat scale %) row))))
                     "\n"))
    (str/trim-newline (:out (process/sh "zbarimg" "--raw" "-q" image)))))

(deftest the-pairing-string-carries-url-and-token-intact
  (doseq [[url token] [["wss://quine.example:18900/dots/ws" "abc123"]
                       ["wss://h.example/dots/ws?a=1&b=2+3" "t&o=k+e/n with spaces"]
                       ["wss://h.example/p%20q/dots/ws" "%2F already-encoded ~*"]
                       ["ws://[::1]:8787/dots/ws" "ünïcödé 鍵 𝄞"]]]
    (let [s (first (str/split-lines (pair-with! {} token url)))]
      (is (str/starts-with? s "mycroft://pair?v=1&url="))
      (is (not (re-find #"[ +]" s)) s)
      (is (= {:scheme "mycroft" :host "pair" :v "1" :url url :token token} (pairing-fields s))))))

(deftest pairing-takes-the-url-from-the-config-and-the-flag-wins
  (let [from-config #(:url (pairing-fields (first (str/split-lines %))))]
    (is (= "wss://config.example/dots/ws"
           (from-config (pair-with! {:public-url "wss://config.example/dots/ws"} "tok" nil))))
    (is (= "wss://flag.example/dots/ws"
           (from-config (pair-with! {:public-url "wss://config.example/dots/ws"} "tok" "wss://flag.example/dots/ws"))))))

(deftest pairing-without-a-gateway-url-is-refused
  (is (re-find #"^No gateway URL: pass --url" (str (pair-with! {} "tok" nil))))
  (doseq [bad ["https://h.example/dots/ws" "wss:///dots/ws" "wss://" "wss://gateway.example:bad/dots/ws"
               "wss://gateway.example:70000/dots/ws"]]
    (is (re-find #"must be wss:// or ws:// with a host" (str (pair-with! {} "tok" bad))) bad)))

(deftest a-public-url-only-matters-to-pair
  (let [config {:public-url "https://gateway.example/dots/ws"}]
    (is (re-find #"must be wss:// or ws:// with a host" (str (pair-with! config "tok" nil))))
    (is (= "wss://gateway.example/dots/ws"
           (:url (pairing-fields (first (str/split-lines (pair-with! config "tok" "wss://gateway.example/dots/ws")))))))
    (let [path (str (fs/path (:dir *env*) "run.edn"))]
      (spit path (pr-str (merge (bridge-config *env*) config)))
      (is (= "https://gateway.example/dots/ws" (:public-url (bridge/read-config path)))
          "running the bridge does not validate a URL only pair uses"))))

(deftest the-qr-code-is-drawn-in-colours-no-theme-can-remap
  (let [qr-lines (->> (str/split-lines (pair-with! {} "tok" "wss://quine.example:18900/dots/ws")) (drop 2) (remove str/blank?))]
    (is (seq qr-lines))
    (is (every? #(str/starts-with? % "\033[38;2;0;0;0;48;2;255;255;255m") qr-lines))
    (is (not-any? #(re-find #"\033\[(3[0-7]|9[0-7]|4[0-7]|10[0-7])[;m]" %) qr-lines))))

(deftest the-qr-code-scans-back-to-the-pairing-string
  (doseq [token ["short" "t&o=k+e/n ünï 𝄞" (apply str (repeat 300 "x"))]]
    (let [printed (pair-with! {} token "wss://quine.example:18900/dots/ws")]
      (is (= (first (str/split-lines printed)) (scan printed))))))

(deftest the-pair-command-explains-a-missing-url
  (let [path (str (fs/path (:dir *env*) "pair.edn"))
        _ (spit path (pr-str (bridge-config *env*)))
        {:keys [exit out err]} (process/sh (System/getenv "T3_DOTS_BRIDGE_BIN") "pair" path)]
    (is (= 2 exit))
    (is (= "" out))
    (is (re-find #"No gateway URL: pass --url .*\nUsage: t3-dots-bridge pair" err))))

;; The Approvals tab: the main thread's approval requests, pending and past, answered from the phone
;; for commands, push hooks, MCP confirmations and file changes.

(def ^:private tool-item-types
  "The turn item of the tool call a command or file change request asks about."
  {"command" "command_execution" "file-change" "file_change"})

(defn- tool-call-started!
  "Start the agent's tool call `native-id` of the live run, a turn item of `type` with the fields
  `item`."
  ([state native-id type] (tool-call-started! state native-id type {}))
  ([state native-id type item]
   (let [at (clock state)]
     (emit! state "turn-item.updated" (merge {:id (str "tool-" native-id) :type type :runId "run-live" :status "running"
                                              :nativeItemRef {:driver "claudeAgent" :nativeId native-id :strength "strong"}
                                              :title nil :input "tool input" :fileName "tool-file"
                                              :startedAt at :completedAt nil :updatedAt at}
                                             item)))))

(defn- approval-asked!
  "Have the agent of the live run ask for approval `request-id`, a runtime request of `kind`, as
  Claude's adapter does (ClaudeAdapterV2.ts:14586): the tool call it asks about, by default the one
  of `kind`, then the request, then its `approval_request` turn item with the fields `item`."
  ([state request-id kind item] (approval-asked! state request-id kind item (tool-item-types kind)))
  ([state request-id kind item tool-type]
   (when tool-type (tool-call-started! state request-id tool-type))
   (let [at (clock state)]
     (emit! state "runtime-request.updated" {:id request-id :kind kind :status "pending" :createdAt at :resolvedAt nil
                                             :responseCapability {:type "live" :providerSessionId "session-1"}})
     (emit! state "turn-item.updated" (merge {:id (str "item-" request-id) :type "approval_request" :requestId request-id
                                              :requestKind kind :runId "run-live" :status "waiting" :title nil
                                              :nativeItemRef {:driver "claudeAgent" :nativeId request-id :strength "strong"}
                                              :startedAt at :completedAt nil :updatedAt at}
                                             item)))))

(defn- answer!
  "Have `phone` answer approval `card`, as the phone shows it, with `choice`."
  [phone card choice]
  (send-frame! phone {:type "approval" :approval_id (:approval_id card) :choice choice :scope_id (:scope_id card)}))

(defn- approved-in-t3!
  "Answer approval request `request-id` at the desk with T3 decision `decision`."
  [state request-id decision]
  (let [request (some #(when (= request-id (:id %)) %) (:runtimeRequests (projection (:events @state))))]
    (emit! state "runtime-request.updated" (assoc request :status "resolved" :resolvedAt (clock state) :decision decision))))

(defn- approval-of [id] #(and (= "approval" (:type %)) (= id (:approval_id %))))
(defn- resolved-of [id] #(and (= "approval_resolved" (:type %)) (= id (:approval_id %))))

(defn- approvals! [phone frame]
  (send-frame! phone (assoc frame :type "approvals_get"))
  (await-frame phone (typed "approvals")))

(defn- live-run! [state]
  (user-types-in-t3! state "lint and push" "msg-live" "run-live")
  (run-is! state "running"))

(def ^:private push-hooks-item
  "What T3 asks before it runs a repository's push hooks: its own MCP elicitation, which offers no
  grant for the session (ClaudeAdapterV2.ts:14290), with the start of the key of the hooks' contents
  (`pushHooksQuestion` in handlers.ts)."
  {:prompt (str "Push feat-x and run this repository's hook file .githooks/pre-push and its configured hook "
                "lint (\"nix run .#lint\") (contents 1a2b3c4d 5e6f7a8b)?")
   :pushHooks {:branch "feat-x" :files [".githooks/pre-push"] :commands [{:name "lint" :command "nix run .#lint"}]}
   :options [{:decision "cancel" :label "Cancel"} {:decision "decline" :label "Decline"} {:decision "accept" :label "Approve"}]})

(deftest a-command-approval-is-allowed-from-the-phone
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (live-run! state)
    (approval-asked! state "req-cmd" "command" {:prompt "rm -rf build/cache" :reason "Dangerous rm: path not verified"
                                                :fullAccessOverride "provider_check"})
    (let [card (await-frame phone (approval-of "req-cmd"))]
      (is (= {:id "req-cmd" :chat "owner" :kind "command" :title "Run rm -rf build/cache?"
              :explanation "Dangerous rm: path not verified" :details [["Command" "rm -rf build/cache"]] :complete true
              :why "provider_check" :run "run-live" :status "pending" :choice nil :decided_at nil :answerable true
              :choices [{:choice "once" :label "Approve"} {:choice "deny" :label "Decline"}]}
             (select-keys card [:id :chat :kind :title :explanation :details :complete :why :run :status :choice
                                :decided_at :answerable :choices]))
          "the chat shows it with T3's default choices")
      (answer! phone card "once"))
    (is (= {:status "allowed" :choice "once"} (select-keys (await-frame phone (resolved-of "req-cmd")) [:status :choice])))
    (is (= [["req-cmd" "accept"]] (:decisions (t3-state))) "T3 got the answer once")
    (let [{:keys [pending history]} (approvals! phone {})]
      (is (empty? pending))
      (is (= [["req-cmd" "allowed" "once"]] (map (juxt :approval_id :status :choice) history))))
    (testing "a phone that was away gets the outcome in its replay"
      (let [phone (connect!)]
        (is (= ["allowed"] (keep #(when ((approval-of "req-cmd") %) (:status %)) (:history (hello! phone 0)))))
        (close! phone)))
    (close! phone)))

(deftest push-hooks-are-denied-from-the-phone
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (live-run! state)
    (approval-asked! state "req-hooks" "mcp-elicitation" push-hooks-item)
    (let [card (await-frame phone (approval-of "req-hooks"))]
      (is (= {:kind "push_hooks" :title "Run the push hooks for feat-x?"
              :details [["Branch" "feat-x"] ["Hook file" ".githooks/pre-push"] ["Configured hook" "lint: nix run .#lint"]
                        ["Contents" "1a2b3c4d 5e6f7a8b"]]
              :choices [{:choice "once" :label "Approve"} {:choice "deny" :label "Decline"}]}
             (select-keys card [:kind :title :details :choices])))
      (answer! phone card "deny"))
    (is (= {:status "denied" :choice "deny"} (select-keys (await-frame phone (resolved-of "req-hooks")) [:status :choice])))
    (is (= [["req-hooks" "decline"]] (:decisions (t3-state))))
    (close! phone)))

(deftest mcp-confirmations-and-file-changes-are-answered-from-the-phone
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (live-run! state)
    (approval-asked! state "req-mcp" "mcp-elicitation"
                     {:prompt "Create the issue \"Bridge drops a wake\"" :appName "Linear"
                      :options [{:decision "cancel" :label "Cancel"} {:decision "decline" :label "Decline"}
                                {:decision "acceptForSession" :label "Always allow this session"}
                                {:decision "accept" :label "Approve"}]})
    (approval-asked! state "req-edit" "file-change" {:prompt "Edit hosts/mali/zrepl.nix"})
    (let [mcp (await-frame phone (approval-of "req-mcp"))
          edit (await-frame phone (approval-of "req-edit"))]
      (is (= {:title "Linear: Create the issue \"Bridge drops a wake\""
              :details [["App" "Linear"] ["Request" "Create the issue \"Bridge drops a wake\""]]}
             (select-keys mcp [:title :details])))
      (is (= {:kind "edit" :details [["File" "tool-file"] ["Request" "Edit hosts/mali/zrepl.nix"]]}
             (select-keys edit [:kind :details])))
      (answer! phone mcp "deny")
      (answer! phone edit "once"))
    (is (eventually #(= #{["req-mcp" "decline"] ["req-edit" "accept"]} (set (:decisions (t3-state))))))
    (close! phone)))

(deftest a-file-change-card-names-the-whole-path
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (live-run! state)
    (doseq [[id dir] [["req-a" "/home/u/a"] ["req-b" "/home/u/b"]]]
      (tool-call-started! state id "file_change" {:fileName (str dir "/notes.txt")})
      (approval-asked! state id "file-change" {:prompt "notes.txt"} nil))
    (let [a (await-frame phone (approval-of "req-a"))
          b (await-frame phone (approval-of "req-b"))]
      (is (= [[["File" "/home/u/a/notes.txt"] ["Request" "notes.txt"]]
              [["File" "/home/u/b/notes.txt"] ["Request" "notes.txt"]]]
             (map :details [a b])))
      (is (not= (:scope_id a) (:scope_id b)) "the same name in another directory is another scope")
      (send-frame! phone {:type "approval_get" :approval_id "req-a"})
      (is (= {:rows (:details a) :scope_id (:scope_id a)}
             (select-keys (await-frame phone (typed "approval_scope")) [:rows :scope_id])))
      (answer! phone b "once"))
    (is (eventually #(= [["req-b" "accept"]] (:decisions (t3-state)))))
    (close! phone)))

(deftest the-phone-grants-only-one-answer-at-a-time
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (live-run! state)
    (approval-asked! state "req-cmd" "command" {:prompt "curl https://example.com"
                                                :options [{:decision "decline" :label "Decline"}
                                                          {:decision "acceptForSession" :label "Always allow this session"}
                                                          {:decision "acceptAlways" :label "Always allow"}
                                                          {:decision "accept" :label "Approve"}]})
    (let [card (await-frame phone (approval-of "req-cmd"))]
      (is (= [{:choice "once" :label "Approve"} {:choice "deny" :label "Decline"}] (:choices card)))
      (doseq [standing ["session" "always"]]
        (answer! phone card standing)
        (is (= {:code "bad_approval" :approval_id "req-cmd"}
               (select-keys (await-frame phone (typed "error")) [:code :approval_id]))
            standing))
      (is (empty? (:decisions (t3-state))) "T3 got no standing answer"))
    (testing "a standing answer at the desk reaches the phone"
      (approved-in-t3! state "req-cmd" "acceptForSession")
      (is (= {:status "allowed" :choice "session"}
             (select-keys (await-frame phone (resolved-of "req-cmd")) [:status :choice]))))
    (close! phone)))

(deftest approvals-the-phone-cannot-answer-are-refused-by-their-id
  (let [state (:state *env*)
        phone (connect!)
        refusal (fn [frame]
                  (send-frame! phone (merge {:type "approval" :scope_id "scope"} frame))
                  (await-frame phone (typed "error")))]
    (hello! phone 0)
    (live-run! state)
    (emit! state "turn-item.updated" {:id "item-secret" :type "secret_request" :runId "run-live"
                                      :label "Paperless API token" :reason "To file the inbox I need a token."
                                      :secretStatus "pending" :status "waiting"
                                      :startedAt (clock state) :updatedAt (clock state)})
    (approval-asked! state "req-read" "file-read" {:prompt "Read ~/.ssh/config"})
    (approval-asked! state "req-cmd" "command" {:prompt "git push"
                                                :options [{:decision "acceptForSession" :label "Always allow this session"}
                                                          {:decision "accept" :label "Approve"}]})
    (is (= {:kind "secret" :title "Paperless API token" :explanation "To file the inbox I need a token."
            :status "pending" :answerable false :choices []}
           (select-keys (await-frame phone (approval-of "item-secret"))
                        [:kind :title :explanation :status :answerable :choices])))
    (let [{:keys [scope_id]} (await-frame phone (approval-of "req-cmd"))]
      (is (= "approval_changed" (:code (refusal {:approval_id "req-cmd" :choice "once"}))) "the phone has not seen it")
      (is (= "bad_approval" (:code (refusal {:approval_id "req-cmd" :choice "once" :scope_id nil}))))
      (swap! state assoc :failing-answers 1)
      (is (= {:code "approval_refused" :approval_id "req-cmd" :message "orchestration.dispatchCommand: T3 is busy"}
             (select-keys (refusal {:approval_id "req-cmd" :choice "once" :scope_id scope_id}) [:code :approval_id :message]))))
    (is (= {:type "error" :code "approval_in_t3" :client_id "a1" :approval_id "item-secret"}
           (refusal {:approval_id "item-secret" :choice "once" :client_id "a1"}))
        "a secret is answered in T3")
    (is (= "approval_in_t3" (:code (refusal {:approval_id "req-read" :choice "once"}))) "so is a file read")
    (is (= "unknown_approval" (:code (refusal {:approval_id "req-none" :choice "once"}))))
    (is (= "bad_choice" (:code (refusal {:approval_id "req-cmd" :choice "deny"}))) "T3 does not offer it")
    (is (= "bad_approval" (:code (refusal {:approval_id "req-cmd" :choice "maybe"}))))
    (approved-in-t3! state "req-cmd" "accept")
    (is (= {:status "allowed" :choice "once"} (select-keys (await-frame phone (resolved-of "req-cmd")) [:status :choice]))
        "an answer at the desk reaches the phone")
    (is (= "approval_closed" (:code (refusal {:approval_id "req-cmd" :choice "deny"}))))
    (is (empty? (:decisions (t3-state))) "T3 got no answer from the phone")
    (close! phone)))

(deftest the-approval-history-pages-thirty-at-a-time-and-survives-a-restart
  (let [state (:state *env*)
        phone (connect!)
        id #(format "req-%02d" %)]
    (hello! phone 0)
    (live-run! state)
    (doseq [n (range 35)]
      (approval-asked! state (id n) "command" {:prompt (str "echo " n)})
      (approved-in-t3! state (id n) (if (even? n) "accept" "decline")))
    (is (eventually #(= (id 34) (:approval_id (first (:history (approvals! phone {})))))))
    (close! phone)
    (restart-bridge!)
    (let [phone (connect!)
          newest (approvals! phone {})
          oldest (approvals! phone {:before (:before newest)})]
      (is (= (map id (range 34 4 -1)) (map :approval_id (:history newest))) "newest first")
      (is (= [[(id 4) "allowed"] [(id 3) "denied"] [(id 2) "allowed"] [(id 1) "denied"] [(id 0) "allowed"]]
             (map (juxt :approval_id :status) (:history oldest))))
      (is (nil? (:before oldest)))
      (send-frame! phone {:type "approvals_get" :before "not-a-cursor"})
      (is (= "bad_cursor" (:code (await-frame phone (typed "error")))))
      (close! phone))))

(deftest an-approval-that-came-and-went-while-the-bridge-was-down-is-history-only
  (let [state (:state *env*)]
    (live-run! state)
    (restart-bridge! #(do (approval-asked! state "req-old" "command" {:prompt "make"})
                          (approved-in-t3! state "req-old" "accept")))
    (let [phone (connect!)]
      (is (eventually #(= [["req-old" "allowed"]] (map (juxt :approval_id :status) (:history (approvals! phone {}))))))
      (is (not-any? (approval-of "req-old") (:history (hello! phone 0))) "the chat does not show it")
      (close! phone))))

(deftest an-approval-while-the-phone-is-away-is-pushed-urgently
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            state (:state *env*)]
        (subscribe! server keys "/sub/approval")
        (live-run! state)
        (approval-asked! state "req-push" "mcp-elicitation" push-hooks-item)
        (Thread/sleep 500)
        (advance! push/debounce-ms)
        (let [[push] (await-pushes server 1)]
          (is (= {:kind "approval" :id "req-push" :body "Run the push hooks for feat-x?"}
                 (select-keys (json/parse-string (decrypt keys (:body push)) true) [:kind :id :body])))
          (is (= "high" (get-in push [:headers "urgency"])) "an approval is urgent"))))))

;; T3's Codex adapter turns a bare request for permissions into a `command` approval when it asks
;; for no file access, and a `file-change` one when it asks to write (CodexAdapterV2.ts:793). It asks
;; about the request_permissions tool call, which has no turn item.

(defn- permissions-asked!
  "Have Codex ask for the permissions `prompt` lists, as T3's Codex adapter shows them, as approval
  `request-id` of runtime request `kind`."
  [state request-id kind prompt]
  (approval-asked! state request-id kind {:prompt prompt :nativeItemRef {:driver "codex" :nativeId (str "call-" request-id)
                                                                         :strength "strong"}}
                   nil))

(deftest a-permissions-request-t3-names-a-command-or-file-change-is-answered-in-t3
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (live-run! state)
    (permissions-asked! state "req-network" "command" "network")
    (let [network (await-frame phone (approval-of "req-network"))
          _ (permissions-asked! state "req-write" "file-change" "write /w\nnetwork")
          write (await-frame phone (approval-of "req-write"))]
      (is (= [{:kind "permission" :title "network" :answerable false :choices []}
              {:kind "permission" :title "write /w" :answerable false :choices []}]
             (map #(select-keys % [:kind :title :answerable :choices]) [network write])))
      (is (= [["Request" "write /w"] ["Request" "network"]] (:details write)) "the card shows every grant")
      (doseq [card [network write]]
        (send-frame! phone {:type "approval_get" :approval_id (:approval_id card)})
        (answer! phone (await-frame phone (typed "approval_scope")) "once")
        (is (= {:code "approval_in_t3" :approval_id (:approval_id card)}
               (select-keys (await-frame phone (typed "error")) [:code :approval_id])))))
    (testing "a command whose tool call T3 sends after the request is answered once it comes"
      (approval-asked! state "req-late" "command" {:prompt "make deploy"} nil)
      (is (= "permission" (:kind (await-frame phone (approval-of "req-late")))))
      (tool-call-started! state "req-late" "command_execution")
      (let [card (await-frame phone #(and ((approval-of "req-late") %) (:answerable %)))]
        (is (= "command" (:kind card)))
        (answer! phone card "once")))
    (is (eventually #(= [["req-late" "accept"]] (:decisions (t3-state)))) "T3 got only the command's answer")
    (close! phone)))

(def ^:private patch-prompt
  "T3's prompt for a patch of 21 files that also grants writing to `/w` (CodexAdapterV2.ts:246)."
  (str/join "\n" (concat (for [n (range 21)] (format "update src/module-%02d/handlers/very/deep/path/file.clj" n))
                         ["write /w"])))

(deftest the-phone-answers-an-approval-only-after-seeing-all-it-grants
  (let [state (:state *env*)
        phone (connect!)
        scope! (fn [id]
                 (send-frame! phone {:type "approval_get" :approval_id id})
                 (await-frame phone (typed "approval_scope")))]
    (hello! phone 0)
    (live-run! state)
    (approval-asked! state "req-patch" "file-change" {:prompt patch-prompt})
    (let [card (await-frame phone (approval-of "req-patch"))
          {:keys [rows scope_id]} (scope! "req-patch")]
      (is (= {:details-shown 16 :complete false :scope_id nil :answerable true}
             {:details-shown (count (:details card)) :complete (:complete card) :scope_id (:scope_id card)
              :answerable (:answerable card)})
          "the card is a summary")
      (is (= 23 (count rows)))
      (is (= ["Request" "write /w"] (last rows)) "the scope holds the grant the card leaves out")
      (answer! phone card "once")
      (is (= "bad_approval" (:code (await-frame phone (typed "error")))) "the summary names no scope to answer")
      (answer! phone {:approval_id "req-patch" :scope_id scope_id} "once")
      (is (eventually #(= [["req-patch" "accept"]] (:decisions (t3-state)))) "an answer to all of it reaches T3"))
    (testing "push hooks whose contents change while the request waits"
      (approval-asked! state "req-hooks" "mcp-elicitation" push-hooks-item)
      (let [card (await-frame phone (approval-of "req-hooks"))]
        (is (= ["Contents" "1a2b3c4d 5e6f7a8b"] (last (:details card))))
        (is (= (:scope_id card) (:scope_id (scope! "req-hooks"))) "the card shows all of it")
        (emit! state "turn-item.updated" (merge (some #(when (= "item-req-hooks" (:id %)) %)
                                                      (:turnItems (projection (:events @state))))
                                                {:prompt (str/replace (:prompt push-hooks-item) "1a2b3c4d" "99999999")}))
        (is (= ["Contents" "99999999 5e6f7a8b"]
               (last (:details (await-frame phone #(and ((approval-of "req-hooks") %)
                                                        (not= (:scope_id card) (:scope_id %)))))))
            "the new contents show")
        (answer! phone card "once")
        (is (= "approval_changed" (:code (await-frame phone (typed "error")))))))
    (send-frame! phone {:type "approval_get" :approval_id "req-none"})
    (is (= "unknown_approval" (:code (await-frame phone (typed "error")))))
    (close! phone)))

(defn- stored!
  "Wait until the bridge has stored event `id`."
  [id]
  (is (eventually #(store/event (:store @(:bridge *env*)) id)) (str id " is stored")))

(defn- closed!
  "Wait until the bridge has stored that approval `id` is no longer pending."
  [id]
  (is (eventually #(not= "pending" (:status (store/event (:store @(:bridge *env*)) id)))) (str id " is closed")))

(deftest an-approval-answered-before-its-push-is-never-pushed
  (with-push-server [{:status 503}]
    (fn [server]
      (let [keys (phone-keys)
            state (:state *env*)]
        (subscribe! server keys "/sub/closed")
        (live-run! state)
        (testing "answered at the desk during the wait"
          (approval-asked! state "req-desk" "command" {:prompt "make"})
          (stored! "req-desk")
          (approved-in-t3! state "req-desk" "decline")
          (closed! "req-desk")
          (advance! push/debounce-ms)
          (is (empty? (pushes-after server 500))))
        (testing "answered while its push waits to be retried"
          (approval-asked! state "req-retry" "command" {:prompt "make check"})
          (stored! "req-retry")
          (advance! push/debounce-ms)
          (is (= 1 (count (await-pushes server 1))) "the push server is busy")
          (approved-in-t3! state "req-retry" "accept")
          (closed! "req-retry")
          (advance! 600000)
          (is (= 1 (count (pushes-after server 500))) "the retry is called off"))
        (testing "expired while the bridge was down"
          (approval-asked! state "req-down" "command" {:prompt "make install"})
          (stored! "req-down")
          (restart-pushing! #(emit! state "runtime-request.updated"
                                    (assoc (some (fn [r] (when (= "req-down" (:id r)) r))
                                                 (:runtimeRequests (projection (:events @state))))
                                           :status "expired" :resolvedAt (clock state)
                                           :responseCapability {:type "not_resumable" :reason "The server restarted."})))
          (advance! push/debounce-ms)
          (is (= 1 (count (pushes-after server 1000))) "the restarted bridge does not push it"))))))

(deftest two-approvals-in-one-interval-are-two-pushes
  (with-push-server []
    (fn [server]
      (let [keys (phone-keys)
            state (:state *env*)]
        (subscribe! server keys "/sub/two")
        (live-run! state)
        (agent-says! state "pushing now")
        (Thread/sleep 300)
        (advance! push/debounce-ms)
        (await-pushes server 1)
        (approval-asked! state "req-one" "command" {:prompt "make one"})
        (approval-asked! state "req-two" "command" {:prompt "make two"})
        (stored! "req-two")
        (advance! push/debounce-ms)
        (let [pushes (rest (await-pushes server 3))
              payloads (map #(json/parse-string (decrypt keys (:body %)) true) pushes)]
          (is (= #{"req-one" "req-two"} (set (map :id payloads))) "within the chat's minute")
          (is (= 2 (count (set (map #(get-in % [:headers "topic"]) pushes)))) "each under a topic of its own")
          (is (every? #(not= "owner" (get-in % [:headers "topic"])) pushes)))
        (restart-pushing!)
        (advance! (* 5 push/interval-ms))
        (is (= 3 (count (pushes-after server 500))) "neither is pushed again")))))

(deftest a-closed-approval-offers-no-answer
  (let [state (:state *env*)
        phone (connect!)]
    (hello! phone 0)
    (live-run! state)
    (approval-asked! state "req-cmd" "command" {:prompt "make"})
    (let [card (await-frame phone (approval-of "req-cmd"))]
      (approved-in-t3! state "req-cmd" "accept")
      (await-frame phone (resolved-of "req-cmd"))
      (approval-asked! state "req-lost" "command" {:prompt "make lost"})
      (let [lost (await-frame phone (approval-of "req-lost"))]
        (emit! state "runtime-request.updated"
               (assoc (some #(when (= "req-lost" (:id %)) %) (:runtimeRequests (projection (:events @state))))
                      :status "cancelled" :resolvedAt (clock state)
                      :responseCapability {:type "not_resumable" :reason "The run was interrupted."}))
        (await-frame phone (resolved-of "req-lost"))
        (is (= [["req-lost" false []] ["req-cmd" false []]]
               (map (juxt :approval_id :answerable :choices) (:history (approvals! phone {}))))
            "the history offers no choices")
        (is (= [false false] (keep #(when (#{"req-cmd" "req-lost"} (:id %)) (:answerable %)) (:history (hello! phone 0))))
            "nor does the chat")
        (answer! phone lost "once")
        (is (= "approval_closed" (:code (await-frame phone (typed "error")))) "a stale tap after T3 gave up on it"))
      (answer! phone card "deny")
      (is (= "approval_closed" (:code (await-frame phone (typed "error"))))))
    (is (= [] (:decisions (t3-state))))
    (close! phone)))

(when (= *file* (System/getProperty "babashka.file"))
  (let [{:keys [fail error]} (run-tests 't3-dots-bridge.bridge-test)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
