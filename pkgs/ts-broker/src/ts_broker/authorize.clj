(ns ts-broker.authorize
  "The decision of the authorization socket of `connector-transport/1`:
  ts-egress names one Calendar operation, a member's link and calendar,
  and the broker answers with a bearer and the Google calendar ID for that
  one request, or a deny reason.

  One request owner ([[open-request]]) chooses at most one immutable
  policy decision across early refusal ([[refuse-request!]]), deadline
  expiry before submission ([[expire-request!]]), and full authorization
  ([[authorize-request!]]). Before decision submission, expiry chooses
  `timeout`; after submission, expiry does not substitute a decision or
  emit a competing denial.

  A candidate allow runs one serialized final recheck on the store writer
  that checks expiry, full grants, and the exact acquired credential
  connection and generation, then inserts one immutable sanitized audit
  row with `:delivery` initially `\"unknown\"`. No bearer is released
  until positive outer SQLite commit confirmation. Local delivery is
  tracked separately on that same audit row through [[record-delivery!]]
  (`:not_started` only when proven no bytes were attempted,
  `:frame_written` only on a complete local write; pending updates stay
  unconfirmed until outer SQLite commit confirmation, and ambiguity or
  update failure leaves `\"unknown\"`). A policy decision is never
  rewritten.

  [[authorize!]] and [[refuse!]] wrap the same owner API for callers
  without a socket. Answers, audit rows and log lines never hold a refresh
  token, credential connection or generation, and only an allow holds the
  bearer and the Google calendar ID. Log lines name no request content."
  (:require
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [cheshire.factory :as factory]
   [ts-broker.connections :as connections]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.google :as google]
   [ts-broker.oauth :as oauth]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io StringReader]
   [java.nio.charset StandardCharsets]
   [java.time Duration Instant]
   [java.util WeakHashMap]
   [java.util.concurrent Callable CancellationException ExecutionException LinkedBlockingQueue Semaphore ThreadFactory ThreadPoolExecutor TimeUnit TimeoutException]
   [java.util.concurrent.locks Condition ReentrantLock]))

(def ^:private max-line
  "Longest request line in bytes, without its newline."
  4096)

(def ^:private default-max-pending-submissions
  "Default bound on concurrent pending authorization store commands per store."
  64)

(def ^:private operation-access
  {"calendar.calendarList.list" "setup"
   "calendar.events.list"       "read"
   "calendar.events.get"        "read"
   "calendar.events.insert"     "edit"
   "calendar.events.patch"      "edit"})

(def ^:private request-keys
  #{"op" "operation" "access" "definition" "member" "accountId" "calendarId" "setup"})

(def ^:private delivery-states
  {:not_started    "not_started"
   "not_started"   "not_started"
   :frame_written  "frame_written"
   "frame_written" "frame_written"})

(def ^:private strict-json
  (factory/make-json-factory (assoc factory/default-factory-options :strict-duplicate-detection true)))

(defn- matches? [re s]
  (boolean (and (string? s) (re-matches re s))))

(defn- json-object
  "Returns the one JSON object of `line` with string keys, or nil."
  [line]
  (try
    (binding [factory/*json-factory* strict-json]
      (let [[m & more] (doall (json/parsed-seq (StringReader. line)))]
        (when (and (map? m) (empty? more)) m)))
    (catch Exception _ nil)))

(defn- definition? [d]
  (and (map? d)
       (= #{"id" "name"} (set (keys d)))
       (matches? #"[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}" (d "id"))
       (matches? #"[a-z][a-z0-9-]{0,63}" (d "name"))))

(defn- parse
  "Returns the request of `line` as `{:operation :access :definition-id
  :definition-name :member :account-id :calendar-id :setup}`, or nil when
  the line is malformed. Only the setup operation names a setup ref, and
  only the others name a calendar."
  [line]
  (when (and (string? line) (<= (alength (.getBytes ^String line StandardCharsets/UTF_8)) max-line))
    (when-let [m (json-object line)]
      (let [access (operation-access (m "operation"))
            setup? (= "setup" access)]
        (when (and (= request-keys (set (keys m)))
                   (= "connector-authorize" (m "op"))
                   access
                   (= access (m "access"))
                   (definition? (m "definition"))
                   (matches? #"[a-z][a-z0-9-]{0,31}" (m "member"))
                   (google/id? "acct_" (m "accountId"))
                   (if setup?
                     (and (nil? (m "calendarId")) (matches? #"stp_[a-z2-7]{20,32}" (m "setup")))
                     (and (nil? (m "setup")) (google/id? "cal_" (m "calendarId")))))
          {:operation       (m "operation")
           :access          access
           :definition-id   (get-in m ["definition" "id"])
           :definition-name (get-in m ["definition" "name"])
           :member          (m "member")
           :account-id      (m "accountId")
           :calendar-id     (m "calendarId")
           :setup           (m "setup")})))))

(defn- reason
  "Returns why `request` is denied by the link `facts` from
  [[ts-broker.connections/authorization]], or nil to allow. Checks in the
  contract's order after the definition. `setup-refusal` is the setup
  session's refusal for a setup request."
  [facts {:keys [access]} setup-refusal]
  (let [{:keys [state ceiling credential selected calendar]} facts]
    (cond
      (nil? facts) "not_found"
      (or (= "reconnect_required" state) (not (:working credential))) "reconnect_required"
      (= "setup" access) setup-refusal
      (zero? selected) "forbidden"
      (nil? calendar) "not_found"
      (< (google/access-rank (google/effective-access (assoc calendar :ceiling ceiling :credential credential)))
         (google/access-rank access))
      "access")))

(defn- setup-refusal
  "Returns the refusal of the setup session in `registry` that `request`
  names, or nil for a request that is not setup."
  [registry {:keys [access member account-id definition-id] ref :setup}]
  (when (= "setup" access)
    (setup/authorize-setup registry {:member member :account-id account-id :definition-id definition-id :setup ref})))

(defn- facts [db {:keys [member account-id calendar-id]}]
  (connections/authorization db member account-id calendar-id))

(defn- credential-matches?
  [db {:keys [member account-id]} {:keys [connection generation] :as expected}]
  (and (some? connection)
       (some? generation)
       (= expected (connections/link-generation db member account-id))))

(defn- detail
  "Returns the sanitized audit detail of `request` with `decision`,
  `reason`, and initial local delivery `\"unknown\"`: opaque references only."
  [{:keys [operation definition-name member account-id calendar-id]} decision reason]
  {:operation  operation
   :definition definition-name
   :member     member
   :accountId  account-id
   :calendarId calendar-id
   :decision   decision
   :reason     reason
   :delivery   "unknown"})

(defn- refusal-detail
  "Returns the sanitized pre-attribution audit detail for `reason` with
  initial local delivery `\"unknown\"`."
  [reason]
  {:decision "deny"
   :reason   reason
   :delivery "unknown"})

(defn- deny [reason]
  {"decision" "deny" "reason" reason})

(defn- log-failure! [^Throwable e]
  (binding [*out* *err*]
    (println "authorize: store failed:" (.getSimpleName (class e)))))

(defn- log-delivery-failure! [^Throwable e]
  (binding [*out* *err*]
    (println "authorize: delivery update failed:" (.getSimpleName (class e)))))

(defn- log-overload! [kind]
  (binding [*out* *err*]
    (println "authorize: pending submission limit reached:" kind)))

(defn- log-once! [logged-atom log-fn ^Throwable e]
  (when (compare-and-set! logged-atom false true)
    (log-fn e)))

(defn- clock-remaining-ns
  [{:keys [coordinator]} ^Instant deadline]
  (let [clock (:clock coordinator)]
    (fn []
      (.toNanos (Duration/between ^Instant (clock) deadline)))))

(defn- make-budget
  "Returns a 0-arg function of remaining nanoseconds until `deadline`,
  capped by caller-supplied `remaining-ns` when present."
  [env ^Instant deadline remaining-ns]
  (let [clock-left (clock-remaining-ns env deadline)]
    (if remaining-ns
      (fn []
        (let [rem (long (remaining-ns))]
          (if (pos? rem)
            (min rem (long (clock-left)))
            rem)))
      clock-left)))

(defn- remaining-duration [budget]
  (let [ns (long (budget))]
    (if (pos? ns) (Duration/ofNanos ns) Duration/ZERO)))

(defn- expired? [budget]
  (not (pos? (long (budget)))))

(defn- effective-deadline
  [{:keys [coordinator]} ^Instant deadline budget]
  (let [now ^Instant ((:clock coordinator))
        capped (.plusNanos now (max 0 (long (budget))))]
    (if (.isBefore capped deadline) capped deadline)))

(defn- insert-policy-audit! [tx d audit-id-atom]
  (let [entry (peek (store/audit! tx {:kind "authorization" :detail d}))]
    (reset! audit-id-atom (:id entry))
    entry))

(defmethod store/command :authorization/record-deny
  [tx {:keys [detail audit-id-atom]}]
  (let [{:keys [id]} (insert-policy-audit! tx detail audit-id-atom)]
    {:decision "deny"
     :reason   (:reason detail)
     :audit-id id}))

(defmethod store/command :authorization/decide
  [tx {:keys [request credential registry budget audit-id-atom]}]
  (if (expired? budget)
    (let [{:keys [id]} (insert-policy-audit! tx (detail request "deny" "timeout") audit-id-atom)]
      {:decision "deny" :reason "timeout" :audit-id id})
    (let [check (try
                  (let [f (facts (:conn tx) request)]
                    (if (or (reason f request (setup-refusal registry request))
                            (not (credential-matches? (:conn tx) request credential)))
                      {:decision "deny" :reason "stale"}
                      {:decision "allow" :resource (get-in f [:calendar :google-id])}))
                  (catch Exception e
                    {:decision "deny" :reason "unavailable" :recheck-error e}))]
      (cond
        (= "deny" (:decision check))
        (let [{:keys [id]} (insert-policy-audit! tx (detail request "deny" (:reason check)) audit-id-atom)]
          (cond-> {:decision "deny" :reason (:reason check) :audit-id id}
            (:recheck-error check) (assoc :recheck-error (:recheck-error check))))

        (expired? budget)
        (let [{:keys [id]} (insert-policy-audit! tx (detail request "deny" "timeout") audit-id-atom)]
          {:decision "deny" :reason "timeout" :audit-id id})

        :else
        (let [{:keys [id]} (insert-policy-audit! tx (detail request "allow" nil) audit-id-atom)]
          {:decision "allow"
           :reason   nil
           :resource (:resource check)
           :audit-id id})))))

(defn- resolve-audit-id [decision-promise audit-id-atom]
  (if (realized? decision-promise)
    (let [outcome @decision-promise]
      (when-not (:error outcome)
        (get-in outcome [:result :audit-id])))
    @audit-id-atom))

(defmethod store/command :authorization/delivery
  [tx {:keys [decision-promise audit-id-atom delivery]}]
  (if-let [row-id (resolve-audit-id decision-promise audit-id-atom)]
    (let [{:keys [rows-changed]}
          (sq/execute! (:conn tx)
                       ["update audit
                         set detail = json_set(detail, '$.delivery', ?)
                         where id = ? and kind = 'authorization'
                           and json_extract(detail, '$.delivery') = 'unknown'"
                        delivery row-id])]
      (if (= 1 rows-changed)
        {:updated? true :delivery delivery :audit-id row-id}
        (let [current (:delivery (first (sq/query (:conn tx)
                                                  ["select json_extract(detail, '$.delivery') as delivery
                                                    from audit where id = ? and kind = 'authorization'"
                                                   row-id])))]
          {:updated? false :delivery (or current "unknown") :audit-id row-id})))
    {:updated? false :delivery "unknown" :error "unavailable"}))

(def ^:private check-pools (WeakHashMap.))

(defn- check-limit [store]
  (let [readers (or (:readers store) 4)]
    (max 1 (min 8 (if (> readers 1) (dec readers) 1)))))

(defn- daemon-factory []
  (let [n (atom 0)]
    (reify ThreadFactory
      (newThread [_ r]
        (doto (Thread. r (str "ts-broker-authorize-check-" (swap! n inc)))
          (.setDaemon true))))))

(defn- check-pool [store]
  (let [k (:pool store)]
    (locking check-pools
      (or (.get check-pools k)
          (let [limit (check-limit store)
                executor (doto (ThreadPoolExecutor. limit limit 2 TimeUnit/SECONDS
                                                    (LinkedBlockingQueue.) (daemon-factory))
                           (.allowCoreThreadTimeOut true))
                lock (ReentrantLock.)
                pool {:limit    limit
                      :slots    (Semaphore. limit)
                      :executor executor
                      :lock     lock
                      :drained  (.newCondition lock)
                      :active   (atom 0)}]
            (.put check-pools k pool)
            pool)))))

(defn- mark-check-active! [{:keys [^ReentrantLock lock active]}]
  (.lock lock)
  (try
    (swap! active inc)
    (finally
      (.unlock lock))))

(defn- release-check-slot! [{:keys [^Semaphore slots ^ReentrantLock lock ^Condition drained active]}]
  (.lock lock)
  (try
    (when (zero? (long (swap! active dec)))
      (.signalAll drained))
    (finally
      (.unlock lock)))
  (.release slots))

(defn ^:no-doc drain-checks!
  "Waits up to `timeout-ms` for in-flight authorization check-pool reads
  on `store` to finish. Returns `:drained`, `:timeout`, or `:interrupted`
  (restoring the interrupt flag)."
  [store timeout-ms]
  (if-let [{:keys [^ReentrantLock lock ^Condition drained active]}
           (locking check-pools (.get check-pools (:pool store)))]
    (let [deadline-ns (+ (System/nanoTime) (* (max 0 (long timeout-ms)) 1000000))]
      (.lock lock)
      (try
        (loop []
          (if (zero? (long @active))
            :drained
            (let [left-ns (- deadline-ns (System/nanoTime))]
              (if (pos? left-ns)
                (do (.awaitNanos drained left-ns)
                    (recur))
                :timeout))))
        (catch InterruptedException _
          (.interrupt (Thread/currentThread))
          :interrupted)
        (finally
          (.unlock lock))))
    :drained))

(def ^:private submission-pools (WeakHashMap.))

(defn- submission-pool [store limit]
  (let [k (:pool store)
        limit (max 1 (int (or limit default-max-pending-submissions)))]
    (locking submission-pools
      (let [by-limit (or (.get submission-pools k)
                         (let [m (atom {})]
                           (.put submission-pools k m)
                           m))]
        (or (get @by-limit limit)
            (get (swap! by-limit #(if (contains? % limit)
                                    %
                                    (assoc % limit {:limit         limit
                                                    :slots         (Semaphore. limit)
                                                    :delivery      (Semaphore. limit)
                                                    :busy          (Semaphore. limit)
                                                    :busy-delivery (Semaphore. limit)})))
                 limit))))))

(defn- resolve-max-pending [env opts]
  (or (:max-pending-submissions opts)
      (:max-pending-submissions env)
      default-max-pending-submissions))

(defn- pool-semaphore ^Semaphore [store max-pending pool-kind]
  (let [pool (submission-pool store max-pending)]
    (case pool-kind
      :policy        (:slots pool)
      :delivery      (:delivery pool)
      :busy          (:busy pool)
      :busy-delivery (:busy-delivery pool))))

(defn- submit-with-permit!
  "Submits `cmd` to `store` using an already-acquired permit on `slots`,
  settling and releasing the permit at most once on batch completion
  (including pre-dispatch transaction setup failures, savepoint
  rollbacks, and outer commit failures) or immediately when
  `store/submit!` throws."
  [store ^Semaphore slots cmd on-complete]
  (let [settled? (atom false)
        settle! (fn [outcome]
                  (when (compare-and-set! settled? false true)
                    (.release slots)
                    (when on-complete (on-complete outcome))))]
    (try
      (store/submit! store (assoc cmd :on-complete settle!))
      (catch Throwable t
        (settle! {:error t})
        (throw t)))))

(defn reserve-policy-submission!
  "Nonblockingly reserves one bounded policy submission permit on `env`'s
  store before admitting a connection, returning a single-use reservation
  token or nil when policy submission capacity is saturated.

  Pass the reservation to [[open-request]] under `:policy-reservation`,
  which atomically transfers sole ownership of the permit into the
  request owner's state. Once transferred, `(:release! res)` is a no-op
  and only the owner's single atomic claim transfers the permit to outer
  SQLite completion. Calling `(:release! res)` before transfer returns
  the permit once. Busy refusals and delivery updates never draw from
  this pool."
  ([env] (reserve-policy-submission! env nil))
  ([env opts]
   (let [^Semaphore slots (pool-semaphore (:store env) (resolve-max-pending env opts) :policy)]
     (when (.tryAcquire slots)
       (let [state (atom :reserved)]
         {:take!    #(when (compare-and-set! state :reserved :owned)
                       slots)
          :release! #(when (compare-and-set! state :reserved :released)
                       (.release slots)
                       true)})))))

(defn- submit-pool!
  [store max-pending pool-kind cmd on-complete]
  (let [^Semaphore slots (pool-semaphore store max-pending pool-kind)]
    (when (.tryAcquire slots)
      (submit-with-permit! store slots cmd on-complete))))

(defn- submit-bounded!
  "Submits `cmd` to `store` when under the pending submission limit,
  returning the store promise, or nil when overloaded.

  Settles the submission permit and runs `on-complete` at most once from
  batch completion (including pre-dispatch transaction setup failures,
  savepoint rollbacks, and outer commit failures), or immediately when
  `store/submit!` throws."
  [store max-pending cmd on-complete]
  (submit-pool! store max-pending :policy cmd on-complete))

(defn- owner-open? [owner]
  (= :open (:phase @(:state owner))))

(defn- acquire-slot! [^Semaphore slots budget]
  (let [acquire-ns (long (budget))]
    (if-not (pos? acquire-ns)
      :timeout
      (try
        (if (.tryAcquire slots acquire-ns TimeUnit/NANOSECONDS) :acquired :timeout)
        (catch InterruptedException _
          :interrupted)))))

(defn- run-check
  [{:keys [store registry]} owner request budget cancelled?]
  (let [wait (remaining-duration budget)]
    (if (or @cancelled? (not (owner-open? owner)) (.isInterrupted (Thread/currentThread)) (.isZero ^Duration wait))
      {:reason "timeout"}
      (try
        (store/read store wait
                    (fn [db]
                      (if (or @cancelled? (not (owner-open? owner)) (.isInterrupted (Thread/currentThread)) (expired? budget))
                        {:reason "timeout"}
                        {:reason (reason (facts db request) request (setup-refusal registry request))})))
        (catch InterruptedException _
          {:reason "timeout"})
        (catch Exception e
          (cond
            (= ::store/busy (:type (ex-data e))) {:reason "timeout"}
            (or @cancelled? (not (owner-open? owner)) (.isInterrupted (Thread/currentThread))) {:reason "timeout"}
            :else (do (log-failure! e) {:reason "unavailable"})))))))

(defn- await-check!
  [{:keys [^ThreadPoolExecutor executor] :as pool} env owner request budget]
  (let [state (atom :queued)
        cancelled? (atom false)
        release-queued! #(when (compare-and-set! state :queued :cancelled)
                           (release-check-slot! pool))]
    (if (or (expired? budget) (not (owner-open? owner)))
      (do (release-queued!) "timeout")
      (let [task ^Callable (bound-fn []
                             (when (compare-and-set! state :queued :running)
                               (try
                                 (Thread/interrupted)
                                 (run-check env owner request budget cancelled?)
                                 (finally
                                   (Thread/interrupted)
                                   (reset! state :done)
                                   (release-check-slot! pool)))))
            fut (try
                  (.submit executor task)
                  (catch Throwable t
                    (release-queued!)
                    (throw t)))
            cancel! (fn []
                      (reset! cancelled? true)
                      (.cancel fut true)
                      (release-queued!))
            wait-ns (long (budget))]
        (if-not (pos? wait-ns)
          (do (cancel!) "timeout")
          (try
            (let [outcome (.get fut wait-ns TimeUnit/NANOSECONDS)]
              (if (or (expired? budget) (not (owner-open? owner)))
                "timeout"
                (:reason outcome)))
            (catch TimeoutException _
              (cancel!)
              "timeout")
            (catch CancellationException _
              (release-queued!)
              "timeout")
            (catch ExecutionException e
              (release-queued!)
              (log-failure! (or (.getCause e) e))
              "unavailable")
            (catch InterruptedException _
              (cancel!)
              ::interrupted)))))))

(defn- check
  "Returns the deny reason of `request` against the store on a reader,
  `::interrupted` when the caller was interrupted, or nil. Runs on a
  bounded worker pool per store so stalled reads cannot spawn unbounded
  workers or exhaust every reader. Re-evaluates the time left on the
  worker and on acquiring the reader, and cancels on timeout."
  [{:keys [store definitions] :as env} owner {:keys [definition-id definition-name member] :as request} budget]
  (cond
    (not (owner-open? owner)) "timeout"
    (expired? budget) "timeout"
    (not (contains? definitions [definition-id definition-name member])) "definition"
    :else
    (let [{:keys [slots] :as pool} (check-pool store)]
      (case (acquire-slot! slots budget)
        :acquired (do (mark-check-active! pool)
                      (await-check! pool env owner request budget))
        :interrupted ::interrupted
        :timeout "timeout"))))

(defn- await-promise!
  [p budget]
  (loop []
    (let [ns (long (budget))]
      (if-not (pos? ns)
        (try
          (deref p 0 ::late)
          (catch InterruptedException _
            ::interrupted))
        (let [ms (max 1 (quot (+ ns 999999) 1000000))
              v (try
                  (deref p ms ::waiting)
                  (catch InterruptedException _
                    ::interrupted))]
          (cond
            (= ::interrupted v) ::interrupted
            (not= ::waiting v) v
            (expired? budget) ::late
            :else (recur)))))))

(defn- request-result [m]
  (merge {:decision   nil
          :reason     nil
          :answer     nil
          :audit-id   nil
          :persisted? nil
          :delivery   "unknown"}
         m))

(def ^:private already-decided
  (request-result {:status :already-decided}))

(defn- finalize-result
  "Applies interrupt preservation and expired-frame suppression
  consistently across every decision return path. When interrupted or
  expired, `:answer` is nil and `:status` is `:interrupted` or
  `:expired`."
  [budget interrupted? forced-expired? status m answer]
  (let [int? (or interrupted? (Thread/interrupted))
        exp? (or forced-expired? (expired? budget))]
    (when int?
      (.interrupt (Thread/currentThread)))
    (request-result
     (cond
       int? (assoc m :status :interrupted :answer nil)
       exp? (assoc m :status :expired :answer nil)
       :else (assoc m :status status :answer answer)))))

(defn- claim-decision!
  "Atomically claims the single decision submission slot on `owner` and
  transfers any reserved policy permit out of `owner`'s state to the
  claiming caller. Returns nil when another path already submitted a
  decision; otherwise returns `{:prior state-map :reservation
  slots-or-nil :expired? bool}` captured at ownership claim."
  [{:keys [budget state]}]
  (let [[before _] (swap-vals! state
                               (fn [s]
                                 (if (= :open (:phase s))
                                   (assoc s :phase :submitted :reservation nil)
                                   s)))]
    (when (= :open (:phase before))
      {:prior       before
       :reservation (:reservation before)
       :expired?    (expired? budget)})))

(defn- transition-pending-delivery! [state tok next-delivery]
  (swap! state #(if (= tok (get-in % [:delivery :token]))
                  (assoc % :delivery next-delivery)
                  %)))

(defn- confirmed-delivery-result [target confirmed]
  (if (= target confirmed)
    {:updated? false :delivery confirmed :already-recorded? true}
    {:updated? false :delivery confirmed :error "already_set"}))

(defn- settle-delivery-outcome! [state target tok pending-p logged? outcome]
  (if-let [err (:error outcome)]
    (do
      (log-once! logged? log-delivery-failure! err)
      (transition-pending-delivery! state tok {:status :unknown})
      (deliver pending-p {:updated? false :delivery "unknown" :error "unavailable"}))
    (let [{:keys [updated? delivery audit-id error] :as res} (:result outcome)]
      (cond
        updated?
        (do
          (transition-pending-delivery! state tok {:status :confirmed :delivery delivery :audit-id audit-id})
          (deliver pending-p res))

        (#{"not_started" "frame_written"} delivery)
        (do
          (transition-pending-delivery! state tok {:status :confirmed :delivery delivery :audit-id audit-id})
          (deliver pending-p (confirmed-delivery-result target delivery)))

        :else
        (do
          (transition-pending-delivery! state tok {:status :unknown})
          (deliver pending-p {:updated? false
                              :delivery "unknown"
                              :error    (or error "unavailable")}))))))

(defn- dispatch-delivery!
  [{:keys [env max-pending state]} decision-promise audit-id busy? target tok pending-p]
  (let [logged? (atom false)
        pool-kind (if busy? :busy-delivery :delivery)
        overload-kind (if busy? "busy-delivery" "delivery")
        on-complete #(settle-delivery-outcome! state target tok pending-p logged? %)
        dp (try
             (submit-pool! (:store env) max-pending pool-kind
                           {:command          :authorization/delivery
                            :decision-promise decision-promise
                            :audit-id-atom    audit-id
                            :delivery         target}
                           on-complete)
             (catch Throwable t
               (on-complete {:error t})
               ::submit-error))]
    (cond
      (= ::submit-error dp)
      {:updated? false :delivery "unknown" :error "unavailable"}

      (nil? dp)
      (do (log-overload! overload-kind)
          (transition-pending-delivery! state tok {:status :unknown})
          (deliver pending-p {:updated? false :delivery "unknown" :error "busy"})
          {:updated? false :delivery "unknown" :error "busy"})

      :else
      :dispatched)))

(defn- publish-submission!
  [{:keys [state] :as owner} submission]
  (let [dispatchable? (and (= :queued (:status submission))
                           (not @(:failed? submission)))
        [before _]
        (swap-vals! state
                    (fn [{:keys [delivery] :as s}]
                      (let [s (assoc s :submission submission)]
                        (if (= :deferred (:status delivery))
                          (if dispatchable?
                            (assoc-in s [:delivery :status] :pending)
                            (assoc s :delivery {:status :unknown}))
                          s))))
        deferred (:delivery before)]
    (when (= :deferred (:status deferred))
      (let [{:keys [target token promise]} deferred]
        (if dispatchable?
          (dispatch-delivery! owner (:promise submission) (:audit-id before) (boolean (:busy? submission)) target token promise)
          (deliver promise {:updated? false
                            :delivery "unknown"
                            :error    (if (= :overloaded (:status submission)) "busy" "unavailable")}))))))

(defn- submit-claimed!
  "Atomically claims `owner` (transferring any reserved policy permit
  exclusively to this submission) and submits `(build-fn prior expired?)`
  through the bounded store queue. `build-fn` returns `{:cmd cmd}` plus
  caller metadata. Returns `:already-decided`,
  `{:overloaded true :expired? bool ...}`,
  `{:submit-error true :expired? bool ...}`, or
  `{:promise p :expired? bool ...}`."
  [{:keys [env max-pending reserved?] :as owner} overload-kind build-fn]
  (if-let [{:keys [prior reservation expired?]} (claim-decision! owner)]
    (let [logged? (atom false)
          failed? (atom false)
          built (try
                  (build-fn prior expired?)
                  (catch Throwable t
                    (when reservation
                      (.release ^Semaphore reservation))
                    (publish-submission! owner {:status :error :error t})
                    (throw t)))
          on-complete (fn [outcome]
                        (if-let [err (:error outcome)]
                          (do (reset! failed? true)
                              (log-once! logged? log-failure! err))
                          (when-let [recheck-err (get-in outcome [:result :recheck-error])]
                            (log-once! logged? log-failure! recheck-err))))
          pool-kind (or (:pool-kind built) :policy)
          p (try
              (cond
                reservation
                (submit-with-permit! (:store env) reservation (:cmd built) on-complete)

                (= :policy pool-kind)
                (submit-bounded! (:store env) max-pending (:cmd built) on-complete)

                :else
                (submit-pool! (:store env) max-pending pool-kind (:cmd built) on-complete))
              (catch Exception e
                (publish-submission! owner {:status :error :error e})
                ::submit-error)
              (catch Throwable t
                (publish-submission! owner {:status :error :error t})
                (throw t)))]
      (cond
        (= ::submit-error p)
        (assoc built :submit-error true :expired? expired?)

        (nil? p)
        (do (log-overload! (or (:overload-kind built) overload-kind))
            (publish-submission! owner {:status :overloaded})
            (assoc built :overloaded true :expired? expired?))

        :else
        (do (publish-submission! owner {:status  :queued
                                        :promise p
                                        :failed? failed?
                                        :busy?   (and (not reserved?) (= :busy pool-kind))})
            (assoc built :promise p :expired? expired?))))
    :already-decided))

(defn- submit-deny-owner!
  "Claims `owner` and submits one immutable sanitized deny audit row.
  When the budget is already expired at ownership claim (or
  `force-timeout?` is true), selects `timeout` instead of `reason`."
  [{:keys [budget reserved?] :as owner} request reason {:keys [await? explicit-await? interrupted? force-timeout?]}]
  (let [sub (submit-claimed! owner "deny"
                             (fn [{:keys [audit-id] prior-req :request} claim-expired?]
                               (let [timeout? (or claim-expired? force-timeout? (= "timeout" reason))
                                     chosen (if timeout? "timeout" reason)
                                     req (or request prior-req)
                                     d (if req (detail req "deny" chosen) (refusal-detail chosen))
                                     busy-pool? (and (not reserved?) (= "busy" chosen))]
                                 {:cmd           {:command       :authorization/record-deny
                                                  :detail        d
                                                  :audit-id-atom audit-id}
                                  :reason        chosen
                                  :timeout?      timeout?
                                  :pool-kind     (if busy-pool? :busy :policy)
                                  :overload-kind (cond
                                                   busy-pool? "busy"
                                                   timeout?   "timeout"
                                                   :else      "deny")})))]
    (if (= :already-decided sub)
      (do (when interrupted? (.interrupt (Thread/currentThread)))
          already-decided)
      (let [{:keys [promise overloaded submit-error expired? timeout?] chosen :reason} sub
            base {:decision "deny" :reason chosen}
            thread-int? (or interrupted? (.isInterrupted (Thread/currentThread)))
            should-await? (if explicit-await?
                            (boolean await?)
                            (and (not= "busy" chosen) (not timeout?) (not thread-int?)))]
        (cond
          submit-error
          (finalize-result budget interrupted? (or expired? timeout?) :decided
                           (assoc base :persisted? false :error "unavailable")
                           (deny chosen))

          overloaded
          (finalize-result budget interrupted? (or expired? timeout?) :decided
                           (assoc base :persisted? false :error "busy")
                           (deny chosen))

          (not should-await?)
          (finalize-result budget interrupted? (or expired? timeout?) :decided
                           (assoc base :persisted? :pending)
                           (deny chosen))

          :else
          (let [o (await-promise! promise budget)]
            (cond
              (= ::interrupted o)
              (finalize-result budget true false :interrupted
                               (assoc base :persisted? :pending)
                               nil)

              (= ::late o)
              (finalize-result budget interrupted? true :expired
                               (assoc base :persisted? :pending)
                               nil)

              (:error o)
              (finalize-result budget interrupted? (or expired? timeout?) :decided
                               (assoc base :persisted? false :error "unavailable")
                               (deny chosen))

              :else
              (finalize-result budget interrupted? (or expired? timeout?) :decided
                               (assoc base :audit-id (get-in o [:result :audit-id]) :persisted? true)
                               (deny chosen)))))))))

(defn- decide-and-await!
  "Claims `owner`, submits one serialized `:authorization/decide` command
  (or `deny`/`timeout` if already expired or interrupted at ownership
  claim), and waits for positive outer SQLite commit before releasing
  any bearer."
  [{:keys [env budget] :as owner} request bearer credential]
  (let [sub (submit-claimed! owner "decide"
                             (fn [{:keys [audit-id]} claim-expired?]
                               (let [int? (.isInterrupted (Thread/currentThread))]
                                 (if (or claim-expired? int?)
                                   {:cmd           {:command       :authorization/record-deny
                                                    :detail        (detail request "deny" "timeout")
                                                    :audit-id-atom audit-id}
                                    :claimed-deny? true
                                    :interrupted?  int?
                                    :overload-kind "timeout"}
                                   {:cmd {:command       :authorization/decide
                                          :request       request
                                          :credential    credential
                                          :registry      (:registry env)
                                          :budget        budget
                                          :audit-id-atom audit-id}}))))]
    (cond
      (= :already-decided sub)
      already-decided

      (:claimed-deny? sub)
      (let [{:keys [overloaded submit-error expired? interrupted?]} sub]
        (finalize-result budget interrupted? (or expired? (not interrupted?)) :expired
                         (cond-> {:decision   "deny"
                                  :reason     "timeout"
                                  :persisted? (if (or overloaded submit-error) false :pending)}
                           submit-error (assoc :error "unavailable")
                           overloaded   (assoc :error "busy"))
                         nil))

      (:submit-error sub)
      (finalize-result budget false (:expired? sub) :persistence-failed
                       {:decision "deny" :reason "unavailable" :persisted? false :error "unavailable"}
                       (deny "unavailable"))

      (:overloaded sub)
      (finalize-result budget false (:expired? sub) :overloaded
                       {:decision "deny" :reason "busy" :persisted? false :error "busy"}
                       (deny "busy"))

      :else
      (let [{:keys [promise]} sub
            o (await-promise! promise budget)]
        (cond
          (= ::interrupted o)
          (finalize-result budget true false :interrupted
                           {:reason "timeout" :persisted? :pending}
                           nil)

          (= ::late o)
          (finalize-result budget false true :expired
                           {:reason "timeout" :persisted? :pending}
                           nil)

          (:error o)
          (finalize-result budget false false :persistence-failed
                           {:decision "deny" :reason "unavailable" :persisted? false :error "unavailable"}
                           (deny "unavailable"))

          :else
          (let [{:keys [decision reason resource audit-id]} (:result o)
                base {:decision decision :reason reason :audit-id audit-id :persisted? true}
                answer (if (= "allow" decision)
                         {"decision" "allow"
                          "bearer"   (oauth/reveal bearer)
                          "resource" resource}
                         (deny reason))]
            (finalize-result budget false false :decided base answer)))))))

(defn open-request
  "Creates the single decision owner for one authorization connection or
  request.

  Pass the returned owner to [[refuse-request!]], [[expire-request!]],
  [[shutdown-request!]], [[authorize-request!]] and [[record-delivery!]].
  At most one path wins decision submission and inserts one immutable
  sanitized audit row with `:delivery` initially `\"unknown\"`.

  `opts` may hold:

  | key                        | description |
  |----------------------------|-------------|
  | `:remaining-ns`            | 0-arg monotonic budget function returning remaining nanoseconds, capped by `coordinator`'s clock until `deadline` |
  | `:max-pending-submissions` | Positive bound on concurrent pending authorization store submissions for this store (default 64) |
  | `:policy-reservation`      | Optional pre-admission reservation from [[reserve-policy-submission!]]; ownership transfers into the owner's state at open |"
  ([env deadline]
   (open-request env deadline nil))
  ([env ^Instant deadline {:keys [remaining-ns policy-reservation] :as opts}]
   (let [reserved-slots (when policy-reservation
                          (or (when-let [take! (:take! policy-reservation)]
                                (take!))
                              (throw (ex-info "authorize: policy reservation already taken or released"
                                              {:type ::invalid-reservation}))))]
     {:env         env
      :deadline    deadline
      :budget      (if deadline
                     (make-budget env deadline remaining-ns)
                     (or remaining-ns (constantly Long/MAX_VALUE)))
      :max-pending (resolve-max-pending env opts)
      :reserved?   (some? reserved-slots)
      :state       (atom {:phase       :open
                          :reservation reserved-slots
                          :request     nil
                          :submission  nil
                          :audit-id    (atom nil)
                          :delivery    {:status :unknown}})})))

(defn refuse-request!
  "Records an early pre-attribution refusal (`peer`, `busy`, `timeout` or
  `malformed`) through `owner`.

  Submits one immutable sanitized audit row with decision, reason and
  `:delivery` `\"unknown\"`. Does nothing when `owner` already submitted
  a decision. When the budget is already expired at ownership claim,
  selects `timeout` instead of `reason` and returns `:status :expired`
  with `:answer nil` so no new write starts after observed expiry. By
  default `busy`, `timeout`, interrupted, and already-expired refusals do
  not block waiting for the store writer; pass `{:await? true}` or
  `{:await? false}` to override."
  ([owner reason]
   (refuse-request! owner reason nil))
  ([owner reason {:keys [await?] :as opts}]
   (submit-deny-owner! owner nil reason
                       {:await?          await?
                        :explicit-await? (contains? opts :await?)})))

(defn- submit-nonblocking-deny!
  [owner fallback-reason force-timeout?]
  (let [sub (submit-claimed! owner fallback-reason
                             (fn [{:keys [request audit-id]} claim-expired?]
                               (let [chosen (if (or force-timeout? claim-expired?) "timeout" fallback-reason)]
                                 {:cmd           {:command       :authorization/record-deny
                                                  :detail        (if request (detail request "deny" chosen) (refusal-detail chosen))
                                                  :audit-id-atom audit-id}
                                  :reason        chosen
                                  :overload-kind chosen})))]
    (cond
      (= :already-decided sub)
      {:won? false :status :already-submitted}

      (:submit-error sub)
      (request-result {:won? true :status :persistence-failed :decision "deny" :reason (:reason sub)
                       :persisted? false :error "unavailable"})

      (:overloaded sub)
      (request-result {:won? true :status :overloaded :decision "deny" :reason (:reason sub)
                       :persisted? false :error "busy"})

      :else
      (request-result {:won? true :status :decided :decision "deny" :reason (:reason sub)
                       :persisted? :pending}))))

(defn expire-request!
  "Handles monotonic deadline expiry on `owner`.

  Before decision submission, atomically claims `owner`, submits one
  immutable `deny`/`timeout` audit row (attributed when the request line
  was already parsed, else unattributed), and returns `{:won? true ...}`
  with `:answer nil` so no new write starts after observed expiry.

  After decision submission, does nothing and returns
  `{:won? false :status :already-submitted}`: never rewrites policy and
  never submits a competing denial."
  [owner]
  (submit-nonblocking-deny! owner "timeout" true))

(defn shutdown-request!
  "Handles listener shutdown or terminal connection close before a
  decision on `owner`.

  Before decision submission, atomically claims `owner`, submits one
  immutable `deny`/`unavailable` audit row (or `deny`/`timeout` when the
  budget had already elapsed at claim; attributed when the request line
  was already parsed, else unattributed) without waiting on SQLite, and
  returns `{:won? true ...}` with `:answer nil` so no frame is written.

  After decision submission, does nothing and returns
  `{:won? false :status :already-submitted}`: never rewrites policy and
  never submits a competing denial."
  [owner]
  (submit-nonblocking-deny! owner "unavailable" false))

(defn authorize-request!
  "Authorizes request `line`, a string without its newline, through
  `owner`.

  Returns a map with `:status` (`:decided`, `:expired`, `:interrupted`,
  `:persistence-failed`, `:overloaded`, or `:already-decided`),
  `:decision`, `:reason`, `:answer` (JSON-ready answer map, or nil when no
  frame may be written), `:audit-id`, `:persisted?`, and `:delivery`.

  An allow answer carries `:bearer` and `:resource` only after positive
  outer SQLite commit confirmation and while the budget remains open.
  Expiry before ownership claim selects `timeout` once; expiry or
  interruption after submission never rewrites policy, never submits a
  competing denial, and always suppresses `:answer`."
  [{:keys [env deadline budget state] :as owner} line]
  (let [pre-interrupted? (Thread/interrupted)
        restore! #(when % (.interrupt (Thread/currentThread)))]
    (cond
      (not (owner-open? owner))
      (do (restore! pre-interrupted?)
          already-decided)

      (expired? budget)
      (let [res (submit-deny-owner! owner nil "timeout"
                                    {:await? false :explicit-await? true :force-timeout? true})]
        (restore! pre-interrupted?)
        res)

      pre-interrupted?
      (submit-deny-owner! owner nil "timeout"
                          {:await? false :explicit-await? true :interrupted? true :force-timeout? true})

      :else
      (if-let [request (parse line)]
        (let [[before _] (swap-vals! state #(if (= :open (:phase %)) (assoc % :request request) %))
              deny! (fn [r interrupted?]
                      (submit-deny-owner! owner request r
                                          {:interrupted?   interrupted?
                                           :force-timeout? (or interrupted? (= "timeout" r))}))]
          (if (not= :open (:phase before))
            already-decided
            (let [refused (check env owner request budget)]
              (cond
                (= ::interrupted refused) (deny! "timeout" true)
                (not (owner-open? owner)) already-decided
                refused (deny! refused false)
                :else
                (let [{:keys [bearer connection generation error interrupted?]}
                      (try
                        (coordinator/acquire-access-token! (:coordinator env)
                                                           {:member     (:member request)
                                                            :account-id (:account-id request)
                                                            :deadline   (effective-deadline env deadline budget)})
                        (catch InterruptedException _
                          {:error "timeout" :interrupted? true}))]
                  (cond
                    (not (owner-open? owner)) (do (restore! interrupted?) already-decided)
                    error (deny! error interrupted?)
                    (Thread/interrupted) (deny! "timeout" true)
                    :else (decide-and-await! owner request bearer {:connection connection :generation generation})))))))
        (refuse-request! owner "malformed")))))

(defn- remaining-ms-until [deadline-ns]
  (let [ns (- (long deadline-ns) (System/nanoTime))]
    (if (pos? ns) (quot (+ ns 999999) 1000000) 0)))

(defn- await-delivery-promise! [p wait-ms]
  (try
    (deref p (max 0 (long wait-ms)) ::late)
    (catch InterruptedException _
      (.interrupt (Thread/currentThread))
      ::interrupted)))

(defn record-delivery!
  "Records local delivery state on the same audit row chosen by `owner`.

  `delivery` must be `:not_started` (only when proven no bytes were
  attempted) or `:frame_written` (only after a complete local write). Any
  other value leaves `\"unknown\"`. Never modifies policy fields.

  Pending vs confirmed contract:

  - With `{:await? false}` (or when awaiting times out or is interrupted),
    never blocks on decision submission or SQLite, spawns no worker, keeps
    at most one update in flight, and returns
    `{:updated? false :delivery \"unknown\" :pending? true}`. If called
    while decision submission is still publishing, hands off to the
    submitting thread to dispatch the delivery command once queued. While
    deferred or pending, follow-up async calls also see
    `{:updated? false :delivery \"unknown\" :pending? true}`, never
    `:already-recorded? true` or `:error \"already_set\"`.
  - Batch completion settles the owner's delivery state directly from the
    outer SQLite commit outcome even with no waiter. Only a committed
    update marks delivery confirmed; subsequent calls then see
    `{:updated? false :delivery <state> :already-recorded? true}` for the
    same state or `{:updated? false :delivery <state> :error \"already_set\"}`
    for a conflicting state.
  - Pre-dispatch SQLite failure, savepoint rollback, outer commit failure,
    or a rolled-back policy decision logs a sanitized error once, reverts
    pending state to `\"unknown\"`, and yields
    `{:updated? false :delivery \"unknown\" :error \"unavailable\"}` (or
    `\"busy\"` under submission overload).
  - A synchronous call (`:await? true`, default when not interrupted)
    joining an already-pending update waits up to `:await-ms` (default
    2000) for that update to confirm or fail before answering."
  ([owner delivery]
   (record-delivery! owner delivery nil))
  ([{:keys [state] :as owner} delivery {:keys [await? await-ms] :or {await-ms 2000} :as opts}]
   (if-let [target (delivery-states delivery)]
     (let [should-await? (if (contains? opts :await?)
                           (boolean await?)
                           (not (.isInterrupted (Thread/currentThread))))
           deadline-ns (+ (System/nanoTime) (* (max 0 (long await-ms)) 1000000))]
       (loop [retried? false]
         (let [tok (Object.)
               pending-p (promise)
               [before after]
               (swap-vals! state
                           (fn [{:keys [phase submission delivery] :as s}]
                             (if (and (= :submitted phase) (= :unknown (:status delivery)))
                               (cond
                                 (nil? submission)
                                 (assoc s :delivery {:status  :deferred
                                                     :target  target
                                                     :token   tok
                                                     :promise pending-p})

                                 (and (= :queued (:status submission))
                                      (not @(:failed? submission)))
                                 (assoc s :delivery {:status  :pending
                                                     :target  target
                                                     :token   tok
                                                     :promise pending-p})

                                 :else s)
                               s)))
               {:keys [phase submission audit-id]} before
               prev (:delivery before)
               next-status (get-in after [:delivery :status])]
           (cond
             (not= :submitted phase)
             {:updated? false :delivery "unknown" :error "not_decided"}

             (= :confirmed (:status prev))
             (confirmed-delivery-result target (:delivery prev))

             (#{:pending :deferred} (:status prev))
             (if-not should-await?
               {:updated? false :delivery "unknown" :pending? true}
               (let [settled (await-delivery-promise! (:promise prev) (remaining-ms-until deadline-ns))]
                 (cond
                   (or (= ::late settled) (= ::interrupted settled))
                   {:updated? false :delivery "unknown" :pending? true}

                   (or (:updated? settled) (#{"not_started" "frame_written"} (:delivery settled)))
                   (confirmed-delivery-result target (:delivery settled))

                   (and (not= target (:target prev)) (not retried?)
                        (pos? (remaining-ms-until deadline-ns)))
                   (recur true)

                   :else
                   {:updated? false :delivery "unknown" :error (or (:error settled) "unavailable")})))

             (= :deferred next-status)
             (if-not should-await?
               {:updated? false :delivery "unknown" :pending? true}
               (let [settled (await-delivery-promise! pending-p (remaining-ms-until deadline-ns))]
                 (if (or (= ::late settled) (= ::interrupted settled))
                   {:updated? false :delivery "unknown" :pending? true}
                   settled)))

             (= :pending next-status)
             (let [dispatched (dispatch-delivery! owner (:promise submission) audit-id (boolean (:busy? submission)) target tok pending-p)]
               (cond
                 (not= :dispatched dispatched)
                 dispatched

                 should-await?
                 (let [settled (await-delivery-promise! pending-p (remaining-ms-until deadline-ns))]
                   (if (or (= ::late settled) (= ::interrupted settled))
                     {:updated? false :delivery "unknown" :pending? true}
                     settled))

                 :else
                 {:updated? false :delivery "unknown" :pending? true}))

             (= :overloaded (:status submission))
             {:updated? false :delivery "unknown" :error "busy"}

             :else
             {:updated? false :delivery "unknown" :error "unavailable"}))))
     {:updated? false :delivery "unknown"})))

(defn refuse!
  "Returns the deny answer for a connection refused before its line is
  read, with `reason` `peer`, `busy`, `timeout` or `malformed`, and queues
  its immutable sanitized audit row of decision, reason and initial
  delivery `\"unknown\"`."
  [env reason]
  (let [owner (open-request env nil)]
    (or (:answer (refuse-request! owner reason {:await? false}))
        (deny reason))))

(defn authorize!
  "Returns the answer to request `line`, a string without its newline,
  from the ts-egress peer: `{\"decision\" \"allow\" \"bearer\" b
  \"resource\" r}` or `{\"decision\" \"deny\" \"reason\" r}`. `r` of an
  allow is the Google calendar ID, or nil on setup. Never log the answer.

  `deadline` is the `Instant` the answer is due, 2 s after accept. A line
  read at or after it answers `timeout`. Every store wait, the refresh
  and the recheck end by it.

  `env` holds:

  | key            | description |
  |----------------|-------------|
  | `:store`       | The store of member links |
  | `:coordinator` | The [[ts-broker.coordinator/coordinator]]; its clock is the deadline's clock |
  | `:registry`    | The [[ts-broker.setup/registry]] of setup sessions |
  | `:definitions` | Set of `[id name member]` from [[ts-broker.http/parse-members]] |

  The checks run in the contract's order: `malformed`, `definition`,
  `not_found`, `reconnect_required`, then `setup` or `setup_expired` on
  setup, else `forbidden`, `not_found` and `access`. Token failures answer
  `reconnect_required` (invalid grant, which marks every link of the
  Google account), `unavailable` or `timeout`. The final recheck runs once
  on the store writer, checks expiry, full grants and the exact acquired
  credential connection and generation, and inserts one immutable
  sanitized audit row with `:delivery` initially `\"unknown\"`. No bearer
  is returned until positive outer commit confirmation; if the deadline
  passes or the caller is interrupted after submission, no bearer is
  returned, local delivery is recorded as `not_started`, and the committed
  policy decision is never rewritten."
  [env line ^Instant deadline]
  (let [owner (open-request env deadline)
        {:keys [answer status]} (authorize-request! owner line)]
    (or answer
        (do (when (#{:expired :interrupted} status)
              (record-delivery! owner :not_started {:await? false}))
            (deny "timeout")))))
