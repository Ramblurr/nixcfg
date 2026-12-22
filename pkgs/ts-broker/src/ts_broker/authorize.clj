(ns ts-broker.authorize
  "The decision of the authorization socket of `connector-transport/1`:
  ts-egress names one Calendar operation, a member's link and calendar,
  and the broker answers with a bearer and the Google calendar ID for that
  one request, or a deny reason.

  [[authorize!]] checks the line, then the store at use time on a bounded
  worker pool, gets the bearer from [[ts-broker.coordinator/access-token!]],
  and rechecks the store on the writer before the caller chooses the final
  outcome and queues one sanitized audit row for it. A change that lands
  during the refresh answers `stale`. Every step waits only until the
  caller's deadline, and no allow leaves or is audited after it.

  Each authorization adds one audit row of kind `authorization` with the
  opaque references, decision and reason, or only decision and reason
  when the line was refused before it was read. Answers, audit rows and
  log lines never hold a refresh token, and only an allow holds the
  bearer and the Google calendar ID. Log lines name no request content."
  (:require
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
   [java.util.concurrent Callable CancellationException ExecutionException LinkedBlockingQueue Semaphore ThreadFactory ThreadPoolExecutor TimeUnit TimeoutException]))

(def ^:private max-line
  "Longest request line in bytes, without its newline."
  4096)

(def ^:private operation-access
  {"calendar.calendarList.list" "setup"
   "calendar.events.list"       "read"
   "calendar.events.get"        "read"
   "calendar.events.insert"     "edit"
   "calendar.events.patch"      "edit"})

(def ^:private request-keys
  #{"op" "operation" "access" "definition" "member" "accountId" "calendarId" "setup"})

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

(defn- detail
  "Returns the audit detail of `request` with `decision` and `reason`:
  opaque references only."
  [{:keys [operation definition-name member account-id calendar-id]} decision reason]
  {:operation  operation
   :definition definition-name
   :member     member
   :accountId  account-id
   :calendarId calendar-id
   :decision   decision
   :reason     reason})

(defmethod store/command :authorization/audit
  [tx {:keys [detail]}]
  (store/audit! tx {:kind "authorization" :detail detail})
  nil)

(defmethod store/command :authorization/recheck
  [tx {:keys [request registry clock ^Instant deadline]}]
  (if-not (.isBefore ^Instant (clock) deadline)
    {:reason "timeout"}
    (let [f (facts (:conn tx) request)]
      (if (reason f request (setup-refusal registry request))
        {:reason "stale"}
        {:resource (get-in f [:calendar :google-id])}))))

(defn- deny [reason]
  {"decision" "deny" "reason" reason})

(defn- audit!
  "Queues the audit row `detail` and does not wait for it."
  [store detail]
  (store/submit! store {:command :authorization/audit :detail detail})
  nil)

(defn- left
  "Returns the time left before `deadline`, a `Duration`, never negative."
  [{:keys [coordinator]} ^Instant deadline]
  (let [d (Duration/between ^Instant ((:clock coordinator)) deadline)]
    (if (.isNegative d) Duration/ZERO d)))

(defn- passed? [env deadline]
  (.isZero ^Duration (left env deadline)))

(defn- log-failure! [^Throwable e]
  (binding [*out* *err*]
    (println "authorize: store failed:" (.getSimpleName (class e)))))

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
                pool {:limit limit :slots (Semaphore. limit) :executor executor}]
            (.put check-pools k pool)
            pool)))))

(defn- acquire-slot! [^Semaphore slots env deadline]
  (let [acquire-ns (.toNanos ^Duration (left env deadline))]
    (and (pos? acquire-ns)
         (try
           (.tryAcquire slots acquire-ns TimeUnit/NANOSECONDS)
           (catch InterruptedException _
             (.interrupt (Thread/currentThread))
             false)))))

(defn- run-check
  [{:keys [store registry] :as env} request deadline cancelled?]
  (let [wait (left env deadline)]
    (if (or @cancelled? (.isInterrupted (Thread/currentThread)) (.isZero ^Duration wait))
      {:reason "timeout"}
      (try
        (store/read store wait
                    (fn [db]
                      (if (or @cancelled? (.isInterrupted (Thread/currentThread)) (passed? env deadline))
                        {:reason "timeout"}
                        {:reason (reason (facts db request) request (setup-refusal registry request))})))
        (catch InterruptedException _
          {:reason "timeout"})
        (catch Exception e
          (cond
            (= ::store/busy (:type (ex-data e))) {:reason "timeout"}
            (or @cancelled? (.isInterrupted (Thread/currentThread))) {:reason "timeout"}
            :else (do (log-failure! e) {:reason "unavailable"})))))))

(defn- await-check!
  [{:keys [^Semaphore slots ^ThreadPoolExecutor executor]} env request deadline]
  (let [state (atom :queued)
        cancelled? (atom false)
        release-queued! #(when (compare-and-set! state :queued :cancelled)
                           (.release slots))]
    (if (passed? env deadline)
      (do (release-queued!) "timeout")
      (let [task ^Callable (bound-fn []
                             (when (compare-and-set! state :queued :running)
                               (try
                                 (run-check env request deadline cancelled?)
                                 (finally
                                   (Thread/interrupted)
                                   (reset! state :done)
                                   (.release slots)))))
            fut (try
                  (.submit executor task)
                  (catch Throwable t
                    (release-queued!)
                    (throw t)))
            cancel! (fn []
                      (reset! cancelled? true)
                      (.cancel fut true)
                      (release-queued!))
            wait-ns (.toNanos ^Duration (left env deadline))]
        (if-not (pos? wait-ns)
          (do (cancel!) "timeout")
          (try
            (let [outcome (.get fut wait-ns TimeUnit/NANOSECONDS)]
              (if (passed? env deadline)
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
              (.interrupt (Thread/currentThread))
              "timeout")))))))

(defn- check
  "Returns the deny reason of `request` against the store on a reader, or
  nil. Runs on a bounded worker pool per store so stalled reads cannot
  spawn unbounded workers or exhaust every reader. Re-evaluates the time
  left on the worker and on acquiring the reader, and cancels on timeout."
  [{:keys [store definitions] :as env} {:keys [definition-id definition-name member] :as request} deadline]
  (cond
    (not (contains? definitions [definition-id definition-name member])) "definition"
    (passed? env deadline) "timeout"
    :else
    (let [{:keys [slots] :as pool} (check-pool store)]
      (if (acquire-slot! slots env deadline)
        (await-check! pool env request deadline)
        "timeout"))))

(defn- recheck!
  "Checks `request` again on the store writer, chooses the final outcome
  before `deadline`, queues one sanitized audit row for that exact
  outcome, and returns the allow for `bearer` or a deny: `stale` when the
  store changed, `timeout` when the writer does not answer before
  `deadline`, `unavailable` when the command fails."
  [{:keys [store registry coordinator] :as env} request bearer deadline]
  (let [respond (fn [decision reason resource]
                  (audit! store (detail request decision reason))
                  (if (= "allow" decision)
                    {"decision" "allow" "bearer" (oauth/reveal bearer) "resource" resource}
                    (deny reason)))]
    (if (passed? env deadline)
      (respond "deny" "timeout" nil)
      (let [p (store/submit! store {:command  :authorization/recheck
                                    :request  request
                                    :registry registry
                                    :clock    (:clock coordinator)
                                    :deadline deadline})
            wait (left env deadline)
            {:keys [result error] :as outcome} (if (.isZero ^Duration wait)
                                                 ::late
                                                 (deref p (.toMillis ^Duration wait) ::late))]
        (cond
          (= ::late outcome) (respond "deny" "timeout" nil)
          error (do (log-failure! error) (respond "deny" "unavailable" nil))
          (:reason result) (respond "deny" (:reason result) nil)
          (passed? env deadline) (respond "deny" "timeout" nil)
          :else (respond "allow" nil (:resource result)))))))

(defn refuse!
  "Returns the deny answer for a connection refused before its line is
  read, with `reason` `peer`, `busy`, `timeout` or `malformed`, and queues
  its audit row of decision and reason only."
  [{:keys [store]} reason]
  (audit! store {:decision "deny" :reason reason})
  (deny reason))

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
  Google account), `unavailable` or `timeout`. The recheck runs on the
  store writer without writing an audit row; the caller chooses the final
  outcome before the deadline and queues one sanitized audit row for it,
  so the answer and audit always agree and no allow leaves or is audited
  after the deadline."
  [{:keys [store coordinator] :as env} line ^Instant deadline]
  (if (passed? env deadline)
    (refuse! env "timeout")
    (if-let [request (parse line)]
      (let [denied (fn [reason]
                     (audit! store (detail request "deny" reason))
                     (deny reason))]
        (if-let [refused (check env request deadline)]
          (denied refused)
          (let [{:keys [bearer error]} (coordinator/access-token! coordinator {:member     (:member request)
                                                                                :account-id (:account-id request)
                                                                                :deadline   deadline})]
            (if error
              (denied error)
              (recheck! env request bearer deadline)))))
      (refuse! env "malformed"))))
