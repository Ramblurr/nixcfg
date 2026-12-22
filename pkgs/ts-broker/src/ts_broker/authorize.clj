(ns ts-broker.authorize
  "The decision of the authorization socket of `connector-transport/1`:
  ts-egress names one Calendar operation, a member's link and calendar,
  and the broker answers with a bearer and the Google calendar ID for that
  one request, or a deny reason.

  [[authorize!]] checks the line, then the store at use time on a bounded
  worker pool, gets the bearer from [[ts-broker.coordinator/access-token!]],
  rechecks the store on the writer while committing a safe `deny`/`timeout`
  audit reservation, and durably updates that same audit row to `allow`
  before issuing the bearer. A change that lands during the refresh answers
  `stale`, and an audit insert, update or commit failure fails closed with
  `unavailable` without issuing a bearer. Every step waits only until the
  caller's deadline, and a late or declined allow reverts the same audit
  row back to `deny`/`timeout`. [[authorize-handoff!]] exposes a narrow
  final decision handoff for socket listeners with their own monotonic
  budget.

  Each authorization adds one audit row of kind `authorization` with the
  opaque references, decision and reason, or only decision and reason
  when the line was refused before it was read. Answers, audit rows and
  log lines never hold a refresh token, and only an allow holds the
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

(defn- credential-matches?
  [db {:keys [member account-id]} {:keys [connection generation] :as expected}]
  (and (some? connection)
       (some? generation)
       (= expected (connections/link-generation db member account-id))))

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
      (fn [] (min (long (remaining-ns)) (long (clock-left))))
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

(defn- insert-reservation!
  [tx detail]
  (let [at ((:clock tx))
        {:keys [last-insert-rowid]}
        (sq/execute! (:conn tx)
                     ["insert into audit (at, kind, identity, actor, credential, detail)
                       values (?, ?, ?, ?, ?, ?)"
                      (str at) "authorization" nil nil nil (json/generate-string detail)])]
    {:id last-insert-rowid :at at :kind "authorization" :detail detail}))

(defn- update-audit-detail! [tx row-id detail]
  (sq/execute! (:conn tx)
               ["update audit set detail = ? where id = ?"
                (json/generate-string detail) row-id]))

(defn- emit-audit! [tx entry]
  (vswap! (:audits tx) conj entry)
  nil)

(defn- update-or-fallback!
  [tx entry target-detail]
  (sq/execute! (:conn tx) "savepoint authorize_finalize_deny")
  (let [committed (try
                    (update-audit-detail! tx (:id entry) target-detail)
                    (sq/execute! (:conn tx) "release authorize_finalize_deny")
                    (assoc entry :detail target-detail)
                    (catch Throwable _
                      (sq/execute! (:conn tx) "rollback to authorize_finalize_deny")
                      (sq/execute! (:conn tx) "release authorize_finalize_deny")
                      entry))]
    (emit-audit! tx committed)))

(defmethod store/command :authorization/audit
  [tx {:keys [detail]}]
  (store/audit! tx {:kind "authorization" :detail detail})
  nil)

(defmethod store/command :authorization/reserve
  [tx {:keys [request credential registry budget handoff]}]
  (let [timeout-detail (detail request "deny" "timeout")
        check-result (if (or (expired? budget) (not= :open (:state @handoff)))
                       {:reason "timeout"}
                       (try
                         (let [f (facts (:conn tx) request)]
                           (cond
                             (or (reason f request (setup-refusal registry request))
                                 (not (credential-matches? (:conn tx) request credential)))
                             {:reason "stale"}

                             (or (expired? budget) (not= :open (:state @handoff)))
                             {:reason "timeout"}

                             :else {}))
                         (catch Exception e
                           {:recheck-error e :reason "unavailable"})))
        entry (insert-reservation! tx timeout-detail)]
    (swap! handoff assoc :reserved entry)
    (assoc check-result :entry entry)))

(defmethod store/command :authorization/finalize-allow
  [tx {:keys [entry request credential registry allow-detail budget handoff]}]
  (if (or (expired? budget) (not= :open (:state @handoff)))
    {:skipped true}
    (let [f (facts (:conn tx) request)]
      (cond
        (or (reason f request (setup-refusal registry request))
            (not (credential-matches? (:conn tx) request credential)))
        {:stale true}

        (or (expired? budget) (not= :open (:state @handoff)))
        {:skipped true}

        :else
        (do
          (update-audit-detail! tx (:id entry) allow-detail)
          (swap! handoff assoc :allow-updated? true)
          {:updated  true
           :resource (get-in f [:calendar :google-id])
           :entry    (assoc entry :detail allow-detail)})))))

(defmethod store/command :authorization/emit
  [tx {:keys [entry]}]
  (emit-audit! tx entry))

(defmethod store/command :authorization/finish-timeout
  [tx {:keys [pending handoff]}]
  (let [entry (if (realized? pending)
                (get-in @pending [:result :entry])
                (:reserved @handoff))]
    (when entry
      (emit-audit! tx entry))))

(defmethod store/command :authorization/finalize-deny
  [tx {:keys [entry deny-detail]}]
  (update-or-fallback! tx entry deny-detail))

(defmethod store/command :authorization/revert-allow
  [tx {:keys [pending entry revert-detail handoff]}]
  (if (and (:allow-updated? @handoff)
           (not (and (realized? pending) (:error @pending))))
    (do (update-audit-detail! tx (:id entry) revert-detail)
        (emit-audit! tx (assoc entry :detail revert-detail)))
    (emit-audit! tx entry)))

(defn- deny [reason]
  {"decision" "deny" "reason" reason})

(defn- audit!
  "Queues the audit row `detail` and does not wait for it."
  [store detail]
  (store/submit! store {:command :authorization/audit :detail detail})
  nil)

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

(defn- acquire-slot! [^Semaphore slots budget]
  (let [acquire-ns (long (budget))]
    (if-not (pos? acquire-ns)
      :timeout
      (try
        (if (.tryAcquire slots acquire-ns TimeUnit/NANOSECONDS) :acquired :timeout)
        (catch InterruptedException _
          :interrupted)))))

(defn- run-check
  [{:keys [store registry]} request budget cancelled?]
  (let [wait (remaining-duration budget)]
    (if (or @cancelled? (.isInterrupted (Thread/currentThread)) (.isZero ^Duration wait))
      {:reason "timeout"}
      (try
        (store/read store wait
                    (fn [db]
                      (if (or @cancelled? (.isInterrupted (Thread/currentThread)) (expired? budget))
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
  [{:keys [^Semaphore slots ^ThreadPoolExecutor executor]} env request budget]
  (let [state (atom :queued)
        cancelled? (atom false)
        release-queued! #(when (compare-and-set! state :queued :cancelled)
                           (.release slots))]
    (if (expired? budget)
      (do (release-queued!) "timeout")
      (let [task ^Callable (bound-fn []
                             (when (compare-and-set! state :queued :running)
                               (try
                                 (Thread/interrupted)
                                 (run-check env request budget cancelled?)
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
            wait-ns (long (budget))]
        (if-not (pos? wait-ns)
          (do (cancel!) "timeout")
          (try
            (let [outcome (.get fut wait-ns TimeUnit/NANOSECONDS)]
              (if (expired? budget)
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
  [{:keys [store definitions] :as env} {:keys [definition-id definition-name member] :as request} budget]
  (cond
    (not (contains? definitions [definition-id definition-name member])) "definition"
    (expired? budget) "timeout"
    :else
    (let [{:keys [slots] :as pool} (check-pool store)]
      (case (acquire-slot! slots budget)
        :acquired (await-check! pool env request budget)
        :interrupted ::interrupted
        :timeout "timeout"))))

(defn- await-promise!
  [p budget]
  (let [ms (quot (long (budget)) 1000000)]
    (try
      (if (pos? ms)
        (deref p ms ::late)
        (deref p 0 ::late))
      (catch InterruptedException _
        ::interrupted))))

(defn- finalize-allow!
  [{:keys [store registry]} request bearer credential entry budget handoff commit-allow?]
  (let [allow-detail (detail request "allow" nil)
        p2 (store/submit! store {:command      :authorization/finalize-allow
                                 :entry        entry
                                 :request      request
                                 :credential   credential
                                 :registry     registry
                                 :allow-detail allow-detail
                                 :budget       budget
                                 :handoff      handoff})
        o2 (await-promise! p2 budget)
        revert! (fn [r]
                  (swap! handoff assoc :state :aborted)
                  (store/submit! store {:command       :authorization/revert-allow
                                        :pending       p2
                                        :entry         entry
                                        :revert-detail (detail request "deny" r)
                                        :handoff       handoff})
                  (deny r))]
    (cond
      (= ::interrupted o2)
      (let [ans (revert! "timeout")]
        (.interrupt (Thread/currentThread))
        ans)

      (= ::late o2)
      (revert! "timeout")

      (:error o2)
      (do (log-failure! (:error o2))
          (swap! handoff assoc :state :aborted)
          (store/submit! store {:command     :authorization/finalize-deny
                                :entry       entry
                                :deny-detail (detail request "deny" "unavailable")})
          (deny "unavailable"))

      (get-in o2 [:result :stale])
      (do (swap! handoff assoc :state :denied)
          (store/submit! store {:command     :authorization/finalize-deny
                                :entry       entry
                                :deny-detail (detail request "deny" "stale")})
          (deny "stale"))

      (get-in o2 [:result :skipped])
      (do (swap! handoff assoc :state :aborted)
          (store/submit! store {:command :authorization/emit :entry entry})
          (deny "timeout"))

      (expired? budget)
      (revert! "timeout")

      (Thread/interrupted)
      (let [ans (revert! "timeout")]
        (.interrupt (Thread/currentThread))
        ans)

      :else
      (let [allow-entry (get-in o2 [:result :entry])
            allow-answer {"decision" "allow" "bearer" (oauth/reveal bearer) "resource" (get-in o2 [:result :resource])}
            accepted (if commit-allow?
                       (try
                         (if (commit-allow? allow-answer) :allow :timeout)
                         (catch InterruptedException _ :interrupted)
                         (catch Throwable e
                           (log-failure! e)
                           :unavailable))
                       :allow)]
        (case accepted
          :allow
          (do (swap! handoff assoc :state :allowed)
              (store/submit! store {:command :authorization/emit :entry allow-entry})
              allow-answer)

          :timeout
          (revert! "timeout")

          :interrupted
          (let [ans (revert! "timeout")]
            (.interrupt (Thread/currentThread))
            ans)

          :unavailable
          (revert! "unavailable"))))))

(defn- recheck!
  "Checks `request` again on the store writer while committing a safe
  `deny`/`timeout` audit reservation row, then finalizes that same row
  with the actual outcome. An allow rechecks the grant and acquired
  credential binding and commits its `allow` audit row before invoking
  `commit-allow?` or returning the bearer; insert, update or commit
  failures fail closed with `unavailable`."
  [{:keys [store registry] :as env} request bearer credential budget commit-allow?]
  (if (expired? budget)
    (do (audit! store (detail request "deny" "timeout"))
        (deny "timeout"))
    (let [handoff (atom {:state :open :reserved nil :allow-updated? false})
          p1 (store/submit! store {:command    :authorization/reserve
                                   :request    request
                                   :credential credential
                                   :registry   registry
                                   :budget     budget
                                   :handoff    handoff})
          o1 (await-promise! p1 budget)]
      (cond
        (= ::interrupted o1)
        (do (swap! handoff assoc :state :timed-out)
            (store/submit! store {:command :authorization/finish-timeout :pending p1 :handoff handoff})
            (.interrupt (Thread/currentThread))
            (deny "timeout"))

        (= ::late o1)
        (do (swap! handoff assoc :state :timed-out)
            (store/submit! store {:command :authorization/finish-timeout :pending p1 :handoff handoff})
            (deny "timeout"))

        (:error o1)
        (do (log-failure! (:error o1))
            (deny "unavailable"))

        :else
        (let [{:keys [entry reason recheck-error]} (:result o1)]
          (when recheck-error
            (log-failure! recheck-error))
          (cond
            (or (= "timeout" reason) (expired? budget))
            (do (swap! handoff assoc :state :timed-out)
                (store/submit! store {:command :authorization/emit :entry entry})
                (deny "timeout"))

            reason
            (do (swap! handoff assoc :state :denied)
                (store/submit! store {:command     :authorization/finalize-deny
                                      :entry       entry
                                      :deny-detail (detail request "deny" reason)})
                (deny reason))

            :else
            (finalize-allow! env request bearer credential entry budget handoff commit-allow?)))))))

(defn refuse!
  "Returns the deny answer for a connection refused before its line is
  read, with `reason` `peer`, `busy`, `timeout` or `malformed`, and queues
  its audit row of decision and reason only."
  [{:keys [store]} reason]
  (audit! store {:decision "deny" :reason reason})
  (deny reason))

(defn authorize-handoff!
  "Like [[authorize!]], with a narrow final decision handoff for a socket
  listener so one owner decides allow versus timeout and writes one
  sanitized audit row.

  `opts` may hold:

  | key              | description |
  |------------------|-------------|
  | `:remaining-ns`  | 0-arg function returning remaining nanoseconds in the caller's budget, capped by `coordinator`'s clock until `deadline` |
  | `:commit-allow?` | 1-arg function called with the candidate allow map once its `allow` audit row is durably committed and before the budget expires; return truthy to claim the allow or falsy to abort it to `timeout` and revert the audit row |"
  [{:keys [store coordinator] :as env} line ^Instant deadline {:keys [remaining-ns commit-allow?]}]
  (let [budget (make-budget env deadline remaining-ns)
        pre-interrupted? (Thread/interrupted)
        restore! #(when % (.interrupt (Thread/currentThread)))]
    (if (expired? budget)
      (let [ans (refuse! env "timeout")]
        (restore! pre-interrupted?)
        ans)
      (if-let [request (parse line)]
        (let [denied (fn [r interrupted?]
                       (audit! store (detail request "deny" r))
                       (restore! (or pre-interrupted? interrupted?))
                       (deny r))]
          (if pre-interrupted?
            (denied "timeout" true)
            (let [refused (check env request budget)]
              (cond
                (= ::interrupted refused) (denied "timeout" true)
                refused (denied refused false)
                :else
                (let [{:keys [bearer connection generation error interrupted?]}
                      (try
                        (coordinator/acquire-access-token! coordinator
                                                           {:member     (:member request)
                                                            :account-id (:account-id request)
                                                            :deadline   (effective-deadline env deadline budget)})
                        (catch InterruptedException _
                          {:error "timeout" :interrupted? true}))]
                  (cond
                    error (denied error interrupted?)
                    (Thread/interrupted) (denied "timeout" true)
                    :else (recheck! env request bearer {:connection connection :generation generation} budget commit-allow?)))))))
        (let [ans (refuse! env "malformed")]
          (restore! pre-interrupted?)
          ans)))))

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
  Google account), `unavailable` or `timeout`. The recheck commits a safe
  `deny`/`timeout` audit reservation on the store writer and durably
  updates that row to `allow` before returning a bearer, failing closed
  with `unavailable` on audit write failure and reverting the same row to
  `deny`/`timeout` if the deadline passes."
  [env line ^Instant deadline]
  (authorize-handoff! env line deadline nil))
