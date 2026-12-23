(ns ts-broker.coordinator
  "Runs Google consent, token refresh and revocation between the OAuth
  client [[ts-broker.oauth]] and the store.

  Calls to Google run on the caller's thread or on a thread of their own,
  never inside a store command: each store command only records what
  Google answered. Consent flows and access tokens live in memory only.

  Every call that uses one Google subject's credential, refresh included,
  runs under that subject's lock, waiting at most `:subject-wait` for it.
  A revocation therefore reads its credential only after a rotation in
  flight has recorded the successor.
  Answers carry fixed outcomes and opaque IDs; a token leaves this
  namespace only as a [[ts-broker.oauth/Secret]].

  The functions are the seam for the account pages and the authorization
  socket: [[start-consent!]], [[finish-consent!]], [[disconnect!]],
  [[retry-revocation!]] and [[access-token!]]. The contract is
  `broker-accounts-ui/1` and `connector-transport/1`."
  (:refer-clojure :exclude [read])
  (:require
   [ts-broker.connections :as connections]
   [ts-broker.oauth :as oauth]
   [ts-broker.store :as store])
  (:import
   [java.time Duration Instant]
   [java.util.concurrent TimeUnit]
   [java.util.concurrent.locks Condition ReentrantLock]))

(def ^:private flow-ttl (Duration/ofMinutes 10))

(def ^:private open-flows-per-member 8)

(def ^:private token-margin
  "Time an access token must still have left to be handed out."
  (Duration/ofSeconds 60))

(defn coordinator
  "Returns a coordinator of `store` and OAuth client `oauth`.

  | key             | description |
  |-----------------|-------------|
  | `:consent?`     | True to let members start consent (default false) |
  | `:clock`        | Function that returns the current `Instant` (default `Instant/now`) |
  | `:read-wait`    | `Duration` to wait for a store reader before failing closed (default 2 s) |
  | `:write-wait`   | `Duration` to wait for the store writer before a write is unconfirmed (default 10 s); a rotation waits for its answer |
  | `:subject-wait` | `Duration` to wait for another call on the same Google subject (default 30 s) |"
  [store oauth {:keys [consent? clock read-wait write-wait subject-wait]
                :or   {consent?     false
                       clock        #(Instant/now)
                       read-wait    (Duration/ofSeconds 2)
                       write-wait   (Duration/ofSeconds 10)
                       subject-wait (Duration/ofSeconds 30)}}]
  (let [lock (ReentrantLock.)]
    {:store        store
     :oauth        oauth
     :consent?     consent?
     :clock        clock
     :read-wait    read-wait
     :write-wait   write-wait
     :subject-wait subject-wait
     :lifecycle    {:lock    lock
                    :drained (.newCondition lock)
                    :state   (atom {:stopping? false
                                    :active    0
                                    :tasks     {:call 0 :acquire 0 :refresh 0 :revoke 0}})}
     :flows        (atom {})
     :tokens       (atom {})
     :inflight     (atom {})
     :refreshes    (atom {})
     :subjects     (atom {})}))

(defn- stopping? [{:keys [lifecycle]}]
  (boolean (:stopping? @(:state lifecycle))))

(defn- try-enter!
  "Admits coordinator work of `kind` if `coord` is not stopping. Returns
  true when admitted (caller must call [[exit!]] in a finally block),
  else false."
  [{:keys [lifecycle]} kind]
  (let [{:keys [^ReentrantLock lock state]} lifecycle]
    (.lock lock)
    (try
      (if (:stopping? @state)
        false
        (do (swap! state #(-> %
                              (update :active inc)
                              (update-in [:tasks kind] (fnil inc 0))))
            true))
      (finally
        (.unlock lock)))))

(defn- exit!
  [{:keys [lifecycle]} kind]
  (let [{:keys [^ReentrantLock lock ^Condition drained state]} lifecycle]
    (.lock lock)
    (try
      (let [after (swap! state #(-> %
                                    (update :active dec)
                                    (update-in [:tasks kind] (fnil dec 1))))]
        (when (zero? (long (:active after)))
          (.signalAll drained)))
      (finally
        (.unlock lock)))))

(defn- with-active [coord kind stopped-val f]
  (if (try-enter! coord kind)
    (try
      (f)
      (finally
        (exit! coord kind)))
    stopped-val))

(defn begin-stop!
  "Marks `coord` as stopping so no new calls, token acquisitions,
  refreshes, or revocations start, without waiting for active work to
  finish. Idempotent."
  [{:keys [lifecycle]}]
  (let [{:keys [^ReentrantLock lock state]} lifecycle]
    (.lock lock)
    (try
      (swap! state assoc :stopping? true)
      nil
      (finally
        (.unlock lock)))))

(defn stop!
  "Stops `coord` from accepting new work and waits up to
  `:stop-timeout-ms` (default 5000) for all active coordinator calls and
  background tasks (token acquisition tasks, in-flight OAuth refreshes
  with credential rotation commits, and revocations) to finish without
  cancelling them. Idempotent once drained.

  Throws `ex-info` with `:type ::drain-timeout` when active work remains
  or the wait is interrupted, leaving the store open so in-flight
  rotations can commit and callers can retry [[stop!]]."
  ([coord] (stop! coord nil))
  ([{:keys [lifecycle]} {:keys [stop-timeout-ms] :or {stop-timeout-ms 5000}}]
   (let [{:keys [^ReentrantLock lock ^Condition drained state]} lifecycle
         deadline-ns (+ (System/nanoTime) (* (max 0 (long stop-timeout-ms)) 1000000))]
     (.lock lock)
     (try
       (swap! state assoc :stopping? true)
       (loop []
         (let [{:keys [active tasks]} @state]
           (when (pos? (long active))
             (let [left-ns (- deadline-ns (System/nanoTime))]
               (if (pos? left-ns)
                 (do (.awaitNanos drained left-ns)
                     (recur))
                 (throw (ex-info "coordinator: stop timed out with active work remaining"
                                 {:type   ::drain-timeout
                                  :active active
                                  :tasks  tasks})))))))
       nil
       (catch InterruptedException e
         (.interrupt (Thread/currentThread))
         (let [{:keys [active tasks]} @state]
           (throw (ex-info "coordinator: interrupted while draining active work"
                           {:type         ::drain-timeout
                            :active       active
                            :tasks        tasks
                            :interrupted? true}
                           e))))
       (finally
         (.unlock lock))))))

(defn- with-subject
  "Calls `f` with the lock of Google subject `k` held, as
  `[issuer client-id subject]`, and with the number of revocation calls
  made for it so far. Returns `busy` when the lock stays taken for
  `:subject-wait`."
  [{:keys [subjects ^Duration subject-wait]} k busy f]
  (let [^ReentrantLock lock (get-in (swap! subjects update k #(or % {:lock (ReentrantLock.) :revocations 0}))
                                    [k :lock])]
    (if (.tryLock lock (.toMillis subject-wait) TimeUnit/MILLISECONDS)
      (try
        (f (get-in @subjects [k :revocations]))
        (finally
          (.unlock lock)))
      busy)))

(defn- revocations
  "Returns the number of revocation calls made for each Google subject."
  [{:keys [subjects]}]
  (update-vals @subjects :revocations))

(defn- count-revocation! [{:keys [subjects]} k]
  (swap! subjects update-in [k :revocations] inc))

(defn- read [{:keys [store ^Duration read-wait]} f & args]
  (store/read store read-wait #(apply f % args)))

(defn- read-or-busy [coord f & args]
  (try
    {:ok (apply read coord f args)}
    (catch clojure.lang.ExceptionInfo e
      (if (= ::store/busy (:type (ex-data e)))
        {:busy true}
        (throw e)))))

(defn- read-before
  "Like [[read]], but throws `:ts-broker.store/busy` when no reader frees
  up before `deadline`."
  [{:keys [store clock]} deadline f & args]
  (store/read store (Duration/between (clock) deadline) #(apply f % args)))

(defn- write!
  "Runs store command `cmd`. Returns `{:result r}`, `{:error \"failed\"}`
  when the store rolled the command back, or `{:error \"unconfirmed\"}`
  when the writer did not answer within `:write-wait`: the command is
  still queued and may yet commit."
  [{:keys [store ^Duration write-wait]} cmd]
  (let [answer (deref (store/submit! store cmd) (.toMillis write-wait) ::unconfirmed)]
    (cond
      (= ::unconfirmed answer) {:error "unconfirmed"}
      (:error answer) {:error "failed"}
      :else answer)))

(defn- single-flight
  "Returns the promise of the call under `k`, starting `f` on a thread of
  its own when none runs. The promise receives the result of `f`, or
  `failed` when `f` throws. The call leaves `inflight` before it answers,
  so a caller that has its answer starts the next call afresh."
  [{:keys [inflight] :as coord} k failed f]
  (let [p (promise)
        [_ now-running] (swap-vals! inflight #(if (contains? % k) % (assoc % k p)))
        running (get now-running k)]
    (when (identical? p running)
      (if-not (try-enter! coord :revoke)
        (do (swap! inflight #(if (identical? p (get % k)) (dissoc % k) %))
            (deliver p failed))
        (try
          (future
            (try
              (let [result (try (f) (catch Throwable _ failed))]
                (try
                  (swap! inflight #(if (identical? p (get % k)) (dissoc % k) %))
                  (finally
                    (deliver p result))))
              (finally
                (exit! coord :revoke))))
          (catch Throwable t
            (swap! inflight #(if (identical? p (get % k)) (dissoc % k) %))
            (deliver p failed)
            (exit! coord :revoke)
            (throw t)))))
    running))

;; Consent

(def ^:private return-variants #{nil "live" "dev"})

(defn- prune-flows
  "Drops flows that expired more than one flow lifetime ago."
  [flows ^Instant now]
  (into {} (remove (fn [[_ {:keys [^Instant expires-at]}]]
                     (.isBefore (.plus expires-at flow-ttl) now)))
        flows))

(defn- open-flow-count [flows member ^Instant now]
  (count (filter (fn [{m :member :keys [used ^Instant expires-at]}]
                   (and (= member m) (not used) (.isBefore now expires-at)))
                 (vals flows))))

(defn start-consent!
  "Starts consent for `member`: `intent` `add`, or `reconnect` of the
  member's link `account-id`, with the page's `return` variant (`live`,
  `dev` or nil).

  Returns `{:location url :cookie value :max-age seconds}`: send the
  browser to `url` and set `value` as the `__Host-ward-oauth` cookie for
  `max-age` seconds. Or returns `{:error e}` with `consent_disabled`,
  `malformed`, `not_found` (not the member's link), `busy` (too many open
  flows) or `unavailable` (coordinator stopping)."
  [{:keys [consent? clock flows oauth] :as coord} {:keys [member intent account-id return]}]
  (with-active coord :call {:error "unavailable"}
    #(let [now (clock)]
       (cond
         (not consent?) {:error "consent_disabled"}

         (not (and (string? member)
                   (or (and (= "add" intent) (nil? account-id))
                       (and (= "reconnect" intent) (string? account-id)))
                   (contains? return-variants return)))
         {:error "malformed"}

         :else
         (let [target (when (= "reconnect" intent)
                        (read-or-busy coord connections/account member account-id))]
           (cond
             (:busy target) {:error "unavailable"}
             (and (= "reconnect" intent) (nil? (:ok target))) {:error "not_found"}

             :else
             (let [cookie (oauth/random-token)
                   flow {:state      (oauth/random-token)
                         :nonce      (oauth/random-token)
                         :verifier   (oauth/random-token)
                         :member     member
                         :binding    (oauth/digest cookie)
                         :intent     intent
                         :account-id account-id
                         :return     return
                         :expires-at (.plus now flow-ttl)
                         :used       false}
                   [_ after] (swap-vals! flows (fn [fs]
                                                 (let [fs (prune-flows fs now)]
                                                   (if (< (open-flow-count fs member now) open-flows-per-member)
                                                     (assoc fs (:state flow) flow)
                                                     fs))))]
               (if (contains? after (:state flow))
                 {:location (oauth/authorization-url oauth flow)
                  :cookie   cookie
                  :max-age  (.getSeconds flow-ttl)}
                 {:error "busy"}))))))))

(defn- take-flow!
  "Consumes the flow named by `state` when `member` with `cookie` may
  finish it. Returns `[check flow]` with check `unknown`, `foreign`,
  `used`, `expired` or `ok`. Only `expired` and `ok` consume the flow, at
  most once."
  [{:keys [flows]} state member cookie ^Instant now]
  (let [mine? (fn [f] (and f (= member (:member f)) (oauth/same-digest? cookie (:binding f))))
        [before] (swap-vals! flows (fn [fs]
                                     (let [f (get fs state)]
                                       (if (and (mine? f) (not (:used f)))
                                         (assoc-in fs [state :used] true)
                                         fs))))
        f (when (oauth/random-token? state) (get before state))]
    [(cond
       (nil? f) "unknown"
       (not (mine? f)) "foreign"
       (:used f) "used"
       (not (.isBefore now ^Instant (:expires-at f))) "expired"
       :else "ok")
     f]))

(defn- with-return [path variant]
  (cond-> path variant (str (if (re-find #"\?" path) "&" "?") "return=" variant)))

(defn- notice [outcome variant]
  {:outcome  outcome
   :redirect (with-return (str "/accounts/google?notice=" outcome) variant)})

(defn- consent-answer [{:keys [outcome account-id]} variant]
  (case outcome
    "linked" {:outcome    outcome
              :account-id account-id
              :redirect   (with-return (str "/accounts/google/" account-id "/calendar") variant)}
    "reconnected" {:outcome    outcome
                   :account-id account-id
                   :redirect   (with-return (str "/accounts/google/" account-id) variant)}
    "already_linked" {:outcome    outcome
                      :account-id account-id
                      :redirect   (with-return (str "/accounts/google/" account-id "?notice=" outcome) variant)}
    (notice outcome variant)))

(defn finish-consent!
  "Finishes consent at Google's callback for `member`, signed in as
  `actor`, with the flow `cookie` and the callback's query `params` (a map
  of `state`, `code` and `error`).

  Returns `{:outcome o :redirect path}`, plus `:account-id` for `linked`,
  `reconnected` and `already_linked`. `path` is relative to the broker.
  The outcomes and their order are the callback table of
  `broker-accounts-ui/1`. The flow is consumed before the code exchange,
  so a replayed callback never exchanges twice. A revocation of the same
  Google subject that Google answered after the exchange began may have
  revoked the new grant too, so the consent then ends
  `revocation_pending`.

  When the store rolls the consent back, it ends `consent_failed` and
  nothing changed. When the writer does not answer in time it ends
  `consent_unconfirmed`: the consent may still commit, so the member
  checks the accounts page and connects again only when the account is
  missing. Neither revokes the grant, which another member's link may
  share."
  [{:keys [clock oauth] :as coord} {:keys [member actor cookie params]}]
  (with-active coord :call (notice "consent_failed" nil)
    #(let [now (clock)
           {:strs [state code error]} params
           [check {:keys [nonce verifier intent account-id return]}] (take-flow! coord state member cookie now)]
       (case check
         ("unknown" "foreign") (notice (str "flow_" check) nil)
         ("used" "expired") (notice (str "flow_" check) return)
         "ok"
         (cond
           (= "access_denied" error) (notice "consent_denied" return)
           (or error (not (string? code))) (notice "consent_failed" return)
           :else
           (let [before (revocations coord)
                 {:keys [outcome issuer subject scopes refresh-token]}
                 (oauth/exchange oauth {:code code :verifier verifier :nonce nonce :now now})
                 k [issuer (:client-id oauth) subject]]
             (if (not= "exchanged" outcome)
               (notice outcome return)
               (consent-answer
                (with-subject coord k {:outcome "consent_failed"}
                  (fn [revoked]
                    (if (not= revoked (get before k 0))
                      {:outcome "revocation_pending"}
                      (let [{:keys [result error]}
                            (write! coord {:command       :google/consent
                                           :actor         actor
                                           :member        member
                                           :intent        intent
                                           :account-id    account-id
                                           :issuer        issuer
                                           :client-id     (:client-id oauth)
                                           :subject       subject
                                           :scopes        scopes
                                           :refresh-token (some-> refresh-token oauth/reveal)})]
                        (case error
                          nil result
                          "failed" {:outcome "consent_failed"}
                          "unconfirmed" {:outcome "consent_unconfirmed"})))))
                return))))))))

;; Revocation

(defn- revoke!
  "Revokes `member`'s pending record `retry-ref` with the record's own
  credential, read under the subject's lock, and records Google's answer
  for the credential presented. Concurrent calls of the member for one
  record share one call to Google. Returns `revoked`,
  `revocation_pending` or `not_found`."
  [{:keys [oauth] :as coord} actor member retry-ref]
  (let [credential #(read coord connections/revocation-credential member retry-ref)]
    (deref
     (single-flight coord [:revoke member retry-ref] "revocation_pending"
                    #(if-let [{:keys [issuer client-id subject]} (credential)]
                       (let [k [issuer client-id subject]]
                         (with-subject coord k "revocation_pending"
                           (fn [_]
                             (if-let [{:keys [refresh-token]} (credential)]
                               (let [upstream (try
                                                (oauth/revoke oauth (oauth/secret refresh-token))
                                                (finally
                                                  (count-revocation! coord k)))]
                                 (get-in (write! coord {:command   :google/revocation-finished
                                                        :actor     actor
                                                        :member    member
                                                        :retry-ref retry-ref
                                                        :upstream  upstream
                                                        :presented refresh-token})
                                         [:result :outcome]
                                         "revocation_pending"))
                               "not_found"))))
                       "not_found")))))

(defn- forget-token! [{:keys [tokens]} connection]
  (swap! tokens dissoc connection))

(defn disconnect!
  "Removes `member`'s link `account-id` when `confirm` repeats it. The last
  link of a Google account revokes the grant at Google.

  Returns `{:outcome o}`: `kept_for_others` (other links keep Google
  access), `revoked`, `revocation_pending` with `:retry-ref` for the
  member's retry, `not_found`, `confirmation_required` or `unavailable`."
  [coord {:keys [actor member account-id confirm]}]
  (with-active coord :call {:outcome "unavailable"}
    #(let [{:keys [ok busy]} (read-or-busy coord connections/link-credential member account-id)]
       (if busy
         {:outcome "unavailable"}
         (let [connection (:connection ok)
               {:keys [outcome retry-ref]} (:result (write! coord {:command    :google/disconnect
                                                                   :actor      actor
                                                                   :member     member
                                                                   :account-id account-id
                                                                   :confirm    confirm})
                                                    {:outcome "unavailable"})]
           (if (not= "revoking" outcome)
             {:outcome outcome}
             (do (some->> connection (forget-token! coord))
                 (let [revoked (revoke! coord actor member retry-ref)]
                   (cond-> {:outcome revoked}
                     (= "revocation_pending" revoked) (assoc :retry-ref retry-ref))))))))))

(defn retry-revocation!
  "Retries `member`'s pending revocation `retry-ref`. Google is called only
  for the member's own record. Returns `{:outcome o}`: `revoked`,
  `revocation_pending` or `not_found`."
  [coord {:keys [actor member retry-ref]}]
  (with-active coord :call {:outcome "revocation_pending"}
    (fn [] {:outcome (revoke! coord actor member retry-ref)})))

;; Access tokens

(defn- usable? [{:keys [^Instant expires-at connection generation]} cred ^Instant now]
  (and expires-at
       (= connection (:connection cred))
       (= generation (:generation cred))
       (.isBefore (.plus now token-margin) expires-at)))

(defn- cache-token!
  "Caches `entry` unless the cache holds a newer generation of its
  connection."
  [{:keys [tokens]} {:keys [connection generation] :as entry}]
  (swap! tokens (fn [ts]
                  (if (< generation (get-in ts [connection :generation] 0))
                    ts
                    (assoc ts connection entry)))))

(defn- refresh!
  "Gets an access token for stored credential `cred` from Google under its
  subject's lock, once `go?` confirms a caller still has time, and records a
  rotation or an invalid grant. Returns the cache entry or `{:error e}`.

  The lock stays held until the store answers a rotation: while it is
  queued, a revocation of the subject would present the predecessor."
  [{:keys [store oauth clock] :as coord} {:keys [connection generation refresh-token issuer client-id subject]} go?]
  (with-subject coord [issuer client-id subject] {:error "unavailable"}
    (fn [_]
      (if-not (go?)
        {:error (if (stopping? coord) "unavailable" "timeout")}
        (let [{:keys [outcome access-token expires-at] rotated :refresh-token}
              (oauth/refresh oauth (oauth/secret refresh-token) (clock))]
          (case outcome
            "ok"
            (let [rotation {:command       :google/credential-rotated
                            :connection    connection
                            :generation    generation
                            :predecessor   refresh-token
                            :refresh-token (some-> rotated oauth/reveal)}
                  generation (if rotated
                               (let [{:keys [result]} (store/outcome store (store/submit! store rotation))]
                                 (when (= "rotated" (:outcome result)) (:generation result)))
                               generation)]
              (if generation
                (let [entry {:token access-token :expires-at expires-at :connection connection :generation generation}]
                  (cache-token! coord entry)
                  entry)
                {:error "stale"}))

            "invalid_grant"
            (let [{:keys [result]} (write! coord {:command :google/credential-invalid :connection connection :generation generation})]
              (forget-token! coord connection)
              {:error (case (:outcome result) "invalidated" "reconnect_required" "stale" "stale" "unavailable")})

            {:error "unavailable"}))))))

(defn- claim-refresh!
  "Returns true when `coord` is not stopping and a caller waiting for
  refresh `p` under `k` still has time left on the clock. Otherwise drops
  the refresh, so the next caller starts a new one."
  [{:keys [refreshes clock] :as coord} k p]
  (let [now (clock)
        live? (fn [rs]
                (and (not (stopping? coord))
                     (identical? p (get-in rs [k :promise]))
                     (some #(.isBefore now ^Instant %) (vals (get-in rs [k :deadlines])))))
        [before] (swap-vals! refreshes #(cond-> % (and (identical? p (get-in % [k :promise])) (not (live? %))) (dissoc k)))]
    (boolean (live? before))))

(defn- join-refresh!
  "Joins the refresh of stored credential `cred` as a caller waiting until
  `deadline`, starting it when none runs and `coord` is not stopping.
  Returns `[k p caller]`, the refresh's key and promise and the caller's
  place; leave it with [[leave-refresh!]]."
  [{:keys [refreshes] :as coord} {:keys [connection generation] :as cred} deadline]
  (let [k [connection generation]
        p (promise)
        caller (Object.)
        running (get-in (swap! refreshes update k #(assoc-in (or % {:promise p}) [:deadlines caller] deadline))
                        [k :promise])]
    (when (identical? p running)
      (if-not (try-enter! coord :refresh)
        (do (swap! refreshes #(cond-> % (identical? p (get-in % [k :promise])) (dissoc k)))
            (deliver p {:error "unavailable"}))
        (try
          (future
            (try
              (deliver p (try (refresh! coord cred #(claim-refresh! coord k p))
                              (catch Throwable _ {:error "unavailable"})))
              (finally
                (swap! refreshes #(cond-> % (identical? p (get-in % [k :promise])) (dissoc k)))
                (exit! coord :refresh))))
          (catch Throwable t
            (swap! refreshes #(cond-> % (identical? p (get-in % [k :promise])) (dissoc k)))
            (deliver p {:error "unavailable"})
            (exit! coord :refresh)
            (throw t)))))
    [k running caller]))

(defn- leave-refresh! [{:keys [refreshes]} k p caller]
  (swap! refreshes #(cond-> % (identical? p (get-in % [k :promise])) (update-in [k :deadlines] dissoc caller))))

(defn- remaining-ms [{:keys [clock]} deadline]
  (.toMillis (Duration/between ^Instant (clock) deadline)))

(defn- authorize
  "Answers [[acquire-access-token!]] without its outer deadline. Every
  read waits for a reader only until `deadline`."
  [{:keys [tokens clock] :as coord} member account-id deadline]
  (let [credential #(read-before coord deadline connections/link-credential member account-id)
        answer (fn [{:keys [token expires-at connection generation]}]
                 {:bearer     token
                  :expires-at expires-at
                  :connection connection
                  :generation generation})
        cred (credential)
        cached (when cred (get @tokens (:connection cred)))]
    (cond
      (stopping? coord) {:error "unavailable"}
      (nil? cred) {:error "reconnect_required"}
      (usable? cached cred (clock)) (answer cached)
      (not (pos? (remaining-ms coord deadline))) {:error "timeout"}
      :else
      (let [[k p caller] (join-refresh! coord cred deadline)
            result (try
                     (deref p (remaining-ms coord deadline) {:error "timeout"})
                     (finally
                       (leave-refresh! coord k p caller)))]
        (cond
          (:error result) result
          (stopping? coord) {:error "unavailable"}
          (not= (select-keys (credential) [:connection :generation])
                (select-keys result [:connection :generation]))
          {:error "stale"}
          :else (answer result))))))

(defn ^:no-doc acquire-access-token!
  "Internal entry point for [[ts-broker.authorize]]. Like
  [[access-token!]], returning `{:bearer secret :expires-at instant
  :connection id :generation n}` for the credential that produced the
  bearer, or `{:error e}`. Callers must not expose or log `:connection`
  or `:generation`."
  [coord {:keys [member account-id deadline]}]
  (cond
    (stopping? coord) {:error "unavailable"}
    (not (pos? (remaining-ms coord deadline))) {:error "timeout"}
    (not (try-enter! coord :acquire)) {:error "unavailable"}
    :else
    (let [work (try
                 (future
                   (try
                     (authorize coord member account-id deadline)
                     (catch Exception e
                       {:error (if (= ::store/busy (:type (ex-data e))) "timeout" "unavailable")})
                     (finally
                       (exit! coord :acquire))))
                 (catch Throwable t
                   (exit! coord :acquire)
                   (throw t)))
          answer (deref work (remaining-ms coord deadline) {:error "timeout"})]
      (if (and (:bearer answer) (not (pos? (remaining-ms coord deadline))))
        {:error "timeout"}
        answer))))

(defn access-token!
  "Returns an access token for `member`'s link `account-id` before
  `deadline`, an `Instant`: `{:bearer secret :expires-at instant}`, or
  `{:error e}` with `reconnect_required`, `unavailable`, `timeout` or
  `stale`. The caller checks the link and the operation first.

  The deadline covers everything: waiting for a store reader, the reads,
  the refresh and the recheck. A call whose deadline has passed does no
  work, and no token is handed out after it. A failed read answers
  `unavailable`.

  A cached token serves while it has a minute left. Otherwise one refresh
  runs per stored credential, shared by every caller, and each caller
  waits only until its own deadline. The refresh calls Google only while
  a waiting caller's deadline is still ahead on the coordinator's clock;
  once called, it still fills the cache after the last deadline. A token is handed out only when the link still
  uses the credential generation that got it."
  [coord req]
  (dissoc (acquire-access-token! coord req) :connection :generation))
