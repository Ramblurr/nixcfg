(ns ts-broker.authorize-test
  (:refer-clojure :exclude [read])
  (:require
   [babashka.fs :as fs]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [ts-broker.authorize :as authorize]
   [ts-broker.connections :as connections]
   [ts-broker.contract-world :as world]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.domain :as domain]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.google :as google]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io StringWriter]
   [java.time Duration Instant]
   [java.util.concurrent CountDownLatch LinkedBlockingQueue Semaphore TimeUnit]))

(def overlay (world/fixture "transport-world"))

(def transport-world (assoc world/world :calendars (:calendars overlay)))

(def definitions
  (set (map (juxt :id :name :member) (:definitions world/world))))

(def ^:private base-sim (Instant/parse (:now overlay)))

(def ^:dynamic *dir* nil)
(def ^:dynamic *store* nil)
(def ^:dynamic *google* nil)
(def ^:dynamic *coord* nil)
(def ^:dynamic *reg* nil)
(def ^:dynamic *audits* nil)
(def ^:dynamic *log* nil)
(def ^:dynamic *offset* nil)
(def ^:dynamic *base-wall* nil)

(defn- now []
  ((:clock *coord*)))

(defn- advance! [^Duration d]
  (swap! *offset* #(.plus ^Duration % d)))

(defn- set-clock! [^Instant target]
  (let [elapsed (if *base-wall* (Duration/between ^Instant *base-wall* (Instant/now)) Duration/ZERO)]
    (reset! *offset* (Duration/between (.plus ^Instant base-sim elapsed) target))))

(defn- read [f & args]
  (store/read *store* #(apply f % args)))

(defn- seed-sessions! [reg]
  (reset! (:sessions reg)
          (update-vals (update-keys (:setupSessions overlay) name)
                       (fn [{:keys [member accountId definition state expiresAt]}]
                         {:member     member
                          :account-id accountId
                          :definition definition
                          :state      state
                          :expires-at (Instant/parse expiresAt)
                          :candidates []}))))

(defn- seed-google! [google]
  (doseq [[sub {:keys [credentialHandle scopes working]}] (:connections transport-world)
          :when working]
    (fake-google/grant! google (name sub) scopes credentialHandle))
  (fake-google/script! google :access #(get-in overlay [:tokens (keyword %) :bearer])))

(defn- with-system
  ([f]
   (with-system {:real-clock? true} f))
  ([{:keys [real-clock?]} f]
   (let [dir (fs/create-temp-dir {:prefix "ts-broker-authorize"})
         path (str (fs/path dir "broker.db"))
         base-wall (when real-clock? (Instant/now))
         offset (atom Duration/ZERO)
         clock (if real-clock?
                 #(-> base-sim
                      (.plus (Duration/between base-wall (Instant/now)))
                      (.plus ^Duration @offset))
                 #(.plus ^Instant base-sim ^Duration @offset))
         audits (atom [])
         log (StringWriter.)
         err *err*
         google (fake-google/start! :clock clock)
         st (store/start! path {:audit-out #(swap! audits conj %) :clock clock})
         coord (coordinator/coordinator st (fake-google/client google) {:consent? true :clock clock})
         reg (setup/registry st definitions {:clock clock})]
     (world/seed! path transport-world)
     (seed-google! google)
     (seed-sessions! reg)
     (alter-var-root #'*err* (constantly log))
     (try
       (binding [*err*       log
                 *dir*       dir
                 *store*     st
                 *google*    google
                 *coord*     coord
                 *reg*       reg
                 *audits*    audits
                 *log*       log
                 *offset*    offset
                 *base-wall* base-wall]
         (f))
       (finally
         (alter-var-root #'*err* (constantly err))
         (setup/stop! reg)
         (store/stop! st)
         (fake-google/stop! google)
         (fs/delete-tree dir))))))

(use-fixtures :each with-system)

(defn- env []
  {:store       *store*
   :coordinator *coord*
   :registry    *reg*
   :definitions definitions})

(defn- latch []
  (CountDownLatch. 1))

(defn- await! [^CountDownLatch l]
  (.await l 10 TimeUnit/SECONDS))

(defn- millis-since [start]
  (/ (- (System/nanoTime) start) 1e6))

(defmethod store/command ::barrier [_ _] nil)

(defn- flush-writer!
  "Waits until every store command submitted before this call has
  committed and delivered its audit callbacks."
  []
  (store/write! *store* {:command ::barrier})
  (store/write! *store* {:command ::barrier}))

(defmethod store/command ::hold [_ {:keys [^CountDownLatch entered ^CountDownLatch release]}]
  (.countDown entered)
  (await! release)
  nil)

(defn- hold-writer!
  "Occupies the store writer and returns a function that frees it and
  waits for every command queued meanwhile."
  []
  (let [entered (latch)
        release (latch)
        held (store/submit! *store* {:command ::hold :entered entered :release release})]
    (await! entered)
    #(do (.countDown release)
         (deref held 5000 nil)
         (flush-writer!))))

(defn- hold-readers!
  "Takes every reader connection of the store and returns a function that
  gives them back."
  []
  (let [n (:readers *store*)
        taken (CountDownLatch. n)
        release (latch)
        holders (doall (repeatedly n #(future (store/read *store* (fn [_] (.countDown taken) (await! release))))))]
    (await! taken)
    #(do (.countDown release) (run! deref holders))))

(defn- eventually
  "Returns the first truthy value of `f` within two seconds, or nil."
  [f]
  (loop [n 100]
    (or (f) (when (pos? n) (Thread/sleep 20) (recur (dec n))))))

(defn- auth-audits []
  (flush-writer!)
  (let [from-cb (mapv :detail (filter #(= "authorization" (:kind %)) @*audits*))
        from-db (vec (reverse (map :detail (read store/audit {:kind "authorization"} 200))))]
    (is (= (count from-cb) (count from-db)) "one callback per committed authorization audit row")
    (is (every? #(= "unknown" (:delivery %)) from-cb) "initial committed callback records delivery as unknown")
    (is (= (mapv #(dissoc % :delivery) from-cb)
           (mapv #(dissoc % :delivery) from-db))
        "immutable policy fields in DB match committed callbacks")
    (is (every? #(#{"unknown" "not_started" "frame_written"} (:delivery %)) from-db)
        "delivery state is valid")
    from-db))

(defn- check-pool-stats []
  (let [{:keys [limit ^Semaphore slots]} (#'authorize/check-pool *store*)]
    {:limit limit :available (.availablePermits slots)}))

(defn- submission-pool-stats [limit]
  (let [{:keys [^Semaphore slots]} (#'authorize/submission-pool *store* limit)]
    {:limit limit :available (.availablePermits slots)}))

(defn- all-submission-pool-stats [limit]
  (let [{:keys [^Semaphore slots ^Semaphore delivery ^Semaphore busy ^Semaphore busy-delivery]}
        (#'authorize/submission-pool *store* limit)]
    {:limit         limit
     :policy        (.availablePermits slots)
     :delivery      (.availablePermits delivery)
     :busy          (.availablePermits busy)
     :busy-delivery (.availablePermits busy-delivery)}))

(def ^:private ordinary-decide-request
  (domain/parse-request
   {:op "decide" :identity "tag:t3-casey" :node "t3-casey" :groups ["agents"]
    :modes ["inject"] :credential "GITHUB_TOKEN" :host "api.github.com"
    :header "Authorization" :mode "inject"}))

(defn- await-uninterruptibly! [^CountDownLatch l]
  (let [interrupted? (volatile! false)]
    (try
      (loop []
        (let [done? (try
                      (.await l 10 TimeUnit/SECONDS)
                      (catch InterruptedException _
                        (vreset! interrupted? true)
                        false))]
          (when-not done? (recur))))
      (finally
        (when @interrupted?
          (.interrupt (Thread/currentThread)))))))

(defn- latest-auth-audit []
  (flush-writer!)
  (let [from-cb (last (filter #(= "authorization" (:kind %)) @*audits*))
        from-db (first (read store/audit {:kind "authorization"} 1))]
    (is (= "unknown" (get-in from-cb [:detail :delivery])) "initial committed callback records delivery as unknown")
    (is (= (dissoc (:detail from-cb) :delivery)
           (dissoc (:detail from-db) :delivery))
        "committed audit policy matches callback")
    (is (#{"unknown" "not_started" "frame_written"} (get-in from-db [:detail :delivery])))
    (:detail from-db)))

(defn- parse-answer [m]
  (json/parse-string (json/generate-string m) true))

;; World mutation helpers for fixture `change` and `between` steps

(defn- link-owner [account-id]
  (read #(some-> (first (sq/query % ["select member from google_link where account_id = ?" account-id])) :member)))

(defn- save-selections! [member account-id selections]
  (let [{:keys [revision]} (read connections/account member account-id)
        result (store/write! *store* {:command    :google/select
                                      :actor      (str member "@example.test")
                                      :member     member
                                      :account-id account-id
                                      :revision   revision
                                      :discovered (mapv #(select-keys % [:calendar-id :name :access-role]) selections)
                                      :selections (mapv #(select-keys % [:calendar-id :access]) selections)})]
    (is (= "saved" (:outcome result)) (str "selection save failed: " (pr-str result)))))

(defn- apply-change!
  "Applies one fixture `change` or `between` step against the real store
  and session registry."
  [{:keys [op accountId calendarId access accessRole ceiling sub working scopes] cal-name :name stp :setup :as c}]
  (case op
    "deselect"
    (let [db (sq/open (:path *store*))]
      (try
        (sq/execute! db ["delete from google_selection where calendar_id = ?" calendarId])
        (finally (sq/close! db))))

    "select"
    (let [db (sq/open (:path *store*))]
      (try
        (sq/execute! db ["insert or replace into google_selection (calendar_id, name, access_role, access)
                          values (?, ?, ?, ?)"
                         calendarId cal-name accessRole access])
        (finally (sq/close! db))))

    "clear"
    (save-selections! (link-owner accountId) accountId [])

    "setAccess"
    (let [db (sq/open (:path *store*))]
      (try
        (sq/execute! db ["update google_selection set access = ? where calendar_id = ?" access calendarId])
        (finally (sq/close! db))))

    "setRole"
    (let [db (sq/open (:path *store*))]
      (try
        (sq/execute! db ["update google_selection set access_role = ? where calendar_id = ?" accessRole calendarId])
        (finally (sq/close! db))))

    "setCeiling"
    (let [member (link-owner accountId)
          row (read #(first (sq/query % ["select c.issuer, c.client_id, c.subject
                                          from google_link l join google_connection c on c.id = l.connection
                                          where l.account_id = ?" accountId])))]
      (store/write! *store* {:command    :google/consent
                             :actor      (str member "@example.test")
                             :member     member
                             :intent     "reconnect"
                             :account-id accountId
                             :issuer     (:issuer row)
                             :client-id  (:client_id row)
                             :subject    (:subject row)
                             :scopes     ["openid" "email" google/scope-list
                                          (if (= "edit" ceiling) google/scope-events google/scope-events-read)]}))

    "disconnect"
    (let [member (link-owner accountId)]
      (store/write! *store* {:command    :google/disconnect
                             :actor      (str member "@example.test")
                             :member     member
                             :account-id accountId
                             :confirm    accountId}))

    "credential"
    (if (false? working)
      (let [{:keys [id generation]}
            (read #(first (sq/query % ["select id, generation from google_connection where subject = ?" sub])))]
        (store/write! *store* {:command :google/credential-invalid :connection id :generation generation}))
      (let [db (sq/open (:path *store*))]
        (try
          (when scopes
            (sq/execute! db ["update google_connection set scopes = ? where subject = ?"
                             (json/generate-string scopes) sub]))
          (when (some? working)
            (sq/execute! db ["update google_connection set working = ? where subject = ?" (if working 1 0) sub]))
          (finally (sq/close! db)))))

    "consumeSetup"
    (let [{:keys [member account-id definition]} (get @(:sessions *reg*) stp)
          def-name (some (fn [[id nm m]] (when (and (= id definition) (= m member)) nm)) definitions)
          frame (json/generate-string {"v"          1
                                       "op"         "report"
                                       "definition" {"id" definition "name" def-name}
                                       "member"     member
                                       "accountId"  account-id
                                       "setup"      stp
                                       "complete"   true
                                       "calendars"  []})]
      (is (= {"v" 1 "ok" true "state" "reported" "count" 0}
             (setup/report! *reg* (.getBytes frame "UTF-8")))))

    "clock"
    (set-clock! (Instant/parse (:now c)))))

;; Non-leakage sentinels

(def ^:private world-sentinels
  (mapv str/lower-case
        (concat (vals (:calendars overlay))
                (:foreignCalendars overlay)
                (map :bearer (vals (:tokens overlay)))
                (map :credentialHandle (vals (:connections transport-world))))))

(defn- assert-no-leaks! [label text sentinels]
  (let [lower (str/lower-case text)]
    (doseq [s sentinels]
      (is (not (str/includes? lower s)) (str label " leaked " s)))))

;; Port of `authorize` fixture suite (53 cases)

(defn- script-refresh! [{:keys [token between clock]}]
  (let [{:keys [queueMs refreshMs] :or {queueMs 0 refreshMs 0}} clock
        outcome (get token :outcome "ok")
        st *store*
        reg *reg*
        offset *offset*
        base-wall *base-wall*
        coord *coord*
        google *google*
        audits *audits*
        log *log*]
    (fake-google/script! google :refresh
                         (fn [_]
                           (binding [*store*     st
                                     *reg*       reg
                                     *offset*    offset
                                     *base-wall* base-wall
                                     *coord*     coord
                                     *google*    google
                                     *audits*    audits
                                     *log*       log
                                     *err*       log]
                             (when (pos? (+ queueMs refreshMs))
                               (advance! (Duration/ofMillis (+ queueMs refreshMs))))
                             (doseq [c between]
                               (apply-change! c))
                             (case outcome
                               "ok" :ok
                               "invalid_grant" :invalid-grant
                               :error))))))

(defn- run-authorize-input
  "Runs one `authorize` fixture input against [[authorize/refuse!]] or
  [[authorize/authorize!]] and returns `{:answer :tokenRequests :audit}`."
  [{:keys [peer line raw slotsInUse clock between] :as input}]
  (when-let [clock-change (first (filter #(= "clock" (:op %)) between))]
    (set-clock! (.minusMillis (Instant/parse (:now clock-change)) 500)))
  (let [before-refreshes (count (fake-google/calls *google* :refresh))
        line-ms (get clock :lineMs 0)
        accept (now)
        deadline (.plusMillis ^Instant accept 2000)]
    (script-refresh! input)
    (when (pos? line-ms)
      (advance! (Duration/ofMillis line-ms)))
    (let [answer (cond
                   (not= (:egressUser overlay) peer) (authorize/refuse! (env) "peer")
                   (<= 8 (or slotsInUse 0)) (authorize/refuse! (env) "busy")
                   :else (authorize/authorize! (env) (or raw (json/generate-string line)) deadline))
          parsed (parse-answer answer)
          after-refreshes (count (fake-google/calls *google* :refresh))
          audit (latest-auth-audit)]
      (is (#{"unknown" "not_started"} (:delivery audit)))
      {:answer        parsed
       :tokenRequests (- after-refreshes before-refreshes)
       :audit         (dissoc audit :delivery)})))

(defn- reconnect-required-accounts []
  (vec (sort (read #(mapv :account_id (sq/query % "select account_id from google_link where state = 'reconnect_required'"))))))

(deftest frozen-authorize-cases
  (doseq [{:keys [case input expect]} (world/fixture "authorize")]
    (testing case
      (with-system {:real-clock? false}
        (fn []
          (let [before-marked (set (reconnect-required-accounts))
                {:keys [answer] :as got} (run-authorize-input input)]
            (is (= (select-keys expect [:answer :tokenRequests :audit]) got))
            (when-let [marked (:marked expect)]
              (let [newly-marked (vec (sort (remove before-marked (reconnect-required-accounts))))]
                (is (= marked newly-marked))))
            (assert-no-leaks! (str case " audit") (json/generate-string (:audit got)) world-sentinels)
            (assert-no-leaks! (str case " log") (str *log*) world-sentinels)
            (when (= "deny" (:decision answer))
              (assert-no-leaks! (str case " deny") (json/generate-string answer) world-sentinels))))))))

;; Port of `grant-changes` (11 cases) and `event-chain` (2 cases)

(defn- expected-broker-from-egress
  "Extracts the broker decision implied by an `egress` step's expectation:
  nil when ts-egress refused before asking the broker, else `{:answer
  :audit}`."
  [{:keys [authorize outbound response]}]
  (when authorize
    (if outbound
      (let [auth-header (get-in outbound [:headers :authorization])
            bearer (subs auth-header (count "Bearer "))
            resource (when (:calendarId authorize) (nth (:path outbound) 3))]
        {:answer {:decision "allow" :bearer bearer :resource resource}
         :audit  {:operation  (:operation authorize)
                  :definition (get-in authorize [:definition :name])
                  :member     (:member authorize)
                  :accountId  (:accountId authorize)
                  :calendarId (:calendarId authorize)
                  :decision   "allow"
                  :reason     nil}})
      (let [err (get-in response [:json :error])
            reason (subs err (count "broker-"))]
        {:answer {:decision "deny" :reason reason}
         :audit  {:operation  (:operation authorize)
                  :definition (get-in authorize [:definition :name])
                  :member     (:member authorize)
                  :accountId  (:accountId authorize)
                  :calendarId (:calendarId authorize)
                  :decision   "deny"
                  :reason     reason}}))))

(defn- run-sequence-suite [suite]
  (doseq [{:keys [input expect] case-name :case} (world/fixture suite)]
    (testing case-name
      (with-system {:real-clock? false}
        (fn []
          (doseq [[step expected] (map vector (:steps input) expect)]
            (case (:step step)
              "change"
              (do (apply-change! step)
                  (is (= expected {:changed (:op step)})))

              "authorize"
              (let [before-marked (set (reconnect-required-accounts))
                    cached-before? (boolean (some-> (read connections/link-credential
                                                          (get-in step [:line :member])
                                                          (get-in step [:line :accountId]))
                                                    :connection
                                                    (#(contains? @(:tokens *coord*) %))))
                    got (run-authorize-input step)
                    expected-requests (if (zero? (:tokenRequests expected)) 0 (if cached-before? 0 1))]
                (is (= (assoc (select-keys expected [:answer :audit]) :tokenRequests expected-requests) got))
                (when-let [marked (:marked expected)]
                  (is (= marked (vec (sort (remove before-marked (reconnect-required-accounts))))))))

              "egress"
              (let [before-audits (count (filter #(= "authorization" (:kind %)) @*audits*))
                    before-refreshes (count (fake-google/calls *google* :refresh))]
                (if-let [broker-expected (expected-broker-from-egress expected)]
                  (let [auth-input {:peer    (:egressUser overlay)
                                    :line    (:authorize expected)
                                    :between (get-in step [:authorization :between])}
                        got (run-authorize-input auth-input)]
                    (is (= broker-expected (select-keys got [:answer :audit]))))
                  (do (flush-writer!)
                      (is (= [before-audits before-refreshes]
                             [(count (filter #(= "authorization" (:kind %)) @*audits*))
                              (count (fake-google/calls *google* :refresh))])))))))
          (flush-writer!)
          (assert-no-leaks! (str case-name " audits") (json/generate-string @*audits*) world-sentinels)
          (assert-no-leaks! (str case-name " log") (str *log*) world-sentinels))))))

(deftest frozen-grant-changes-cases
  (run-sequence-suite "grant-changes"))

(deftest frozen-event-chain-cases
  (run-sequence-suite "event-chain"))

;; Focused behavior tests

(def ^:private casey-list
  {"op"         "connector-authorize"
   "operation"  "calendar.events.list"
   "access"     "read"
   "definition" {"id" "11111111-2222-4333-8444-555555555555" "name" "google-calendar-casey"}
   "member"     "casey"
   "accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
   "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaaa"
   "setup"      nil})

(defn- auth-line
  ([] (json/generate-string casey-list))
  ([overrides] (json/generate-string (merge casey-list overrides))))

(defn- call!
  ([line] (call! line (Duration/ofSeconds 2)))
  ([line ^Duration within]
   (authorize/authorize! (env) line (.plus ^Instant (now) within))))

(deftest malformed-lines-refuse-before-store-with-no-unchecked-audit-fields
  (let [secret-def (assoc-in casey-list ["definition" "name"] "ya29.FIXTURE-sub1-SENTINEL")
        dup-key (str/replace (auth-line) "\"member\":\"casey\"" "\"member\":\"casey\",\"member\":\"viki\"")
        bad-uuid (assoc-in casey-list ["definition" "id"] "not-a-uuid")
        bad-member (assoc casey-list "member" "Casey")
        bad-account (assoc casey-list "accountId" "acct_short")
        bad-calendar (assoc casey-list "calendarId" "cal_short")
        setup-on-read (assoc casey-list "setup" "stp_caseypersonalopenaaaaaaaa")
        missing-setup {"op" "connector-authorize" "operation" "calendar.calendarList.list" "access" "setup"
                       "definition" (casey-list "definition") "member" "casey"
                       "accountId" "acct_caseypersonalaaaaaaaaaaaaa" "calendarId" nil "setup" nil}
        missing-key (dissoc casey-list "setup")
        base-line (auth-line)
        exact-4k (str base-line (apply str (repeat (- 4096 (alength (.getBytes base-line "UTF-8"))) " ")))
        over-4k (str exact-4k " ")
        utf8-over-4k (str "{\"pa\":\"" (apply str (repeat 2044 "é")) "\"}")]
    (is (= [4096 4097 4097]
           (mapv #(alength (.getBytes ^String % "UTF-8")) [exact-4k over-4k utf8-over-4k])))
    (doseq [bad [nil "" "[]" "null" dup-key over-4k utf8-over-4k
                 (json/generate-string secret-def)
                 (json/generate-string bad-uuid)
                 (json/generate-string bad-member)
                 (json/generate-string bad-account)
                 (json/generate-string bad-calendar)
                 (json/generate-string setup-on-read)
                 (json/generate-string missing-setup)
                 (json/generate-string missing-key)]]
      (is (= {"decision" "deny" "reason" "malformed"} (call! bad)) (pr-str bad))
      (is (= {:decision "deny" :reason "malformed" :delivery "unknown"} (latest-auth-audit))))
    (is (= [] (fake-google/calls *google* :refresh)))
    (is (= "allow" (get (call! exact-4k) "decision")) "a 4096-byte line is accepted")
    (assert-no-leaks! "malformed audits" (json/generate-string @*audits*) world-sentinels)))

(deftest setup-expiry-enforces-exact-second-and-state-precedence
  (let [setup-req (fn [account-id stp]
                    (auth-line {"operation" "calendar.calendarList.list" "access" "setup"
                                "accountId" account-id "calendarId" nil "setup" stp}))]
    (testing "just before expiresAt is allowed; at exact expiresAt is setup_expired"
      (set-clock! (Instant/parse "2026-12-22T10:01:59.500Z"))
      (is (= "allow" (get (call! (setup-req "acct_caseypersonalaaaaaaaaaaaaa" "stp_caseypersonalopenaaaaaaaa")) "decision")))
      (set-clock! (Instant/parse "2026-12-22T10:02:00Z"))
      (is (= {"decision" "deny" "reason" "setup_expired"}
             (call! (setup-req "acct_caseypersonalaaaaaaaaaaaaa" "stp_caseypersonalopenaaaaaaaa")))))
    (testing "already reported session past its expiry answers setup, not setup_expired"
      (set-clock! (Instant/parse "2026-12-22T10:05:00Z"))
      (is (= {"decision" "deny" "reason" "setup"}
             (call! (setup-req "acct_caseyclubaaaaaaaaaaaaaaaaa" "stp_caseyclubreportedaaaaaaaa")))))
    (testing "foreign member or link on an expired session answers setup, not setup_expired"
      (set-clock! (Instant/parse "2026-12-22T10:05:00Z"))
      (is (= {"decision" "deny" "reason" "setup"}
             (call! (setup-req "acct_caseypersonalaaaaaaaaaaaaa" "stp_caseysharedexpiredaaaaaaa")))))))

(deftest cached-token-still-enforces-grant-changes-before-and-during-recheck
  (testing "warm the cache with an allow"
    (is (= "allow" (get (call! (auth-line)) "decision")))
    (is (= 1 (count (fake-google/calls *google* :refresh)))))
  (testing "a grant change while the token is cached stops the next call before refresh"
    (apply-change! {:op "setRole" :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa" :accessRole "reader"})
    (is (= {"decision" "deny" "reason" "access"}
           (call! (auth-line {"operation" "calendar.events.insert" "access" "edit"}))))
    (is (= "allow" (get (call! (auth-line)) "decision")))
    (is (= 1 (count (fake-google/calls *google* :refresh)))))
  (testing "a grant change landing between check and recheck with a cached token answers stale"
    (let [real connections/link-credential
          deselected? (atom false)]
      (with-redefs [connections/link-credential
                    (fn [& args]
                      (when (compare-and-set! deselected? false true)
                        (apply-change! {:op         "deselect"
                                        :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                                        :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"}))
                      (apply real args))]
        (is (= {"decision" "deny" "reason" "stale"} (call! (auth-line))))
        (is (= "stale" (:reason (latest-auth-audit))))
        (is (= 1 (count (fake-google/calls *google* :refresh))) "cached token needed no new refresh"))))
  (testing "real picker selection changes via :google/select take effect immediately"
    (let [shared-line (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                                  "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"
                                  "operation" "calendar.events.insert"
                                  "access" "edit"})]
      (is (= "allow" (get (call! shared-line) "decision")))
      (save-selections! "casey" "acct_caseysharedaaaaaaaaaaaaaaa"
                        [{:calendar-id "cal_familyaaaaaaaaaaaaaaaaaaab"
                          :name "Family" :access-role "writer" :access "read"}])
      (is (= {"decision" "deny" "reason" "access"} (call! shared-line)))
      (is (= "allow" (get (call! (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                                             "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"})) "decision")))
      (save-selections! "casey" "acct_caseysharedaaaaaaaaaaaaaaa" [])
      (is (= {"decision" "deny" "reason" "forbidden"}
             (call! (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                                "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"}))))))
  (testing "an expired cached token refreshes again on the next authorization"
    (advance! (Duration/ofMinutes 59))
    (is (= "allow" (get (call! (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                                           "calendarId" nil
                                           "operation" "calendar.calendarList.list"
                                           "access" "setup"
                                           "setup" (:setup (setup/open! *reg* "casey" "acct_caseysharedaaaaaaaaaaaaaaa"))}))
                        "decision")))
    (is (= 3 (count (fake-google/calls *google* :refresh))))))

(deftest a-2s-supplied-deadline-bounds-reader-waits-slow-reads-refresh-and-writer-waits
  (testing "passed deadline does no work and audits pre-attribution timeout"
    (let [release (hold-readers!)]
      (try
        (let [started (System/nanoTime)]
          (is (= {"decision" "deny" "reason" "timeout"} (call! (auth-line) Duration/ZERO)))
          (is (< (millis-since started) 200)))
        (finally (release))))
    (is (= {:decision "deny" :reason "timeout" :delivery "not_started"} (latest-auth-audit)))
    (is (= [] (fake-google/calls *google* :refresh))))

  (testing "all store readers held past a 2 s deadline answers timeout at 2 s"
    (let [release (hold-readers!)]
      (try
        (let [started (System/nanoTime)
              ans (call! (auth-line) (Duration/ofSeconds 2))
              elapsed (millis-since started)]
          (is (= {"decision" "deny" "reason" "timeout"} ans))
          (is (<= 1800 elapsed 2600) (str "elapsed ms: " elapsed)))
        (finally (release))))
    (is (= "timeout" (:reason (latest-auth-audit))))
    (is (= [] (fake-google/calls *google* :refresh)))
    (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*))) "no reader leaked"))

  (testing "a slow read during check never outlives the supplied deadline"
    (let [real store/read
          slow-read (fn [& args] (Thread/sleep 800) (apply real args))
          started (System/nanoTime)
          ans (with-redefs [store/read slow-read]
                (call! (auth-line) (Duration/ofMillis 250)))
          elapsed (millis-since started)]
      (is (= {"decision" "deny" "reason" "timeout"} ans))
      (is (< elapsed 550) (str "elapsed ms: " elapsed))))

  (testing "a slow refresh past a 2 s deadline answers timeout at 2 s and fills the cache for the next call"
    (let [release (latch)]
      (fake-google/script! *google* :refresh (fn [_] (await! release) :ok))
      (let [started (System/nanoTime)
            ans (call! (auth-line) (Duration/ofSeconds 2))
            elapsed (millis-since started)]
        (is (= {"decision" "deny" "reason" "timeout"} ans))
        (is (<= 1800 elapsed 2600) (str "elapsed ms: " elapsed))
        (is (= "timeout" (:reason (latest-auth-audit)))))
      (.countDown release)
      (is (eventually #(contains? @(:tokens *coord*) 1)) "late refresh fills cache")
      (is (= "allow" (get (call! (auth-line) (Duration/ofSeconds 2)) "decision")))
      (is (= 1 (count (fake-google/calls *google* :refresh))))))

  (testing "store writer held past the deadline during recheck answers timeout and never audits allow"
    (let [release (hold-writer!)
          started (System/nanoTime)
          ans (call! (auth-line) (Duration/ofMillis 300))
          elapsed (millis-since started)]
      (is (= {"decision" "deny" "reason" "timeout"} ans))
      (is (< elapsed 700) (str "elapsed ms: " elapsed))
      (release)
      (is (= {:decision "deny" :reason "timeout"}
             (select-keys (latest-auth-audit) [:decision :reason])))))

  (testing "a refresh queued behind a held subject lock past its deadline never calls Google"
    (let [shared-line (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                                  "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"})
          before (count (fake-google/calls *google* :refresh))
          release (hold-writer!)
          {:keys [location cookie]} (coordinator/start-consent! *coord* {:member "viki" :intent "add"})
          consent (future (coordinator/finish-consent! *coord*
                                                       {:member "viki"
                                                        :actor  "viki@example.test"
                                                        :cookie cookie
                                                        :params (fake-google/consent! *google* location "100000000000000000002")}))]
      (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))) "consent holds the subject lock")
      (let [started (System/nanoTime)
            ans (call! shared-line (Duration/ofMillis 300))
            elapsed (millis-since started)]
        (is (= {"decision" "deny" "reason" "timeout"} ans))
        (is (< elapsed 700) (str "elapsed ms: " elapsed)))
      (release)
      (is (= "already_linked" (:outcome (deref consent 5000 ::hung))))
      (Thread/sleep 200)
      (is (= before (count (fake-google/calls *google* :refresh))) "abandoned queued refresh never reached Google"))))

(deftest store-failures-answer-unavailable-and-log-only-the-exception-class
  (let [expected-audit {:operation  "calendar.events.list"
                        :definition "google-calendar-casey"
                        :member     "casey"
                        :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                        :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
                        :decision   "deny"
                        :reason     "unavailable"
                        :delivery   "unknown"}]
    (testing "failure during check audits deny/unavailable when audit is writable"
      (let [db (sq/open (:path *store*))]
        (sq/execute! db "alter table google_link rename to google_link_away")
        (try
          (is (= {"decision" "deny" "reason" "unavailable"} (call! (auth-line))))
          (is (= [expected-audit] (auth-audits)))
          (finally
            (sq/execute! db "alter table google_link_away rename to google_link")
            (sq/close! db)))))
    (testing "failure during recheck rollback still audits deny/unavailable when audit is writable"
      (let [db-path (:path *store*)]
        (fake-google/script! *google* :refresh
                             (fn [_]
                               (let [db (sq/open db-path)]
                                 (try
                                   (sq/execute! db "alter table google_selection rename to google_selection_away")
                                   (finally (sq/close! db))))
                               :ok))
        (try
          (is (= {"decision" "deny" "reason" "unavailable"} (call! (auth-line))))
          (is (= [expected-audit expected-audit] (auth-audits)))
          (finally
            (let [db (sq/open db-path)]
              (sq/execute! db "alter table google_selection_away rename to google_selection")
              (sq/close! db))))))
    (let [log (str *log*)
          audits-text (json/generate-string (auth-audits))]
      (is (= 2 (count (re-seq #"authorize: store failed: ExceptionInfo" log))))
      (assert-no-leaks! "error log" log (concat world-sentinels ["acct_" "cal_" "google_link" "google_selection" "casey"]))
      (assert-no-leaks! "failure audits" audits-text (concat world-sentinels ["google_link" "google_selection" "ExceptionInfo"])))))

(deftest delayed-outer-commit-and-recheck-timeout-keep-immutable-policy
  (is (= "allow" (get (call! (auth-line)) "decision")))
  (flush-writer!)

  (testing "batched outer commit delayed past caller deadline withholds bearer, preserves immutable allow, and records not_started"
    (let [before (count (auth-audits))
          hold-1-entered (latch)
          hold-1-release (latch)
          hold-2-entered (latch)
          hold-2-release (latch)
          recheck-done (latch)
          real-auth connections/authorization
          calls (atom 0)
          hold-1 (store/submit! *store* {:command ::hold :entered hold-1-entered :release hold-1-release})]
      (is (await! hold-1-entered))
      (with-redefs [connections/authorization
                    (fn [& args]
                      (let [res (apply real-auth args)]
                        (when (= 2 (swap! calls inc))
                          (.countDown recheck-done))
                        res))]
        (let [caller (future (call! (auth-line) (Duration/ofMillis 200)))]
          (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*))))
              "decision command queued behind first writer hold")
          (let [hold-2 (store/submit! *store* {:command ::hold :entered hold-2-entered :release hold-2-release})]
            (.countDown hold-1-release)
            (is (await! recheck-done) "recheck evaluated grant before outer commit")
            (is (await! hold-2-entered) "same writer transaction held open before outer commit")
            (let [started (System/nanoTime)
                  ans (deref caller 2000 ::hung)]
              (is (= {"decision" "deny" "reason" "timeout"} ans))
              (is (< (millis-since started) 600)))
            (.countDown hold-2-release)
            (deref hold-1 5000 nil)
            (deref hold-2 5000 nil))))
      (let [added (subvec (auth-audits) before)]
        (is (= 1 (count added)) "no competing denial emitted after submission")
        (is (= {:decision "allow" :reason nil :delivery "not_started"}
               (select-keys (first added) [:decision :reason :delivery]))
            "policy stays allow and local delivery records not_started"))))

  (testing "recheck stalled inside grant query past caller deadline chooses immutable timeout once"
    (let [before (count (auth-audits))
          entered (latch)
          release (latch)
          real-auth connections/authorization
          calls (atom 0)]
      (with-redefs [connections/authorization
                    (fn [& args]
                      (when (= 2 (swap! calls inc))
                        (.countDown entered)
                        (await! release))
                      (apply real-auth args))]
        (let [caller (future (call! (auth-line) (Duration/ofMillis 150)))]
          (is (await! entered))
          (is (= {"decision" "deny" "reason" "timeout"} (deref caller 2000 ::hung)))
          (.countDown release)))
      (let [added (subvec (auth-audits) before)]
        (is (= 1 (count added)))
        (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
               (select-keys (first added) [:decision :reason :delivery]))))))

  (testing "recheck finishing right as clock crosses deadline still audits immutable timeout once"
    (let [before (count (auth-audits))
          offset *offset*
          real-auth connections/authorization
          calls (atom 0)]
      (with-redefs [connections/authorization
                    (fn [& args]
                      (let [res (apply real-auth args)]
                        (when (= 2 (swap! calls inc))
                          (swap! offset #(.plus ^Duration % (Duration/ofSeconds 3))))
                        res))]
        (is (= {"decision" "deny" "reason" "timeout"} (call! (auth-line) (Duration/ofSeconds 2)))))
      (let [added (subvec (auth-audits) before)]
        (is (= 1 (count added)))
        (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
               (select-keys (first added) [:decision :reason :delivery])))))))

(deftest check-bounds-workers-reevaluates-deadlines-and-recovers-under-pressure
  (testing "delayed worker dispatch past deadline runs no store read, query or refresh"
    (let [before-audits (count (auth-audits))
          entered (latch)
          release (latch)
          store-reads (atom 0)
          queries (atom 0)
          real-run @#'authorize/run-check
          real-read store/read
          real-auth connections/authorization]
      (with-redefs [authorize/run-check (fn [& args]
                                          (.countDown entered)
                                          (await-uninterruptibly! release)
                                          (apply real-run args))
                    store/read (fn [& args] (swap! store-reads inc) (apply real-read args))
                    connections/authorization (fn [& args] (swap! queries inc) (apply real-auth args))]
        (let [started (System/nanoTime)
              ans (call! (auth-line) (Duration/ofMillis 80))]
          (is (= {"decision" "deny" "reason" "timeout"} ans))
          (is (< (millis-since started) 350))
          (.countDown release)))
      (is (eventually #(= (:limit (check-pool-stats)) (:available (check-pool-stats)))) "worker slot returned")
      (is (= 0 @store-reads) "late worker never entered store/read")
      (is (= 0 @queries) "late worker never queried SQLite")
      (is (= [] (fake-google/calls *google* :refresh)))
      (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*))))
      (is (= [{:decision "deny" :reason "timeout"}]
             (mapv #(select-keys % [:decision :reason]) (subvec (auth-audits) before-audits))))))

  (testing "delayed worker dispatch re-evaluates remaining wait budget instead of stale caller wait"
    (let [seen-waits (atom [])
          real-run @#'authorize/run-check
          real-read store/read
          release (hold-readers!)]
      (try
        (with-redefs [authorize/run-check (fn [& args]
                                            (Thread/sleep 120)
                                            (apply real-run args))
                      store/read (fn [s ^Duration w f]
                                   (swap! seen-waits conj (.toMillis w))
                                   (real-read s w f))]
          (is (= {"decision" "deny" "reason" "timeout"} (call! (auth-line) (Duration/ofMillis 260)))))
        (finally (release)))
      (is (eventually #(= (:limit (check-pool-stats)) (:available (check-pool-stats)))))
      (is (= 1 (count @seen-waits)))
      (is (< (first @seen-waits) 180) (str "expected re-evaluated wait < 180ms, got " @seen-waits))))

  (testing "all readers held under burst pressure runs no late queries and leaves ordinary decisions fast"
    (let [before-audits (count (auth-audits))
          queries (atom 0)
          real-auth connections/authorization
          release (hold-readers!)]
      (try
        (with-redefs [connections/authorization (fn [& args] (swap! queries inc) (apply real-auth args))]
          (let [started (System/nanoTime)
                callers (doall (repeatedly 12 #(future (call! (auth-line) (Duration/ofMillis 180)))))]
            (is (every? #(= {"decision" "deny" "reason" "timeout"} (deref % 2000 ::hung)) callers))
            (is (< (millis-since started) 700)))
          (let [d-start (System/nanoTime)
                decision (deref (future (store/write! *store* {:command :decide :request ordinary-decide-request}))
                                1000 ::hung)]
            (is (map? decision) "ordinary decide answers while all readers are held")
            (is (< (millis-since d-start) 250))))
        (finally (release)))
      (is (eventually #(= (:limit (check-pool-stats)) (:available (check-pool-stats)))))
      (Thread/sleep 50)
      (is (= 0 @queries) "released readers triggered no late queries")
      (is (= [] (fake-google/calls *google* :refresh)))
      (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*))))
      (is (= 12 (count (subvec (auth-audits) before-audits))))
      (is (every? #(= {:decision "deny" :reason "timeout"} (select-keys % [:decision :reason]))
                  (subvec (auth-audits) before-audits)))))

  (testing "reader acquired after clock crosses deadline runs no query and returns reader"
    (let [queries (atom 0)
          offset *offset*
          real-read store/read
          real-auth connections/authorization]
      (with-redefs [store/read (fn [s w f]
                                 (real-read s w (fn [db]
                                                  (swap! offset #(.plus ^Duration % (Duration/ofSeconds 3)))
                                                  (f db))))
                    connections/authorization (fn [& args] (swap! queries inc) (apply real-auth args))]
        (is (= {"decision" "deny" "reason" "timeout"} (call! (auth-line) (Duration/ofSeconds 2)))))
      (is (eventually #(= (:limit (check-pool-stats)) (:available (check-pool-stats)))))
      (is (= 0 @queries) "post-acquire deadline check prevented late SQLite query")
      (is (= [] (fake-google/calls *google* :refresh)))
      (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*))))))

  (testing "stalled active reads with repeated deadline pressure cap workers, preserve a reader and ordinary decides, and recover"
    (let [{:keys [limit]} (check-pool-stats)
          before-audits (count (auth-audits))
          entered (CountDownLatch. limit)
          release (latch)
          active (atom 0)
          peak (atom 0)
          real-auth connections/authorization]
      (with-redefs [connections/authorization
                    (fn [& args]
                      (let [n (swap! active inc)]
                        (swap! peak max n))
                      (.countDown entered)
                      (try
                        (await-uninterruptibly! release)
                        (apply real-auth args)
                        (finally (swap! active dec))))]
        (let [stalled (doall (repeatedly limit #(future (call! (auth-line) (Duration/ofMillis 120)))))]
          (is (await! entered) "bounded worker slots saturated by stalled active reads")
          (is (every? #(= {"decision" "deny" "reason" "timeout"} (deref % 2000 ::hung)) stalled))
          (let [seq-results (mapv (fn [_] (call! (auth-line) (Duration/ofMillis 25))) (range 12))
                par-callers (doall (repeatedly 8 #(future (call! (auth-line) (Duration/ofMillis 25)))))
                par-results (mapv #(deref % 2000 ::hung) par-callers)]
            (is (every? #(= {"decision" "deny" "reason" "timeout"} %) (concat seq-results par-results))))
          (is (= limit @peak) "stalled reads spawned no replacement workers beyond bound")
          (is (= limit @active) "only the original stalled workers remain active")
          (is (pos? (.size ^LinkedBlockingQueue (:pool *store*)))
              "at least one reader stays free while check workers are stalled")
          (let [d-start (System/nanoTime)
                decisions (mapv #(deref % 1000 ::hung)
                                (doall (repeatedly 5 #(future (store/write! *store* {:command :decide :request ordinary-decide-request})))))]
            (is (every? map? decisions) "ordinary decisions are not starved")
            (is (< (millis-since d-start) 300)))
          (is (= [] (fake-google/calls *google* :refresh)))
          (.countDown release)))
      (is (eventually #(and (zero? @active)
                            (= limit (:available (check-pool-stats)))
                            (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*)))))
          "all stalled workers unwound with zero leaked slots or readers")
      (is (= [] (fake-google/calls *google* :refresh)) "unwound stalled reads triggered no provider calls")
      (let [added (subvec (auth-audits) before-audits)]
        (is (= (+ limit 20) (count added)))
        (is (every? #(= {:decision "deny" :reason "timeout"} (select-keys % [:decision :reason])) added)))
      (is (= "allow" (get (call! (auth-line) (Duration/ofSeconds 2)) "decision")) "recovery succeeds after stall")
      (is (= {:decision "allow" :reason nil} (select-keys (latest-auth-audit) [:decision :reason]))))))

(deftest no-sensitive-values-enter-audit-logs-or-the-database-file
  (let [all-sentinels (concat world-sentinels ["stp_caseypersonalopenaaaaaaaa" "fixture-grant-"])]
    (is (= "allow" (get (call! (auth-line)) "decision")))
    (is (= "allow" (get (call! (auth-line {"operation" "calendar.calendarList.list" "access" "setup"
                                           "calendarId" nil "setup" "stp_caseypersonalopenaaaaaaaa"}))
                        "decision")))
    (fake-google/script! *google* :refresh (constantly :rotate))
    (advance! (Duration/ofHours 1))
    (is (= "allow" (get (call! (auth-line)) "decision")))
    (fake-google/script! *google* :refresh (constantly :invalid-grant))
    (is (= {"decision" "deny" "reason" "reconnect_required"}
           (call! (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                              "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"}))))
    (flush-writer!)
    (let [all-tokens (map str/lower-case (concat (fake-google/tokens *google*)
                                                 (map :bearer (vals (:tokens overlay)))))
          access-tokens (map str/lower-case (concat (filter #(str/starts-with? % "fake-access")
                                                            (fake-google/tokens *google*))
                                                    (map :bearer (vals (:tokens overlay)))))
          audits-text (json/generate-string (read store/audit {} 100))]
      (is (pos? (count access-tokens)) "positive control: access tokens were issued")
      (is (some #(str/includes? (str/lower-case (json/generate-string (call! (auth-line)))) %) access-tokens)
          "positive control: allow answer carries the bearer")
      (assert-no-leaks! "all audit rows" audits-text (concat all-sentinels all-tokens))
      (assert-no-leaks! "stderr log" (str *log*) (concat all-sentinels all-tokens))
      (let [db (sq/open (:path *store*))]
        (sq/query db "pragma wal_checkpoint(truncate)")
        (sq/close! db))
      (let [db-text (str/join (for [f [(:path *store*) (str (:path *store*) "-wal")]
                                    :when (fs/exists? f)]
                                (String. ^bytes (fs/read-all-bytes f) "ISO-8859-1")))]
        (assert-no-leaks! "database file and WAL" db-text access-tokens)))))

(defn- with-trigger [sql drop-sql f]
  (let [db (sq/open (:path *store*))]
    (sq/execute! db sql)
    (try
      (f)
      (finally
        (sq/execute! db drop-sql)
        (sq/close! db)))))

(defn- run-on-thread [f]
  (let [res (promise)
        t (Thread.
           ^Runnable
           (bound-fn []
             (deliver res
                      (try
                        {:value (f) :interrupted? (.isInterrupted (Thread/currentThread))}
                        (catch Throwable e
                          {:thrown (.getName (class e))
                           :interrupted? (.isInterrupted (Thread/currentThread))})))))]
    {:thread t :result res}))

(deftest durable-audit-required-before-issuing-bearer
  (testing "warm cache fails closed when SQLite rejects audit inserts"
    (is (= "allow" (get (call! (auth-line)) "decision")))
    (let [before (count (auth-audits))]
      (with-trigger
        "create trigger reject_audit_ins before insert on audit begin select raise(abort, 'audit-secret-trigger'); end"
        "drop trigger if exists reject_audit_ins"
        #(is (= {"decision" "deny" "reason" "unavailable"} (call! (auth-line)))))
      (is (= before (count (auth-audits))) "no audit row written when insert rejected")
      (is (= 1 (count (re-seq #"authorize: store failed: ExceptionInfo" (str *log*)))))
      (assert-no-leaks! "insert failure log" (str *log*) (concat world-sentinels ["audit-secret-trigger"]))))

  (testing "outer SQLite commit failure after savepoint insert releases no bearer and leaves no row"
    (let [before (count (auth-audits))
          real-execute sq/execute!
          failed? (atom false)
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))]
      (with-redefs [sq/execute!
                    (fn [conn sql]
                      (if (and (= "commit" sql) (compare-and-set! failed? false true))
                        (throw (ex-info "outer-commit-secret-boom" {:kind :outer}))
                        (real-execute conn sql)))]
        (let [res (authorize/authorize-request! owner (auth-line))]
          (is (= :persistence-failed (:status res)))
          (is (= {"decision" "deny" "reason" "unavailable"} (:answer res)))
          (is (nil? (get-in res [:answer "bearer"])))
          (is (false? (:persisted? res)))
          (is (nil? (:audit-id res)))))
      (is (= {:updated? false :delivery "unknown" :error "unavailable"}
             (authorize/record-delivery! owner :not_started))
          "delivery update after failed outer commit does not touch any row")
      (is (= before (count (auth-audits))) "rolled-back outer transaction left zero audit rows")
      (assert-no-leaks! "outer commit failure log" (str *log*) (concat world-sentinels ["outer-commit-secret-boom"]))))

  (testing "SQLite update trigger allows single immutable policy insert while delivery update stays unknown"
    (let [before (count (auth-audits))]
      (with-trigger
        "create trigger reject_audit_upd before update on audit begin select raise(abort, 'update-secret-trigger'); end"
        "drop trigger if exists reject_audit_upd"
        (fn []
          (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
                res (authorize/authorize-request! owner (auth-line))]
            (is (= :decided (:status res)))
            (is (= "allow" (get-in res [:answer "decision"])))
            (is (string? (get-in res [:answer "bearer"])))
            (is (= {:updated? false :delivery "unknown" :error "unavailable"}
                   (authorize/record-delivery! owner :frame_written)))
            (is (= {:updated? false :delivery "unknown" :error "unavailable"}
                   (authorize/record-delivery! owner :not_started)))
            (let [added (subvec (auth-audits) before)]
              (is (= [{:decision "allow" :reason nil :delivery "unknown"}]
                     (mapv #(select-keys % [:decision :reason :delivery]) added)))))))
      (is (pos? (count (re-seq #"authorize: delivery update failed: ExceptionInfo" (str *log*)))))
      (assert-no-leaks! "update failure log" (str *log*) (concat world-sentinels ["update-secret-trigger"]))))

  (testing "grant change between acquire and serialized decide answers stale and never audits allow"
    (let [before (count (auth-audits))
          real-submit store/submit!
          deselected? (atom false)]
      (with-redefs [store/submit!
                    (fn [st cmd]
                      (when (and (= :authorization/decide (:command cmd))
                                 (compare-and-set! deselected? false true))
                        (apply-change! {:op         "deselect"
                                        :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                                        :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"}))
                      (real-submit st cmd))]
        (is (= {"decision" "deny" "reason" "stale"} (call! (auth-line)))))
      (let [added (subvec (auth-audits) before)]
        (is (= [{:decision "deny" :reason "stale" :delivery "unknown"}]
               (mapv #(select-keys % [:decision :reason :delivery]) added))))
      (apply-change! {:op "select" :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
                      :name "Family" :accessRole "owner" :access "edit"})))

  (testing "delayed outer commit with blocked delivery update keeps immutable allow as unknown"
    (let [before (count (auth-audits))
          decide-submitted (latch)
          hold-1-entered (latch)
          hold-1-release (latch)
          hold-2-entered (latch)
          hold-2-release (latch)
          real-submit store/submit!
          hold-1 (atom nil)
          hold-2 (atom nil)]
      (with-trigger
        "create trigger reject_delayed_upd before update on audit begin select raise(abort, 'delayed-upd-secret'); end"
        "drop trigger if exists reject_delayed_upd"
        (fn []
          (with-redefs [store/submit!
                        (fn [st cmd]
                          (if (= :authorization/decide (:command cmd))
                            (let [h1 (real-submit st {:command ::hold :entered hold-1-entered :release hold-1-release})]
                              (reset! hold-1 h1)
                              (await! hold-1-entered)
                              (let [p (real-submit st cmd)
                                    h2 (real-submit st {:command ::hold :entered hold-2-entered :release hold-2-release})]
                                (reset! hold-2 h2)
                                (.countDown decide-submitted)
                                (.countDown hold-1-release)
                                p))
                            (real-submit st cmd)))]
            (let [caller (future (call! (auth-line) (Duration/ofMillis 200)))]
              (is (await! decide-submitted))
              (is (await! hold-2-entered) "outer transaction held open before commit")
              (is (= {"decision" "deny" "reason" "timeout"} (deref caller 2000 ::hung)))
              (.countDown hold-2-release)
              (deref @hold-1 5000 nil)
              (deref @hold-2 5000 nil)))
          (let [added (subvec (auth-audits) before)]
            (is (= [{:decision "allow" :reason nil :delivery "unknown"}]
                   (mapv #(select-keys % [:decision :reason :delivery]) added))))))
      (assert-no-leaks! "delayed update failure log" (str *log*) (concat world-sentinels ["delayed-upd-secret"]))))

  (testing "recovery succeeds once audit writes work again"
    (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))]
      (is (= "allow" (get-in res [:answer "decision"])))
      (is (= {:updated? true :delivery "frame_written" :audit-id (:audit-id res)}
             (authorize/record-delivery! owner :frame_written)))
      (is (= {:decision "allow" :reason nil :delivery "frame_written"}
             (select-keys (latest-auth-audit) [:decision :reason :delivery]))))))

(deftest interrupted-caller-returns-timeout-audits-once-and-restores-interrupt
  (testing "pre-interrupted caller returns timeout, audits once, and restores interrupt"
    (let [before (count (auth-audits))
          {:keys [^Thread thread result]}
          (run-on-thread (fn []
                           (.interrupt (Thread/currentThread))
                           (call! (auth-line))))]
      (.start thread)
      (let [out (deref result 5000 ::hung)]
        (.join thread 5000)
        (is (= {:value {"decision" "deny" "reason" "timeout"} :interrupted? true} out)))
      (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))
      (is (= [] (fake-google/calls *google* :refresh)))))

  (testing "interrupted caller during await-check returns timeout, audits once, and restores interrupt"
    (let [before (count (auth-audits))
          entered (latch)
          release (latch)
          real-auth connections/authorization
          {:keys [^Thread thread result]} (run-on-thread #(call! (auth-line)))]
      (with-redefs [connections/authorization
                    (fn [& args]
                      (.countDown entered)
                      (await-uninterruptibly! release)
                      (apply real-auth args))]
        (.start thread)
        (is (await! entered))
        (.interrupt thread)
        (let [out (deref result 5000 ::hung)]
          (.countDown release)
          (.join thread 5000)
          (is (= {:value {"decision" "deny" "reason" "timeout"} :interrupted? true} out))))
      (is (eventually #(= (:limit (check-pool-stats)) (:available (check-pool-stats)))))
      (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))))

  (testing "watchdog expire-request! winning during reader check preserves caller interrupt without duplicate audit"
    (let [before (count (auth-audits))
          entered (latch)
          release (latch)
          real-auth connections/authorization
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          {:keys [^Thread thread result]}
          (run-on-thread #(authorize/authorize-request! owner (auth-line)))]
      (with-redefs [connections/authorization
                    (fn [& args]
                      (.countDown entered)
                      (await-uninterruptibly! release)
                      (apply real-auth args))]
        (.start thread)
        (is (await! entered))
        (let [exp (authorize/expire-request! owner)]
          (is (= {:won? true :status :decided :decision "deny" :reason "timeout" :answer nil :persisted? :pending :delivery "unknown"}
                 (select-keys exp [:won? :status :decision :reason :answer :persisted? :delivery]))))
        (.interrupt thread)
        (let [out (deref result 5000 ::hung)]
          (.countDown release)
          (.join thread 5000)
          (is (= {:interrupted? true
                  :value        {:status     :already-decided
                                 :decision   nil
                                 :reason     nil
                                 :answer     nil
                                 :audit-id   nil
                                 :persisted? nil
                                 :delivery   "unknown"}}
                 out))))
      (is (eventually #(= (:limit (check-pool-stats)) (:available (check-pool-stats)))))
      (is (:updated? (authorize/record-delivery! owner :not_started)))
      (is (= [] (fake-google/calls *google* :refresh)))
      (is (= [{:operation  "calendar.events.list"
               :definition "google-calendar-casey"
               :member     "casey"
               :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
               :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
               :decision   "deny"
               :reason     "timeout"
               :delivery   "not_started"}]
             (subvec (auth-audits) before)))))

  (testing "interrupted caller waiting in acquire-slot returns timeout, audits once, and restores interrupt"
    (let [{:keys [limit]} (check-pool-stats)
          before (count (auth-audits))
          entered (CountDownLatch. limit)
          release (latch)
          real-auth connections/authorization]
      (with-redefs [connections/authorization
                    (fn [& args]
                      (.countDown entered)
                      (await-uninterruptibly! release)
                      (apply real-auth args))]
        (let [holders (doall (repeatedly limit #(future (call! (auth-line) (Duration/ofMillis 120)))))]
          (is (await! entered))
          (let [{:keys [^Thread thread result]} (run-on-thread #(call! (auth-line) (Duration/ofSeconds 2)))]
            (.start thread)
            (Thread/sleep 40)
            (.interrupt thread)
            (let [out (deref result 5000 ::hung)]
              (.join thread 5000)
              (is (= {:value {"decision" "deny" "reason" "timeout"} :interrupted? true} out))))
          (is (every? #(= {"decision" "deny" "reason" "timeout"} (deref % 2000 ::hung)) holders))
          (.countDown release)))
      (is (eventually #(= (:limit (check-pool-stats)) (:available (check-pool-stats)))))
      (let [added (subvec (auth-audits) before)]
        (is (= (inc limit) (count added)))
        (is (every? #(= {:decision "deny" :reason "timeout"} (select-keys % [:decision :reason])) added)))))

  (testing "interrupted caller during access-token returns timeout, audits once, and restores interrupt"
    (let [before (count (auth-audits))
          entered (latch)
          release (latch)
          {:keys [^Thread thread result]} (run-on-thread #(call! (auth-line)))]
      (fake-google/script! *google* :refresh
                           (fn [_]
                             (.countDown entered)
                             (await! release)
                             :ok))
      (.start thread)
      (is (await! entered))
      (.interrupt thread)
      (let [out (deref result 5000 ::hung)]
        (.countDown release)
        (.join thread 5000)
        (is (= {:value {"decision" "deny" "reason" "timeout"} :interrupted? true} out)))
      (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))))

  (testing "interrupted caller waiting for serialized decide commit withholds bearer, records not_started, never rewrites policy, and restores interrupt"
    (is (= "allow" (get (call! (auth-line)) "decision")))
    (testing "writer commits allow before deadline after caller interrupted"
      (let [before (count (auth-audits))
            release (hold-writer!)
            {:keys [^Thread thread result]} (run-on-thread #(call! (auth-line) (Duration/ofSeconds 2)))]
        (.start thread)
        (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))))
        (.interrupt thread)
        (let [out (deref result 5000 ::hung)]
          (release)
          (.join thread 5000)
          (is (= {:value {"decision" "deny" "reason" "timeout"} :interrupted? true} out)))
        (is (= [{:decision "allow" :reason nil :delivery "not_started"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))))

    (testing "writer unblocks after deadline expires following interrupt"
      (let [before (count (auth-audits))
            release (hold-writer!)
            {:keys [^Thread thread result]} (run-on-thread #(call! (auth-line) (Duration/ofMillis 200)))]
        (.start thread)
        (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))))
        (.interrupt thread)
        (let [out (deref result 5000 ::hung)]
          (advance! (Duration/ofSeconds 1))
          (release)
          (.join thread 5000)
          (is (= {:value {"decision" "deny" "reason" "timeout"} :interrupted? true} out)))
        (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before)))))))

  (testing "refuse! on an interrupted thread queues audit and preserves interrupt"
    (let [before (count (auth-audits))
          {:keys [^Thread thread result]}
          (run-on-thread (fn []
                           (.interrupt (Thread/currentThread))
                           (authorize/refuse! (env) "peer")))]
      (.start thread)
      (let [out (deref result 5000 ::hung)]
        (.join thread 5000)
        (is (= {:value {"decision" "deny" "reason" "peer"} :interrupted? true} out)))
      (is (= [{:decision "deny" :reason "peer" :delivery "unknown"}]
             (subvec (auth-audits) before))))))

(deftest one-owner-api-controls-allow-deny-refusals-expiry-and-delivery
  (testing "allow path commits durable policy with unknown delivery before returning bearer, then records frame_written once"
    (let [before (count (auth-audits))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
                                        {:remaining-ns (constantly (.toNanos (Duration/ofSeconds 2)))})
          res (authorize/authorize-request! owner (auth-line))
          committed-before-delivery (first (read store/audit {:kind "authorization"} 1))]
      (is (= :decided (:status res)))
      (is (= "allow" (:decision res)))
      (is (string? (get-in res [:answer "bearer"])))
      (is (true? (:persisted? res)))
      (is (= (:id committed-before-delivery) (:audit-id res)))
      (is (= {:decision "allow" :reason nil :delivery "unknown"}
             (select-keys (:detail committed-before-delivery) [:decision :reason :delivery]))
          "allow audit row is already durably committed with delivery unknown before local write")
      (is (= {:updated? true :delivery "frame_written" :audit-id (:audit-id res)}
             (authorize/record-delivery! owner :frame_written)))
      (is (= {:updated? false :delivery "frame_written" :already-recorded? true}
             (authorize/record-delivery! owner :frame_written)))
      (is (= {:updated? false :delivery "frame_written" :error "already_set"}
             (authorize/record-delivery! owner :not_started))
          "settled delivery state cannot flip")
      (let [row-after (first (read store/audit {:kind "authorization"} 1))]
        (is (= (:audit-id res) (:id row-after)) "updated the exact same audit row")
        (is (= [{:decision "allow" :reason nil :delivery "frame_written"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before)))))))

  (testing "allow whose local write was never attempted records not_started without rewriting policy"
    (let [before (count (auth-audits))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))]
      (is (= :decided (:status res)))
      (is (= {:updated? true :delivery "not_started" :audit-id (:audit-id res)}
             (authorize/record-delivery! owner :not_started)))
      (is (= [{:decision "allow" :reason nil :delivery "not_started"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))))

  (testing "allow with ambiguous or partial write leaves delivery unknown"
    (let [before (count (auth-audits))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))]
      (is (= :decided (:status res)))
      (is (= {:updated? false :delivery "unknown"} (authorize/record-delivery! owner :unknown)))
      (is (= [{:decision "allow" :reason nil :delivery "unknown"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))))

  (testing "attributed deny path uses same owner and tracks local delivery on same row"
    (let [before (count (auth-audits))
          owner-1 (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          deny-line (auth-line {"calendarId" "cal_forgedaaaaaaaaaaaaaaaaaaaa"})
          r1 (authorize/authorize-request! owner-1 deny-line)
          owner-2 (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          r2 (authorize/authorize-request! owner-2 deny-line)]
      (is (= {:status :decided :decision "deny" :reason "not_found" :persisted? true :delivery "unknown"
              :answer {"decision" "deny" "reason" "not_found"}}
             (dissoc r1 :audit-id)))
      (is (= {:updated? true :delivery "frame_written" :audit-id (:audit-id r1)}
             (authorize/record-delivery! owner-1 :frame_written)))
      (is (= {:updated? true :delivery "not_started" :audit-id (:audit-id r2)}
             (authorize/record-delivery! owner-2 :not_started)))
      (is (= [{:decision "deny" :reason "not_found" :delivery "frame_written"}
              {:decision "deny" :reason "not_found" :delivery "not_started"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))))

  (testing "early refusal paths use same owner and track local delivery on same row"
    (let [before (count (auth-audits))
          o-peer (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          r-peer (authorize/refuse-request! o-peer "peer")
          o-busy (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          r-busy (authorize/refuse-request! o-busy "busy")
          o-malformed (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          r-malformed (authorize/authorize-request! o-malformed "not-json")]
      (is (= {"decision" "deny" "reason" "peer"} (:answer r-peer)))
      (is (= {"decision" "deny" "reason" "busy"} (:answer r-busy)))
      (is (= {"decision" "deny" "reason" "malformed"} (:answer r-malformed)))
      (is (:updated? (authorize/record-delivery! o-peer :frame_written)))
      (is (:updated? (authorize/record-delivery! o-busy :frame_written)))
      (is (:updated? (authorize/record-delivery! o-malformed :not_started)))
      (is (= [{:decision "deny" :reason "peer" :delivery "frame_written"}
              {:decision "deny" :reason "busy" :delivery "frame_written"}
              {:decision "deny" :reason "malformed" :delivery "not_started"}]
             (subvec (auth-audits) before))))

    (testing "early refusal and attributed deny handle insert and delivery update trigger failures cleanly"
      (let [before (count (auth-audits))]
        (with-trigger
          "create trigger reject_refusal_ins before insert on audit begin select raise(abort, 'refusal-ins-secret'); end"
          "drop trigger if exists reject_refusal_ins"
          (fn []
            (let [o (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
                  r (authorize/refuse-request! o "peer")]
              (is (= {"decision" "deny" "reason" "peer"} (:answer r)))
              (is (false? (:persisted? r)))
              (is (nil? (:audit-id r)))
              (is (= "unavailable" (:error r)))
              (is (= {:updated? false :delivery "unknown" :error "unavailable"}
                     (authorize/record-delivery! o :frame_written))))))
        (is (= before (count (auth-audits))))
        (with-trigger
          "create trigger reject_refusal_upd before update on audit begin select raise(abort, 'refusal-upd-secret'); end"
          "drop trigger if exists reject_refusal_upd"
          (fn []
            (let [o1 (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
                  r1 (authorize/refuse-request! o1 "peer")
                  o2 (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
                  r2 (authorize/authorize-request! o2 (auth-line {"calendarId" "cal_forgedaaaaaaaaaaaaaaaaaaaa"}))]
              (is (true? (:persisted? r1)))
              (is (true? (:persisted? r2)))
              (is (= {:updated? false :delivery "unknown" :error "unavailable"}
                     (authorize/record-delivery! o1 :frame_written)))
              (is (= {:updated? false :delivery "unknown" :error "unavailable"}
                     (authorize/record-delivery! o2 :not_started))))))
        (is (= [{:decision "deny" :reason "peer" :delivery "unknown"}
                {:decision "deny" :reason "not_found" :delivery "unknown"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))
        (assert-no-leaks! "refusal trigger logs" (str *log*) ["refusal-ins-secret" "refusal-upd-secret"]))))

  (testing "watchdog expire-request! before submission wins timeout and blocks competing decisions"
    (testing "pre-attribution expiry audits unattributed timeout once"
      (let [before (count (auth-audits))
            owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
            exp (authorize/expire-request! owner)
            late-refuse (authorize/refuse-request! owner "peer")
            late-auth (authorize/authorize-request! owner (auth-line))]
        (is (true? (:won? exp)))
        (is (nil? (:answer exp)) "no new write after observed expiry")
        (is (= :already-decided (:status late-refuse)))
        (is (= :already-decided (:status late-auth)))
        (is (nil? (:answer late-auth)))
        (is (:updated? (authorize/record-delivery! owner :not_started)))
        (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
               (subvec (auth-audits) before)))))

    (testing "post-attribution pre-submission expiry audits attributed timeout once and discards late bearer"
      (advance! (Duration/ofHours 1))
      (let [before (count (auth-audits))
            refresh-entered (latch)
            refresh-release (latch)
            owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))]
        (fake-google/script! *google* :refresh
                             (fn [_]
                               (.countDown refresh-entered)
                               (await! refresh-release)
                               :ok))
        (let [handler (future (authorize/authorize-request! owner (auth-line)))]
          (is (await! refresh-entered))
          (let [exp (authorize/expire-request! owner)]
            (is (true? (:won? exp)))
            (is (nil? (:answer exp)))
            (is (:updated? (authorize/record-delivery! owner :not_started))))
          (.countDown refresh-release)
          (let [hres (deref handler 5000 ::hung)]
            (is (= :already-decided (:status hres)))
            (is (nil? (:answer hres)) "discarded bearer after watchdog won pre-submission expiry")))
        (let [added (subvec (auth-audits) before)]
          (is (= 1 (count added)))
          (is (= {:operation  "calendar.events.list"
                  :definition "google-calendar-casey"
                  :member     "casey"
                  :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                  :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
                  :decision   "deny"
                  :reason     "timeout"
                  :delivery   "not_started"}
                 (first added)))))))

  (testing "watchdog expire-request! after submission does not substitute decision or emit competing denial"
    (testing "late allow after submission"
      (let [before (count (auth-audits))
            left (atom (.toNanos (Duration/ofSeconds 2)))
            hold-1-entered (latch)
            hold-1-release (latch)
            hold-2-entered (latch)
            hold-2-release (latch)
            recheck-done (latch)
            real-auth connections/authorization
            calls (atom 0)
            owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
                                          {:remaining-ns #(deref left)})
            hold-1 (store/submit! *store* {:command ::hold :entered hold-1-entered :release hold-1-release})]
        (is (await! hold-1-entered))
        (with-redefs [connections/authorization
                      (fn [& args]
                        (let [res (apply real-auth args)]
                          (when (= 2 (swap! calls inc))
                            (.countDown recheck-done))
                          res))]
          (let [handler (future (authorize/authorize-request! owner (auth-line)))]
            (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))))
            (let [hold-2 (store/submit! *store* {:command ::hold :entered hold-2-entered :release hold-2-release})]
              (.countDown hold-1-release)
              (is (await! recheck-done))
              (is (await! hold-2-entered))
              (reset! left 0)
              (is (= {:won? false :status :already-submitted}
                     (authorize/expire-request! owner))
                  "post-submission watchdog never substitutes a decision")
              (.countDown hold-2-release)
              (deref hold-1 5000 nil)
              (deref hold-2 5000 nil)
              (let [hres (deref handler 5000 ::hung)]
                (is (= :expired (:status hres)))
                (is (= "allow" (:decision hres)))
                (is (nil? (:answer hres)) "no bearer released after observed expiry")
                (is (:updated? (authorize/record-delivery! owner :not_started)))))))
        (let [added (subvec (auth-audits) before)]
          (is (= 1 (count added)))
          (is (= {:decision "allow" :reason nil :delivery "not_started"}
                 (select-keys (first added) [:decision :reason :delivery]))))))

    (testing "late denial after submission preserves immutable stale denial without competing timeout"
      (is (= "allow" (get (call! (auth-line)) "decision")))
      (let [before (count (auth-audits))
            left (atom (.toNanos (Duration/ofSeconds 2)))
            decide-submitted (latch)
            hold-1-entered (latch)
            hold-1-release (latch)
            hold-2-entered (latch)
            hold-2-release (latch)
            real-submit store/submit!
            hold-1 (atom nil)
            hold-2 (atom nil)
            owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
                                          {:remaining-ns #(deref left)})]
        (with-redefs [store/submit!
                      (fn [st cmd]
                        (if (= :authorization/decide (:command cmd))
                          (do
                            (apply-change! {:op         "deselect"
                                            :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                                            :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"})
                            (let [h1 (real-submit st {:command ::hold :entered hold-1-entered :release hold-1-release})]
                              (reset! hold-1 h1)
                              (await! hold-1-entered)
                              (let [p (real-submit st cmd)
                                    h2 (real-submit st {:command ::hold :entered hold-2-entered :release hold-2-release})]
                                (reset! hold-2 h2)
                                (.countDown decide-submitted)
                                (.countDown hold-1-release)
                                p)))
                          (real-submit st cmd)))]
          (let [handler (future (authorize/authorize-request! owner (auth-line)))]
            (is (await! decide-submitted))
            (is (await! hold-2-entered))
            (reset! left 0)
            (is (= {:won? false :status :already-submitted}
                   (authorize/expire-request! owner)))
            (.countDown hold-2-release)
            (deref @hold-1 5000 nil)
            (deref @hold-2 5000 nil)
            (let [hres (deref handler 5000 ::hung)]
              (is (= :expired (:status hres)))
              (is (= "deny" (:decision hres)))
              (is (= "stale" (:reason hres)))
              (is (nil? (:answer hres)))
              (is (:updated? (authorize/record-delivery! owner :not_started))))))
        (apply-change! {:op "select" :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
                        :name "Family" :accessRole "owner" :access "edit"})
        (let [added (subvec (auth-audits) before)]
          (is (= 1 (count added)))
          (is (= {:decision "deny" :reason "stale" :delivery "not_started"}
                 (select-keys (first added) [:decision :reason :delivery])))))))

  (testing "expired monotonic remaining-ns denies timeout before submission even while wall clock has time left"
    (let [before (count (auth-audits))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 10))
                                        {:remaining-ns (constantly 0)})
          res (authorize/authorize-request! owner (auth-line))]
      (is (= :expired (:status res)))
      (is (= "timeout" (:reason res)))
      (is (nil? (:answer res)))
      (is (:updated? (authorize/record-delivery! owner :not_started)))
      (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
             (subvec (auth-audits) before)))))

  (testing "pending submission bound refuses overload promptly without bearer, isolates delivery and busy, and recovers after drain"
    (let [limit 2
          before (count (auth-audits))
          release (hold-writer!)
          limited-env (assoc (env) :max-pending-submissions limit)
          o1 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
          o2 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
          o3 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))]
      (authorize/refuse-request! o1 "peer" {:await? false})
      (authorize/refuse-request! o2 "peer" {:await? false})
      (is (= {:limit limit :available 0} (submission-pool-stats limit)))
      (let [started (System/nanoTime)
            over (authorize/authorize-request! o3 (auth-line))]
        (is (= :overloaded (:status over)))
        (is (= {"decision" "deny" "reason" "busy"} (:answer over)))
        (is (nil? (get-in over [:answer "bearer"])))
        (is (false? (:persisted? over)))
        (is (< (millis-since started) 300) "overload refused promptly"))
      (is (= {:updated? false :delivery "unknown" :pending? true}
             (authorize/record-delivery! o1 :frame_written {:await? false}))
          "delivery uses its own bounded pool and is not starved by policy saturation")
      (is (= {:updated? false :delivery "unknown" :pending? true}
             (authorize/record-delivery! o2 :frame_written {:await? false})))
      (let [o-extra (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))]
        (swap! (:state o-extra) assoc :phase :submitted :submission {:status :queued :promise (promise) :failed? (atom false)})
        (is (= {:updated? false :delivery "unknown" :error "busy"}
               (authorize/record-delivery! o-extra :frame_written))
            "delivery update under delivery pool overload stays unknown with sanitized busy error"))
      (release)
      (is (eventually #(= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
                          (all-submission-pool-stats limit)))
          "all pending submission permits returned after writer drained")
      (let [o4 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
            ok (authorize/authorize-request! o4 (auth-line))]
        (is (= :decided (:status ok)))
        (is (= "allow" (get-in ok [:answer "decision"])))
        (is (:updated? (authorize/record-delivery! o4 :frame_written))))
      (is (= [{:decision "deny" :reason "peer" :delivery "frame_written"}
              {:decision "deny" :reason "peer" :delivery "frame_written"}
              {:decision "allow" :reason nil :delivery "frame_written"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before)))))))

(defn- rotate-in-store! [member account-id next-token]
  (let [{:keys [connection generation refresh-token subject scopes]} (read connections/link-credential member account-id)]
    (fake-google/grant! *google* subject scopes next-token)
    (is (= {:outcome "rotated" :generation (inc generation)}
           (store/write! *store* {:command       :google/credential-rotated
                                  :connection    connection
                                  :generation    generation
                                  :predecessor   refresh-token
                                  :refresh-token next-token})))))

(defn- replace-in-store! [member account-id next-token]
  (let [{:keys [issuer client-id subject]} (read connections/link-credential member account-id)
        scopes [google/scope-openid "email" google/scope-list google/scope-events]]
    (fake-google/grant! *google* subject scopes next-token)
    (is (= {:outcome "reconnected" :credential "replaced" :ceiling "edit" :account-id account-id}
           (store/write! *store* {:command       :google/consent
                                  :actor         (str member "@example.test")
                                  :member        member
                                  :intent        "reconnect"
                                  :account-id    account-id
                                  :issuer        issuer
                                  :client-id     client-id
                                  :subject       subject
                                  :scopes        scopes
                                  :refresh-token next-token})))))

(defn- with-store-mutation-before [target-cmd mutate! f]
  (let [real-submit store/submit!
        triggered? (atom false)]
    (with-redefs [store/submit!
                  (fn [st cmd]
                    (when (and (= target-cmd (:command cmd))
                               (compare-and-set! triggered? false true))
                      (mutate!))
                    (real-submit st cmd))]
      (f))))

(deftest credential-rotation-and-replacement-invalidate-in-flight-authorizations
  (let [member "casey"
        account "acct_caseypersonalaaaaaaaaaaaaa"
        synthetic-tokens ["rt-test-rotate-cache-decide"
                          "rt-test-replace-cache-decide"
                          "rt-test-rotate-refresh-decide"
                          "rt-test-replace-after-flight-rotate"]]
    (testing "warm cache denies stale when real store rotates before serialized decide"
      (let [warm (call! (auth-line))
            before-audits (count (auth-audits))]
        (is (= "allow" (get warm "decision")))
        (is (= #{"decision" "bearer" "resource"} (set (keys warm))))
        (with-store-mutation-before :authorization/decide
          #(rotate-in-store! member account (nth synthetic-tokens 0))
          (fn []
            (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
                  res (authorize/authorize-request! owner (auth-line))]
              (is (= :decided (:status res)))
              (is (= {"decision" "deny" "reason" "stale"} (:answer res)))
              (is (nil? (get-in res [:answer "bearer"])))
              (is (:updated? (authorize/record-delivery! owner :frame_written))))))
        (is (= [{:decision "deny" :reason "stale" :delivery "frame_written"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before-audits))))))

    (testing "warm cache denies stale when real store consent replaces credential before serialized decide"
      (let [warm (call! (auth-line))
            before-audits (count (auth-audits))]
        (is (= "allow" (get warm "decision")))
        (with-store-mutation-before :authorization/decide
          #(replace-in-store! member account (nth synthetic-tokens 1))
          #(is (= {"decision" "deny" "reason" "stale"} (call! (auth-line)))))
        (is (= [{:decision "deny" :reason "stale" :delivery "unknown"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before-audits))))))

    (testing "refresh path denies stale when real store rotates before serialized decide"
      (fake-google/script! *google* :refresh (constantly :ok))
      (advance! (Duration/ofHours 1))
      (let [before-audits (count (auth-audits))]
        (with-store-mutation-before :authorization/decide
          #(rotate-in-store! member account (nth synthetic-tokens 2))
          #(is (= {"decision" "deny" "reason" "stale"} (call! (auth-line)))))
        (is (= [{:decision "deny" :reason "stale" :delivery "unknown"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before-audits))))))

    (testing "valid same-flight rotation allows and warms cache for the rotated generation"
      (fake-google/script! *google* :refresh (constantly :rotate))
      (advance! (Duration/ofHours 1))
      (let [before-gen (:generation (read connections/link-generation member account))
            before-refreshes (count (fake-google/calls *google* :refresh))
            before-audits (count (auth-audits))
            ans-1 (call! (auth-line))
            after-gen (:generation (read connections/link-generation member account))
            after-refreshes (count (fake-google/calls *google* :refresh))
            ans-2 (call! (auth-line))]
        (is (= (inc before-gen) after-gen))
        (is (= (inc before-refreshes) after-refreshes))
        (is (= "allow" (get ans-1 "decision")))
        (is (= #{"decision" "bearer" "resource"} (set (keys ans-1))))
        (is (= ans-1 ans-2) "subsequent request serves the rotated generation from cache")
        (is (= after-refreshes (count (fake-google/calls *google* :refresh))) "cache hit made no extra refresh")
        (is (= [{:decision "allow" :reason nil :delivery "unknown"}
                {:decision "allow" :reason nil :delivery "unknown"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before-audits))))))

    (testing "same-flight rotation still denies stale if another replacement lands before serialized decide"
      (fake-google/script! *google* :refresh (constantly :rotate))
      (advance! (Duration/ofHours 1))
      (let [before-gen (:generation (read connections/link-generation member account))
            before-audits (count (auth-audits))]
        (with-store-mutation-before :authorization/decide
          #(replace-in-store! member account (nth synthetic-tokens 3))
          #(is (= {"decision" "deny" "reason" "stale"} (call! (auth-line)))))
        (is (= (+ 2 before-gen) (:generation (read connections/link-generation member account))))
        (is (= [{:decision "deny" :reason "stale" :delivery "unknown"}]
               (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before-audits))))))

    (let [audits (auth-audits)
          all-tokens (concat world-sentinels synthetic-tokens (fake-google/tokens *google*))]
      (is (every? #(not-any? (partial contains? %) [:connection :generation :bearer]) audits)
          "audit rows omit internal credential binding and bearer fields")
      (assert-no-leaks! "credential binding audits" (json/generate-string (read store/audit {} 200)) all-tokens)
      (assert-no-leaks! "credential binding log" (str *log*) all-tokens))))

(deftest expired-refusal-and-attributed-denial-claim-timeout-once
  (testing "already expired early refusals claim timeout once instead of original reason"
    (doseq [reason ["peer" "busy" "malformed"]]
      (let [before (count (auth-audits))
            owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
                                          {:remaining-ns (constantly 0)})
            res (authorize/refuse-request! owner reason)]
        (is (= {:status :expired :decision "deny" :reason "timeout" :answer nil :persisted? :pending :delivery "unknown"}
               (select-keys res [:status :decision :reason :answer :persisted? :delivery]))
            reason)
        (is (= :already-decided (:status (authorize/refuse-request! owner reason))))
        (is (= {:won? false :status :already-submitted} (authorize/expire-request! owner)))
        (is (= [{:decision "deny" :reason "timeout" :delivery "unknown"}]
               (subvec (auth-audits) before))))))

  (testing "attributed denial expiring before ownership claim selects timeout once"
    (let [before (count (auth-audits))
          left (atom (.toNanos (Duration/ofSeconds 2)))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
                                        {:remaining-ns #(deref left)})
          real-check @#'authorize/check
          res (with-redefs [authorize/check (fn [& args]
                                              (let [r (apply real-check args)]
                                                (reset! left 0)
                                                r))]
                (authorize/authorize-request! owner (auth-line {"calendarId" "cal_forgedaaaaaaaaaaaaaaaaaaaa"})))]
      (is (= {:status :expired :decision "deny" :reason "timeout" :answer nil :persisted? :pending :delivery "unknown"}
             (select-keys res [:status :decision :reason :answer :persisted? :delivery])))
      (is (= [{:operation  "calendar.events.list"
               :definition "google-calendar-casey"
               :member     "casey"
               :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
               :calendarId "cal_forgedaaaaaaaaaaaaaaaaaaaa"
               :decision   "deny"
               :reason     "timeout"
               :delivery   "unknown"}]
             (subvec (auth-audits) before)))))

  (testing "token error expiring before ownership claim selects timeout once"
    (let [before (count (auth-audits))
          left (atom (.toNanos (Duration/ofSeconds 2)))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
                                        {:remaining-ns #(deref left)})
          res (with-redefs [coordinator/acquire-access-token!
                            (fn [_ _]
                              (reset! left 0)
                              {:error "unavailable"})]
                (authorize/authorize-request! owner (auth-line)))]
      (is (= {:status :expired :decision "deny" :reason "timeout" :answer nil :persisted? :pending :delivery "unknown"}
             (select-keys res [:status :decision :reason :answer :persisted? :delivery])))
      (is (= [{:decision "deny" :reason "timeout" :delivery "unknown"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before))))))

  (testing "candidate allow expiring right before ownership claim selects attributed timeout once"
    (is (= "allow" (get (call! (auth-line)) "decision")))
    (let [before (count (auth-audits))
          left (atom (.toNanos (Duration/ofSeconds 2)))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
                                        {:remaining-ns #(deref left)})
          real-acquire coordinator/acquire-access-token!
          res (with-redefs [coordinator/acquire-access-token!
                            (fn [& args]
                              (let [r (apply real-acquire args)]
                                (reset! left 0)
                                r))]
                (authorize/authorize-request! owner (auth-line)))]
      (is (= {:status :expired :decision "deny" :reason "timeout" :answer nil :persisted? :pending :delivery "unknown"}
             (select-keys res [:status :decision :reason :answer :persisted? :delivery])))
      (is (= [{:decision "deny" :reason "timeout" :delivery "unknown"}]
             (mapv #(select-keys % [:decision :reason :delivery]) (subvec (auth-audits) before)))))))

(defn- run-expired-outer-commit [target-cmd secret f]
  (let [caller (Thread/currentThread)
        submitted? (atom false)
        awaiting-commit (latch)
        awaited? (atom false)
        left (atom (.toNanos (Duration/ofSeconds 2)))
        owner (authorize/open-request
               (env) (.plus ^Instant (now) (Duration/ofSeconds 2))
               {:remaining-ns (fn []
                                (let [v @left]
                                  (when (and @submitted? (= caller (Thread/currentThread)))
                                    (.countDown awaiting-commit))
                                  v))})
        real-submit store/submit!
        real-execute sq/execute!
        failed? (atom false)
        res (with-redefs [store/submit!
                          (fn [st cmd]
                            (when (= target-cmd (:command cmd))
                              (reset! submitted? true))
                            (real-submit st cmd))
                          sq/execute!
                          (fn [conn sql]
                            (if (and (= "commit" sql) (compare-and-set! failed? false true))
                              (do (reset! awaited? (await! awaiting-commit))
                                  (reset! left 0)
                                  (throw (ex-info secret {:kind :outer})))
                              (real-execute conn sql)))]
              (f owner))]
    (is @awaited? "outer commit waited for caller to enter await-promise!")
    {:owner owner :res res}))

(deftest failed-outer-commit-crossing-deadline-and-pre-interrupted-malformed-suppress-frames
  (testing "failed outer commit crossing deadline in authorize-request! never yields writable unavailable"
    (let [before (count (auth-audits))
          {:keys [owner res]}
          (run-expired-outer-commit :authorization/decide
                                    "outer-commit-expired-secret"
                                    #(authorize/authorize-request! % (auth-line)))]
      (is (= {:status :expired :decision "deny" :reason "unavailable" :answer nil :persisted? false :error "unavailable"}
             (select-keys res [:status :decision :reason :answer :persisted? :error])))
      (is (= before (count (auth-audits))))
      (is (= {:updated? false :delivery "unknown" :error "unavailable"}
             (authorize/record-delivery! owner :not_started)))
      (assert-no-leaks! "expired outer commit log" (str *log*) ["outer-commit-expired-secret"])))

  (testing "failed outer commit with interrupted caller suppresses frame and preserves interrupt"
    (let [before (count (auth-audits))
          commit-entered (latch)
          commit-release (latch)
          real-execute sq/execute!
          failed? (atom false)
          {:keys [^Thread thread result]}
          (run-on-thread
           #(let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))]
              (authorize/authorize-request! owner (auth-line))))]
      (with-redefs [sq/execute!
                    (fn [conn sql]
                      (if (and (= "commit" sql) (compare-and-set! failed? false true))
                        (do (.countDown commit-entered)
                            (await! commit-release)
                            (throw (ex-info "outer-commit-interrupt-secret" {:kind :outer})))
                        (real-execute conn sql)))]
        (.start thread)
        (is (await! commit-entered))
        (.interrupt thread)
        (.countDown commit-release)
        (let [out (deref result 5000 ::hung)]
          (.join thread 5000)
          (is (= true (:interrupted? out)))
          (is (= :interrupted (get-in out [:value :status])))
          (is (nil? (get-in out [:value :answer])))))
      (is (= before (count (auth-audits))))
      (assert-no-leaks! "interrupted outer commit log" (str *log*) ["outer-commit-interrupt-secret"])))

  (testing "failed outer commit crossing deadline in refuse-request! never yields writable denial"
    (let [before (count (auth-audits))
          {:keys [res]}
          (run-expired-outer-commit :authorization/record-deny
                                    "refuse-commit-expired-secret"
                                    #(authorize/refuse-request! % "peer" {:await? true}))]
      (is (= {:status :expired :decision "deny" :reason "peer" :answer nil :persisted? false :error "unavailable"}
             (select-keys res [:status :decision :reason :answer :persisted? :error])))
      (is (= before (count (auth-audits))))
      (assert-no-leaks! "expired refuse commit log" (str *log*) ["refuse-commit-expired-secret"])))

  (testing "pre-interrupted malformed caller never yields writable malformed and preserves interrupt"
    (let [before (count (auth-audits))
          {:keys [^Thread thread result]}
          (run-on-thread
           (fn []
             (.interrupt (Thread/currentThread))
             (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))]
               (authorize/authorize-request! owner "not-json"))))]
      (.start thread)
      (let [out (deref result 5000 ::hung)]
        (.join thread 5000)
        (is (= {:interrupted? true
                :value        {:status     :interrupted
                               :decision   "deny"
                               :reason     "timeout"
                               :answer     nil
                               :persisted? :pending
                               :delivery   "unknown"}}
               (update out :value #(select-keys % [:status :decision :reason :answer :persisted? :delivery])))))
      (is (= [{:decision "deny" :reason "timeout" :delivery "unknown"}]
             (subvec (auth-audits) before)))))

  (testing "pre-interrupted direct refuse-request! suppresses writable frame and preserves interrupt"
    (let [before (count (auth-audits))
          {:keys [^Thread thread result]}
          (run-on-thread
           (fn []
             (.interrupt (Thread/currentThread))
             (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))]
               (authorize/refuse-request! owner "malformed"))))]
      (.start thread)
      (let [out (deref result 5000 ::hung)]
        (.join thread 5000)
        (is (= {:interrupted? true
                :value        {:status     :interrupted
                               :decision   "deny"
                               :reason     "malformed"
                               :answer     nil
                               :persisted? :pending}}
               (update out :value #(select-keys % [:status :decision :reason :answer :persisted?])))))
      (is (= [{:decision "deny" :reason "malformed" :delivery "unknown"}]
             (subvec (auth-audits) before))))))

(deftest submission-permits-settle-and-recover-after-pre-dispatch-and-commit-failures
  (let [limit 2
        limited-env (assoc (env) :max-pending-submissions limit)]
    (doseq [[label failing-sql] [["begin immediate before command" "begin immediate"]
                                 ["initial savepoint before command" "savepoint command"]
                                 ["outer commit after dispatch" "commit"]]]
      (testing label
        (let [before (count (auth-audits))
              real-execute sq/execute!
              failures (+ limit 2)
              seen (atom 0)]
          (with-redefs [sq/execute!
                        (fn [conn sql]
                          (if (and (= failing-sql sql) (<= (swap! seen inc) failures))
                            (throw (ex-info (str "secret-sql-" failing-sql) {:sql failing-sql}))
                            (real-execute conn sql)))]
            (dotimes [_ failures]
              (let [o (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
                    r (authorize/refuse-request! o "peer" {:await? true})]
                (is (= {:persisted? false :error "unavailable"}
                       (select-keys r [:persisted? :error]))))))
          (is (= {:limit limit :available limit} (submission-pool-stats limit))
              "zero permits leaked after more failures than pool capacity")
          (is (= before (count (auth-audits))) "failed batches left no audit rows")
          (let [o (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
                ok (authorize/authorize-request! o (auth-line))]
            (is (= :decided (:status ok)))
            (is (= "allow" (get-in ok [:answer "decision"])))
            (is (:updated? (authorize/record-delivery! o :frame_written)))
            (is (= {:limit limit :available limit} (submission-pool-stats limit))))
          (assert-no-leaks! label (str *log*) [(str "secret-sql-" failing-sql)]))))

    (testing "multi-command batch failing on second savepoint settles every permit exactly once"
      (let [entered (latch)
            release (latch)
            boom (latch)
            held (store/submit! *store* {:command ::hold :entered entered :release release})
            real-execute sq/execute!
            savepoints (atom 0)
            o1 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
            o2 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))]
        (is (await! entered))
        (authorize/refuse-request! o1 "peer" {:await? false})
        (authorize/refuse-request! o2 "peer" {:await? false})
        (is (= {:limit limit :available 0} (submission-pool-stats limit)))
        (with-redefs [sq/execute!
                      (fn [conn sql]
                        (if (and (= "savepoint command" sql) (= 2 (swap! savepoints inc)))
                          (do (.countDown boom)
                              (throw (ex-info "second-savepoint-secret" {})))
                          (real-execute conn sql)))]
          (.countDown release)
          (deref held 5000 nil)
          (is (await! boom)))
        (flush-writer!)
        (is (= {:limit limit :available limit} (submission-pool-stats limit))
            "first and second commands each released their permit exactly once")
        (let [o3 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
              ok (authorize/authorize-request! o3 (auth-line))]
          (is (= :decided (:status ok)))
          (is (= "allow" (get-in ok [:answer "decision"]))))
        (assert-no-leaks! "second savepoint log" (str *log*) ["second-savepoint-secret"])))))

(defn- join-pending-delivery! [owner delivery]
  (let [joined (latch)
        real-await @#'authorize/await-delivery-promise!]
    (with-redefs [authorize/await-delivery-promise!
                  (fn [p wait-ms]
                    (.countDown joined)
                    (real-await p wait-ms))]
      (let [joiner (future (authorize/record-delivery! owner delivery))]
        (is (await! joined) "joiner waited on pending delivery before writer release")
        joiner))))

(deftest async-record-delivery-distinguishes-pending-from-confirmed-and-recovers-from-failures
  (testing "in-flight async delivery stays unconfirmed until DB commit and never emits false already-recorded"
    (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))
          release (hold-writer!)
          r1 (authorize/record-delivery! owner :frame_written {:await? false})
          r2 (authorize/record-delivery! owner :frame_written {:await? false})
          r3 (authorize/record-delivery! owner :not_started {:await? false})
          joiner (join-pending-delivery! owner :frame_written)]
      (is (= {:updated? false :delivery "unknown" :pending? true} r1))
      (is (= {:updated? false :delivery "unknown" :pending? true} r2)
          "duplicate async call before commit does not claim frame_written or already-recorded")
      (is (= {:updated? false :delivery "unknown" :pending? true} r3)
          "conflicting async call before commit does not claim already_set")
      (is (= "unknown" (:delivery (:detail (first (read store/audit {:kind "authorization"} 1))))))
      (release)
      (is (= {:updated? false :delivery "frame_written" :already-recorded? true}
             (deref joiner 5000 ::hung)))
      (is (= {:updated? false :delivery "frame_written" :already-recorded? true}
             (authorize/record-delivery! owner :frame_written)))
      (is (= {:updated? false :delivery "frame_written" :error "already_set"}
             (authorize/record-delivery! owner :not_started)))
      (is (= {:decision "allow" :reason nil :delivery "frame_written"}
             (select-keys (:detail (first (read store/audit {:kind "authorization"} 1)))
                          [:decision :reason :delivery])))
      (is (= (:audit-id res) (:id (first (read store/audit {:kind "authorization"} 1)))))))

  (testing "async delivery trigger rollback without waiter reverts to unknown and logs sanitized error"
    (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))]
      (with-trigger
        "create trigger reject_async_delivery before update on audit begin select raise(abort, 'async-trigger-secret'); end"
        "drop trigger if exists reject_async_delivery"
        (fn []
          (let [r1 (authorize/record-delivery! owner :frame_written {:await? false})]
            (is (= {:updated? false :delivery "unknown" :pending? true} r1))
            (flush-writer!)
            (is (= "unknown" (:delivery (:detail (first (read store/audit {:kind "authorization"} 1))))))
            (is (= {:updated? false :delivery "unknown" :error "unavailable"}
                   (authorize/record-delivery! owner :frame_written))
                "follow-up sees truthful unknown and sanitized error instead of false already-recorded"))))
      (is (= {:updated? true :delivery "frame_written" :audit-id (:audit-id res)}
             (authorize/record-delivery! owner :frame_written))
          "recovers once trigger is removed")
      (is (= "frame_written" (:delivery (:detail (first (read store/audit {:kind "authorization"} 1))))))
      (assert-no-leaks! "async trigger log" (str *log*) ["async-trigger-secret"])))

  (testing "async delivery outer commit failure without waiter reverts to unknown without false already_set"
    (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))
          entered (latch)
          release (latch)
          boom (latch)
          held (store/submit! *store* {:command ::hold :entered entered :release release})
          real-execute sq/execute!
          commits (atom 0)]
      (is (await! entered))
      (let [r1 (authorize/record-delivery! owner :frame_written {:await? false})
            joiner (join-pending-delivery! owner :frame_written)]
        (is (= {:updated? false :delivery "unknown" :pending? true} r1))
        (with-redefs [sq/execute!
                      (fn [conn sql]
                        (if (and (= "commit" sql) (= 2 (swap! commits inc)))
                          (do (.countDown boom)
                              (throw (ex-info "async-delivery-commit-secret" {:kind :outer})))
                          (real-execute conn sql)))]
          (.countDown release)
          (deref held 5000 nil)
          (is (await! boom)))
        (flush-writer!)
        (is (= {:updated? false :delivery "unknown" :error "unavailable"}
               (deref joiner 5000 ::hung))))
      (is (= "unknown" (:delivery (:detail (first (read store/audit {:kind "authorization"} 1))))))
      (is (= {:updated? true :delivery "not_started" :audit-id (:audit-id res)}
             (authorize/record-delivery! owner :not_started))
          "rolled-back async frame_written did not falsely lock delivery state")
      (is (= "not_started" (:delivery (:detail (first (read store/audit {:kind "authorization"} 1))))))
      (assert-no-leaks! "async commit failure log" (str *log*) ["async-delivery-commit-secret"])))

  (testing "async delivery outer commit failure with zero waiters reverts to unknown and logs sanitized error"
    (let [owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))
          entered (latch)
          release (latch)
          boom (latch)
          held (store/submit! *store* {:command ::hold :entered entered :release release})
          real-execute sq/execute!
          commits (atom 0)]
      (is (await! entered))
      (is (= {:updated? false :delivery "unknown" :pending? true}
             (authorize/record-delivery! owner :frame_written {:await? false})))
      (with-redefs [sq/execute!
                    (fn [conn sql]
                      (if (and (= "commit" sql) (= 2 (swap! commits inc)))
                        (do (.countDown boom)
                            (throw (ex-info "async-nowait-commit-secret" {:kind :outer})))
                        (real-execute conn sql)))]
        (.countDown release)
        (deref held 5000 nil)
        (is (await! boom)))
      (flush-writer!)
      (is (= "unknown" (:delivery (:detail (first (read store/audit {:kind "authorization"} 1))))))
      (is (= {:updated? true :delivery "frame_written" :audit-id (:audit-id res)}
             (authorize/record-delivery! owner :frame_written))
          "follow-up writes cleanly instead of reporting false already-recorded")
      (assert-no-leaks! "async nowait commit failure log" (str *log*) ["async-nowait-commit-secret"])))

  (testing "async delivery pre-dispatch begin failure without waiter reverts to unknown and releases permit"
    (let [limit 1
          limited-env (assoc (env) :max-pending-submissions limit)
          owner (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
          res (authorize/authorize-request! owner (auth-line))
          entered (latch)
          release (latch)
          boom (latch)
          held (store/submit! *store* {:command ::hold :entered entered :release release})
          real-execute sq/execute!
          failed? (atom false)]
      (is (await! entered))
      (is (= {:updated? false :delivery "unknown" :pending? true}
             (authorize/record-delivery! owner :frame_written {:await? false})))
      (is (= {:limit limit :policy limit :delivery 0 :busy limit :busy-delivery limit}
             (all-submission-pool-stats limit)))
      (with-redefs [sq/execute!
                    (fn [conn sql]
                      (if (and (= "begin immediate" sql) (compare-and-set! failed? false true))
                        (do (.countDown boom)
                            (throw (ex-info "async-delivery-begin-secret" {:kind :begin})))
                        (real-execute conn sql)))]
        (.countDown release)
        (deref held 5000 nil)
        (is (await! boom)))
      (flush-writer!)
      (is (= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
             (all-submission-pool-stats limit)))
      (is (= "unknown" (:delivery (:detail (first (read store/audit {:kind "authorization"} 1))))))
      (is (= {:updated? true :delivery "frame_written" :audit-id (:audit-id res)}
             (authorize/record-delivery! owner :frame_written)))
      (assert-no-leaks! "async begin failure log" (str *log*) ["async-delivery-begin-secret"])))

  (testing "same-batch async decision and delivery outer commit failure settles permits and leaves truthful unavailable"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          before (count (auth-audits))
          owner (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
          entered (latch)
          release (latch)
          boom (latch)
          held (store/submit! *store* {:command ::hold :entered entered :release release})
          real-execute sq/execute!
          commits (atom 0)]
      (is (await! entered))
      (let [exp (authorize/expire-request! owner)
            del (authorize/record-delivery! owner :not_started {:await? false})]
        (is (true? (:won? exp)))
        (is (= {:updated? false :delivery "unknown" :pending? true} del))
        (is (= {:limit limit :policy (dec limit) :delivery (dec limit) :busy limit :busy-delivery limit}
               (all-submission-pool-stats limit)))
        (with-redefs [sq/execute!
                      (fn [conn sql]
                        (if (and (= "commit" sql) (= 2 (swap! commits inc)))
                          (do (.countDown boom)
                              (throw (ex-info "same-batch-commit-secret" {:kind :outer})))
                          (real-execute conn sql)))]
          (.countDown release)
          (deref held 5000 nil)
          (is (await! boom)))
        (flush-writer!)
        (is (= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
               (all-submission-pool-stats limit)))
        (is (= before (count (auth-audits))))
        (is (= {:updated? false :delivery "unknown" :error "unavailable"}
               (authorize/record-delivery! owner :not_started)))
        (assert-no-leaks! "same-batch commit log" (str *log*) ["same-batch-commit-secret"])))))

(deftest async-record-delivery-never-blocks-while-decision-submit-is-in-flight
  (testing "deferred async delivery returns immediately while store/submit! is paused and commits once submit returns"
    (let [before (count (auth-audits))
          owner (authorize/open-request (env) (.plus ^Instant (now) (Duration/ofSeconds 2)))
          real-submit store/submit!
          enqueued (latch)
          release (latch)
          paused? (atom false)]
      (with-redefs [store/submit!
                    (fn [st cmd]
                      (if (and (= :authorization/decide (:command cmd))
                               (compare-and-set! paused? false true))
                        (let [p (real-submit st cmd)]
                          (.countDown enqueued)
                          (await! release)
                          p)
                        (real-submit st cmd)))]
        (let [auth-fut (future (authorize/authorize-request! owner (auth-line)))]
          (is (await! enqueued) "decision command is enqueued while submit! has not returned")
          (let [t0 (System/nanoTime)
                r1 (authorize/record-delivery! owner :not_started {:await? false})
                r2 (authorize/record-delivery! owner :frame_written {:await? false})
                elapsed-ms (/ (- (System/nanoTime) t0) 1e6)
                joiner (future (authorize/record-delivery! owner :frame_written))]
            (is (= {:updated? false :delivery "unknown" :pending? true} r1))
            (is (= {:updated? false :delivery "unknown" :pending? true} r2))
            (is (< elapsed-ms 150) (str "async record-delivery! must not block on paused submit!; ms: " elapsed-ms))
            (.countDown release)
            (is (= :decided (:status (deref auth-fut 5000 ::hung))))
            (is (= {:updated? false :delivery "not_started" :error "already_set"}
                   (deref joiner 5000 ::hung))))))
      (let [added (subvec (auth-audits) before)]
        (is (= 1 (count added)) "exactly one immutable policy row")
        (is (= {:decision "allow" :reason nil :delivery "not_started"}
               (select-keys (first added) [:decision :reason :delivery]))))))

  (testing "deferred delivery settles cleanly as busy when paused decision submit hits overload"
    (let [limit 1
          limited-env (assoc (env) :max-pending-submissions limit)
          blocker-release (hold-writer!)
          o1 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
          _ (authorize/refuse-request! o1 "peer" {:await? false})
          o2 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2)))
          entered (latch)
          release (latch)
          real-submit-bounded @#'authorize/submit-bounded!]
      (try
        (with-redefs [authorize/submit-bounded!
                      (fn [st max-p cmd on-complete]
                        (.countDown entered)
                        (await! release)
                        (real-submit-bounded st max-p cmd on-complete))]
          (let [refuse-fut (future (authorize/refuse-request! o2 "malformed" {:await? false}))]
            (is (await! entered))
            (let [r1 (authorize/record-delivery! o2 :not_started {:await? false})
                  joiner (future (authorize/record-delivery! o2 :not_started))]
              (is (= {:updated? false :delivery "unknown" :pending? true} r1))
              (.countDown release)
              (is (= "busy" (:error (deref refuse-fut 5000 ::hung))))
              (is (= {:updated? false :delivery "unknown" :error "busy"}
                     (deref joiner 5000 ::hung))))))
        (finally
          (.countDown release)
          (blocker-release)))
      (is (= {:limit limit :available limit} (submission-pool-stats limit))))))

(deftest policy-reservation-guarantees-submission-isolates-busy-delivery-and-recovers
  (let [limit 2
        limited-env (assoc (env) :max-pending-submissions limit)]
    (testing "pre-admission reservation holds policy capacity across busy and delivery floods until outer completion"
      (let [before (count (auth-audits))
            release (hold-writer!)
            r1 (authorize/reserve-policy-submission! limited-env)
            r2 (authorize/reserve-policy-submission! limited-env)]
        (try
          (is (some? r1))
          (is (some? r2))
          (is (nil? (authorize/reserve-policy-submission! limited-env))
              "third reservation fails closed before admission while policy pool is saturated")
          (is (= {:limit limit :policy 0 :delivery limit :busy limit :busy-delivery limit}
                 (all-submission-pool-stats limit)))
          (dotimes [_ (+ limit 2)]
            (let [bo (authorize/open-request limited-env nil)
                  br (authorize/refuse-request! bo "busy" {:await? false})]
              (is (= {"decision" "deny" "reason" "busy"} (:answer br)))
              (when (not= false (:persisted? br))
                (authorize/record-delivery! bo :frame_written {:await? false}))))
          (is (= {:limit limit :policy 0 :delivery limit :busy 0 :busy-delivery 0}
                 (all-submission-pool-stats limit))
              "busy refusals and busy deliveries stay strictly in their own bounded pools")
          (let [o1 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2))
                                           {:policy-reservation r1})
                o2 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2))
                                           {:policy-reservation r2})]
            (is (nil? ((:release! r1))) "releasing a transferred reservation is a no-op even before claim")
            (is (nil? ((:release! r2))) "releasing a transferred reservation is a no-op even before claim")
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"already taken or released"
                                  (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2))
                                                          {:policy-reservation r1}))
                "a reservation cannot be shared by a second owner")
            (let [e1 (authorize/expire-request! o1)
                  e2 (authorize/refuse-request! o2 "malformed" {:await? false})]
              (is (= {:won? true :status :decided :decision "deny" :reason "timeout" :persisted? :pending}
                     (select-keys e1 [:won? :status :decision :reason :persisted?])))
              (is (= {:status :decided :decision "deny" :reason "malformed" :persisted? :pending}
                     (select-keys e2 [:status :decision :reason :persisted?])))
              (is (nil? ((:release! r1))) "releasing a consumed reservation is a no-op")
              (is (nil? ((:release! r2))) "releasing a consumed reservation is a no-op")
              (is (= 0 (:policy (all-submission-pool-stats limit)))
                  "consumed permits stay held until outer SQLite completion")
              (authorize/record-delivery! o1 :not_started {:await? false})
              (authorize/record-delivery! o2 :not_started {:await? false})
              (release)
              (is (= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
                     (all-submission-pool-stats limit)))
              (let [id1 @(:audit-id @(:state o1))
                    id2 @(:audit-id @(:state o2))]
                (is (integer? id1))
                (is (integer? id2))
                (is (not= id1 id2) "each admitted owner committed its own distinct audit row"))
              (let [added (subvec (auth-audits) before)
                    summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
                (is (= 4 (count added)))
                (is (= {{:decision "deny" :reason "busy" :delivery "frame_written"}      2
                        {:decision "deny" :reason "timeout" :delivery "not_started"}     1
                        {:decision "deny" :reason "malformed" :delivery "not_started"}   1}
                       summary)))))
          (finally
            (when r1 ((:release! r1)))
            (when r2 ((:release! r2)))
            (release)))))

    (testing "unconsumed reservation returns its permit once and ignores duplicate release"
      (let [r1 (authorize/reserve-policy-submission! limited-env)]
        (is (= 1 (:policy (all-submission-pool-stats limit))))
        (is (true? ((:release! r1))))
        (is (nil? ((:release! r1))))
        (is (= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
               (all-submission-pool-stats limit)))))

    (testing "synchronous store/submit! error releases reserved permit and reports unavailable distinct from busy"
      (let [before (count (auth-audits))
            r1 (authorize/reserve-policy-submission! limited-env)
            o1 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2))
                                       {:policy-reservation r1})]
        (with-redefs [store/submit! (fn [_ _] (throw (ex-info "sync-submit-secret" {:kind :sync})))]
          (let [res (authorize/expire-request! o1)]
            (is (= {:won? true :status :persistence-failed :decision "deny" :reason "timeout"
                    :persisted? false :error "unavailable"}
                   (select-keys res [:won? :status :decision :reason :persisted? :error])))))
        (is (= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
               (all-submission-pool-stats limit))
            "synchronous submit! failure returned reserved policy permit without leak")
        (is (= before (count (auth-audits))))
        (is (str/includes? (str *log*) "authorize: store failed: ExceptionInfo"))
        (assert-no-leaks! "sync submit error log" (str *log*) ["sync-submit-secret"])))

    (testing "atomic reservation transfer at claim-decision! cannot be stolen by concurrent release, expiry, or shutdown"
      (let [before (count (auth-audits))
            release (hold-writer!)
            r1 (authorize/reserve-policy-submission! limited-env)
            o1 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2))
                                       {:policy-reservation r1})
            real-claim @#'authorize/claim-decision!
            claimed (latch)
            proceed (latch)
            paused? (atom false)]
        (try
          (with-redefs [authorize/claim-decision!
                        (fn [owner]
                          (let [res (real-claim owner)]
                            (when (and res (compare-and-set! paused? false true))
                              (.countDown claimed)
                              (await-uninterruptibly! proceed))
                            res))]
            (let [worker (future (authorize/refuse-request! o1 "malformed" {:await? false}))]
              (is (await! claimed))
              (is (nil? ((:release! r1))))
              (is (= {:won? false :status :already-submitted} (authorize/expire-request! o1)))
              (is (= {:won? false :status :already-submitted} (authorize/shutdown-request! o1)))
              (is (= {:updated? false :delivery "unknown" :pending? true}
                     (authorize/record-delivery! o1 :not_started {:await? false})))
              (is (= 1 (:policy (all-submission-pool-stats limit)))
                  "claimed permit stays exclusively with claiming worker during pause")
              (.countDown proceed)
              (is (= {:status :decided :decision "deny" :reason "malformed" :persisted? :pending}
                     (select-keys (deref worker 5000 ::hung) [:status :decision :reason :persisted?])))))
          (release)
          (is (= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
                 (all-submission-pool-stats limit)))
          (let [added (subvec (auth-audits) before)]
            (is (= 1 (count added)))
            (is (= {:decision "deny" :reason "malformed" :delivery "not_started"}
                   (first added)))
            (is (integer? @(:audit-id @(:state o1)))))
          (finally
            (.countDown proceed)
            (release)))))

    (testing "shutdown-request! settles open owners truthfully without competing decisions after claim"
      (let [before (count (auth-audits))
            release (hold-writer!)
            r1 (authorize/reserve-policy-submission! limited-env)
            r2 (authorize/reserve-policy-submission! limited-env)
            o1 (authorize/open-request limited-env (.plus ^Instant (now) (Duration/ofSeconds 2))
                                       {:policy-reservation r1})
            o2 (authorize/open-request limited-env (.minus ^Instant (now) (Duration/ofSeconds 1))
                                       {:policy-reservation r2})]
        (try
          (let [s1 (authorize/shutdown-request! o1)
                s2 (authorize/shutdown-request! o2)]
            (is (= {:won? true :status :decided :decision "deny" :reason "unavailable" :answer nil :persisted? :pending}
                   (select-keys s1 [:won? :status :decision :reason :answer :persisted?])))
            (is (= {:won? true :status :decided :decision "deny" :reason "timeout" :answer nil :persisted? :pending}
                   (select-keys s2 [:won? :status :decision :reason :answer :persisted?])))
            (is (= {:won? false :status :already-submitted} (authorize/expire-request! o1)))
            (is (= {:won? false :status :already-submitted} (authorize/shutdown-request! o1)))
            (authorize/record-delivery! o1 :not_started {:await? false})
            (authorize/record-delivery! o2 :not_started {:await? false}))
          (release)
          (is (= {:limit limit :policy limit :delivery limit :busy limit :busy-delivery limit}
                 (all-submission-pool-stats limit)))
          (let [added (subvec (auth-audits) before)
                id1 @(:audit-id @(:state o1))
                id2 @(:audit-id @(:state o2))]
            (is (integer? id1))
            (is (integer? id2))
            (is (not= id1 id2))
            (is (= [{:decision "deny" :reason "unavailable" :delivery "not_started"}
                    {:decision "deny" :reason "timeout" :delivery "not_started"}]
                   added)))
          (finally
            (release)))))))
