(ns ts-broker.authorize-socket-test
  (:refer-clojure :exclude [read])
  (:require
   [babashka.fs :as fs]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [ts-broker.authorize :as authorize]
   [ts-broker.authorize-socket :as authorize-socket]
   [ts-broker.connections :as connections]
   [ts-broker.contract-world :as world]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.http :as http]
   [ts-broker.listener :as listener]
   [ts-broker.main :as main]
   [ts-broker.setup :as setup]
   [ts-broker.socket :as decide-socket]
   [ts-broker.store :as store])
  (:import
   [java.io ByteArrayOutputStream StringWriter Writer]
   [java.net StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels ServerSocketChannel SocketChannel]
   [java.time Duration Instant]
   [java.util.concurrent CountDownLatch LinkedBlockingQueue ScheduledExecutorService Semaphore ThreadPoolExecutor TimeUnit]))

(def overlay (world/fixture "transport-world"))

(def transport-world (assoc world/world :calendars (:calendars overlay)))

(def definitions
  (set (map (juxt :id :name :member) (:definitions world/world))))

(def ^:private base-sim (Instant/parse (:now overlay)))

(def ^:private me (System/getProperty "user.name"))

(def ^:dynamic *dir* nil)
(def ^:dynamic *store* nil)
(def ^:dynamic *google* nil)
(def ^:dynamic *coord* nil)
(def ^:dynamic *reg* nil)
(def ^:dynamic *audits* nil)
(def ^:dynamic *log* nil)
(def ^:dynamic *offset* nil)
(def ^:dynamic *base-wall* nil)

(defn- advance! [^Duration d]
  (swap! *offset* #(.plus ^Duration % d)))

(defn- set-clock! [^Instant target]
  (let [elapsed (Duration/between ^Instant *base-wall* (Instant/now))]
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

(defn- with-system [f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-auth-socket"})
        path (str (fs/path dir "broker.db"))
        base-wall (Instant/now)
        offset (atom Duration/ZERO)
        clock #(-> base-sim
                   (.plus (Duration/between base-wall (Instant/now)))
                   (.plus ^Duration @offset))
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
        (fs/delete-tree dir)))))

(use-fixtures :each with-system)

(defn- env []
  {:store       *store*
   :coordinator *coord*
   :registry    *reg*
   :definitions definitions})

(defn- start!
  "Starts an authorization server at `name` in the test directory, serving
  the test user unless `:peer-user` overrides it."
  ([name] (start! name {}))
  ([name opts]
   (authorize-socket/start! (env) (str (fs/path *dir* name)) (merge {:peer-user me} opts))))

(defn- connect ^SocketChannel [server]
  (doto (SocketChannel/open StandardProtocolFamily/UNIX)
    (.connect (UnixDomainSocketAddress/of (str (:path server))))))

(defn- read-all
  "Returns everything `ch` sends until EOF or reset, as a UTF-8 string."
  [^SocketChannel ch]
  (let [in (Channels/newInputStream ch)
        out (ByteArrayOutputStream.)]
    (try
      (.transferTo in out)
      (catch java.io.IOException _ nil))
    (.toString out "UTF-8")))

(defn- exchange-bytes
  "Sends `bytes` on a new connection, shuts down output when `end?`, and
  returns the parsed JSON answer lines read until the server closes."
  [server ^bytes bytes end?]
  (with-open [ch (connect server)]
    (let [sent (future (try
                         (when (pos? (alength bytes))
                           (.write ch (ByteBuffer/wrap bytes)))
                         (when end? (.shutdownOutput ch))
                         (catch java.io.IOException _ nil)))
          raw (read-all ch)
          lines (remove str/blank? (str/split-lines raw))]
      (deref sent 5000 nil)
      (mapv #(json/parse-string % true) lines))))

(defn- exchange-raw
  "Sends `line` terminated with LF on a new connection and returns the
  raw UTF-8 bytes received before the server closes."
  [server ^String line]
  (with-open [ch (connect server)]
    (let [sent (future (try
                         (.write ch (ByteBuffer/wrap (.getBytes (str line "\n") "UTF-8")))
                         (catch java.io.IOException _ nil)))
          raw (read-all ch)]
      (deref sent 5000 nil)
      raw)))

(defn- exchange
  "Sends `line` terminated with LF on a new connection and returns the
  single parsed answer, asserting the server writes one line and closes."
  [server ^String line]
  (let [answers (exchange-bytes server (.getBytes (str line "\n") "UTF-8") false)]
    (is (= 1 (count answers)) (str "expected one answer line, got " (pr-str answers)))
    (first answers)))

(defn- closed-within? [^SocketChannel ch ms]
  (let [r (future (try (.read ch (ByteBuffer/allocate 1)) (catch java.io.IOException _ -1)))]
    (= -1 (deref r ms ::open))))

(defn- latch []
  (CountDownLatch. 1))

(defn- await! [^CountDownLatch l]
  (.await l 10 TimeUnit/SECONDS))

(defn- millis-since [start]
  (/ (- (System/nanoTime) start) 1e6))

(defn- eventually [f]
  (loop [n 200]
    (or (f) (when (pos? n) (Thread/sleep 10) (recur (dec n))))))

(defn- await-slots
  "Waits until `server` holds `n` accepted connections."
  [server n]
  (is (eventually #(>= (count @(:open server)) n)) (str "expected " n " active slots")))

(defmethod store/command ::barrier [_ _] nil)

(defn- flush-writer! []
  (store/write! *store* {:command ::barrier})
  (store/write! *store* {:command ::barrier}))

(defmethod store/command ::hold [_ {:keys [^CountDownLatch entered ^CountDownLatch release]}]
  (.countDown entered)
  (await! release)
  nil)

(defn- hold-writer! []
  (let [entered (latch)
        release (latch)
        held (store/submit! *store* {:command ::hold :entered entered :release release})]
    (await! entered)
    #(do (.countDown release)
         (deref held 5000 nil)
         (flush-writer!))))

(defn- await-idle!
  "Waits until `server`'s worker and expiry-completion pools have no active
  or queued tasks and all permits have returned."
  [{:keys [^ThreadPoolExecutor workers ^ThreadPoolExecutor completions
           ^Semaphore slots ^Semaphore worker-slots ^Semaphore completion-slots
           max-connections max-workers completion-capacity]}]
  (is (eventually #(and (= max-connections (.availablePermits slots))
                        (= max-workers (.availablePermits worker-slots))
                        (zero? (.getActiveCount workers))
                        (.isEmpty (.getQueue workers))
                        (or (nil? completions)
                            (and (= completion-capacity (.availablePermits completion-slots))
                                 (zero? (.getActiveCount completions))
                                 (.isEmpty (.getQueue completions))))))))

(def ^:private settled-deliveries #{"frame_written" "not_started"})

(defn- auth-audits []
  (flush-writer!)
  (vec (reverse (map :detail (read store/audit {:kind "authorization"} 200)))))

(defn- auth-audit-count []
  (flush-writer!)
  (read #(-> (sq/query % ["select count(*) as n from audit where kind = 'authorization'"])
             first
             :n)))

(defn- persisted-auth-audit-snapshot []
  (flush-writer!)
  (read (fn [db]
          (sq/with-transaction db
            {:db-count (:n (first (sq/query db ["select count(*) as n from audit where kind = 'authorization'"])))
             :from-db  (first (store/audit db {:kind "authorization"} 1))}))))

(defn- await-auth-audits!
  "Waits until at least `n` authorization audit rows exist (and when
  `settled?` is true, until the newest has settled delivery) and returns
  all authorization audit details in insertion order."
  ([n] (await-auth-audits! n true))
  ([n settled?]
   (eventually #(let [rows (auth-audits)]
                  (and (>= (count rows) n)
                       (or (not settled?)
                           (zero? n)
                           (settled-deliveries (:delivery (peek rows)))))))
   (auth-audits)))

(defn- latest-auth-audit
  "Waits until persisted SQLite authorization audit rows reach `min-count`
  (at least 1), the latest audit callback matches that persisted row by
  ID, and its delivery settles to `expected-delivery`. Fails assertions
  and returns nil on timeout instead of returning a preceding row."
  [min-count expected-delivery]
  {:pre [(settled-deliveries expected-delivery)]}
  (let [target (max 1 (long min-count))
        probe (fn []
                (let [{:keys [db-count from-db]} (persisted-auth-audit-snapshot)
                      cbs (filterv #(= "authorization" (:kind %)) @*audits*)
                      from-cb (peek cbs)
                      delivery (get-in from-db [:detail :delivery])]
                  {:db-count db-count
                   :cb-count (count cbs)
                   :from-db  from-db
                   :from-cb  from-cb
                   :delivery delivery
                   :ready?   (boolean
                              (and from-db
                                   from-cb
                                   (>= db-count target)
                                   (= (:id from-cb) (:id from-db))
                                   (= expected-delivery delivery)))}))
        matched (eventually #(let [snap (probe)]
                               (when (:ready? snap) snap)))]
    (if-let [{:keys [from-db from-cb]} matched]
      (do
        (is (= "unknown" (:delivery (:detail from-cb)))
            "immutable policy callback always emits initial delivery unknown")
        (is (= (dissoc (:detail from-cb) :delivery)
               (dissoc (:detail from-db) :delivery))
            "committed audit policy matches callback without rewriting policy")
        (:detail from-db))
      (let [{:keys [db-count cb-count from-db from-cb delivery]} (probe)]
        (is (some? matched)
            (str "timed out waiting for fresh settled authorization audit row "
                 "(expected db-count>=" target ", got db-count=" db-count
                 ", cb-count=" cb-count
                 ", db-id=" (:id from-db) ", cb-id=" (:id from-cb)
                 ", expected-delivery=" expected-delivery
                 ", got delivery=" (pr-str delivery) ")"))
        (is (>= db-count target)
            (str "expected persisted SQLite authorization audit count >= " target
                 ", got " db-count))
        (when (>= db-count target)
          (is (= expected-delivery delivery)
              (str "expected settled authorization audit delivery "
                   expected-delivery ", got " (pr-str delivery))))
        nil))))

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

(defn- link-owner [account-id]
  (read #(some-> (first (sq/query % ["select member from google_link where account_id = ?" account-id])) :member)))

(defn- apply-change!
  [{:keys [op accountId calendarId access sub working scopes] stp :setup :as c}]
  (case op
    "deselect"
    (let [db (sq/open (:path *store*))]
      (try (sq/execute! db ["delete from google_selection where calendar_id = ?" calendarId])
           (finally (sq/close! db))))

    "select"
    (let [db (sq/open (:path *store*))]
      (try
        (sq/execute! db ["insert or replace into google_selection (calendar_id, name, access_role, access)
                          values (?, ?, ?, ?)"
                         calendarId (:name c) (:accessRole c) access])
        (finally (sq/close! db))))

    "setAccess"
    (let [db (sq/open (:path *store*))]
      (try (sq/execute! db ["update google_selection set access = ? where calendar_id = ?" access calendarId])
           (finally (sq/close! db))))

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

(defn- reconnect-required-accounts []
  (vec (sort (read #(mapv :account_id (sq/query % "select account_id from google_link where state = 'reconnect_required'"))))))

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

(deftest frozen-authorize-cases-over-the-real-unix-socket
  (doseq [{:keys [case input expect]} (world/fixture "authorize")]
    (testing case
      (with-system
        (fn []
          (when-let [clock-change (first (filter #(= "clock" (:op %)) (:between input)))]
            (set-clock! (.minusMillis (Instant/parse (:now clock-change)) 500)))
          (let [line-ms (get-in input [:clock :lineMs] 0)
                late-line? (> line-ms 2000)
                served (start! "served.sock" (if late-line? {:deadline-ms 150} {}))
                foreign (start! "foreign.sock" {:peer-user "ts-egress"})
                held (vec (repeatedly (or (:slotsInUse input) 0) #(connect served)))
                before-marked (set (reconnect-required-accounts))
                before-refreshes (count (fake-google/calls *google* :refresh))]
            (try
              (when (seq held) (await-slots served (count held)))
              (script-refresh! input)
              (let [target (if (= (:egressUser overlay) (:peer input)) served foreign)
                    line (or (:raw input) (json/generate-string (:line input)))
                    timeout-case? (= "timeout" (get-in expect [:answer :reason]))
                    raw (if late-line?
                          (with-open [ch (connect target)]
                            (read-all ch))
                          (if (pos? line-ms)
                            (with-open [ch (connect target)]
                              (await-slots target 1)
                              (advance! (Duration/ofMillis line-ms))
                              (try
                                (.write ch (ByteBuffer/wrap (.getBytes (str line "\n") "UTF-8")))
                                (catch java.io.IOException _ nil))
                              (read-all ch))
                            (exchange-raw target line)))
                    lines (mapv #(json/parse-string % true) (remove str/blank? (str/split-lines raw)))
                    after-refreshes (count (fake-google/calls *google* :refresh))
                    audit (latest-auth-audit 1 (if timeout-case? "not_started" "frame_written"))]
                (if timeout-case?
                  (do
                    (is (= "" raw) "observed expiry writes no frame on the wire")
                    (is (= "not_started" (:delivery audit)))
                    (is (= {:tokenRequests (:tokenRequests expect)
                            :audit         (:audit expect)}
                           {:tokenRequests (- after-refreshes before-refreshes)
                            :audit         (dissoc audit :delivery)})))
                  (do
                    (is (= 1 (count lines)) (str "expected one answer line, got " (pr-str lines)))
                    (is (= "frame_written" (:delivery audit)))
                    (let [answer (first lines)
                          got {:answer        answer
                               :tokenRequests (- after-refreshes before-refreshes)
                               :audit         (dissoc audit :delivery)}]
                      (is (= (select-keys expect [:answer :tokenRequests :audit]) got))
                      (when (= "deny" (:decision answer))
                        (assert-no-leaks! (str case " deny") (json/generate-string answer) world-sentinels)))))
                (when-let [marked (:marked expect)]
                  (is (= marked (vec (sort (remove before-marked (reconnect-required-accounts)))))))
                (assert-no-leaks! (str case " audit") (json/generate-string audit) world-sentinels)
                (assert-no-leaks! (str case " log") (str *log*) world-sentinels))
              (finally
                (run! #(.close ^SocketChannel %) held)
                (authorize-socket/stop! served)
                (authorize-socket/stop! foreign)))))))))

(deftest exact-peer-check-uses-real-so-peercred
  (testing "default peer-user is ts-egress and refuses the test user before a line is sent"
    (let [server (authorize-socket/start! (env) (str (fs/path *dir* "default.sock")) {})
          before-audits (auth-audit-count)]
      (try
        (with-open [ch (connect server)]
          (let [raw (read-all ch)
                lines (remove str/blank? (str/split-lines raw))]
            (is (= [{:decision "deny" :reason "peer"}] (mapv #(json/parse-string % true) lines)))))
        (is (= {:decision "deny" :reason "peer" :delivery "frame_written"}
               (latest-auth-audit (inc before-audits) "frame_written")))
        (is (= [] (fake-google/calls *google* :refresh)))
        (is (str/includes? (str *log*) (str "authorize: refused peer " (pr-str me))))
        (finally
          (authorize-socket/stop! server)))))

  (testing "exact matching peer user is served"
    (let [server (start! "matched.sock")]
      (try
        (is (= {:decision "allow"
                :bearer   "ya29.FIXTURE-sub1-SENTINEL"
                :resource "c_casey-family@group.calendar.example.test"}
               (exchange server (auth-line))))
        (finally
          (authorize-socket/stop! server)))))

  (testing "unreadable SO_PEERCRED is refused as peer even when configured peer is nil"
    (let [server (start! "nil-peer.sock" {:peer-user nil})
          before-audits (auth-audit-count)
          before (count (fake-google/calls *google* :refresh))]
      (try
        (with-redefs [listener/peer-user (constantly nil)]
          (is (= {:decision "deny" :reason "peer"} (exchange server (auth-line)))))
        (is (= {:decision "deny" :reason "peer" :delivery "frame_written"}
               (latest-auth-audit (inc before-audits) "frame_written")))
        (is (= before (count (fake-google/calls *google* :refresh))))
        (finally
          (authorize-socket/stop! server))))))

(deftest one-frame-at-most-4kib-strict-utf8-and-close
  (let [server (start! "frame.sock")
        base (auth-line)
        exact-4k (str base (apply str (repeat (- 4096 (alength (.getBytes base "UTF-8"))) " ")))
        over-4k (str exact-4k " ")
        utf8-over-4k (str "{\"pa\":\"" (apply str (repeat 2044 "é")) "\"}")
        huge-64k (str "{\"pad\":\"" (apply str (repeat 65536 "a")) "\"}")]
    (try
      (is (= [4096 4097 4097]
             (mapv #(alength (.getBytes ^String % "UTF-8")) [exact-4k over-4k utf8-over-4k])))
      (is (= {:decision "allow"
              :bearer   "ya29.FIXTURE-sub1-SENTINEL"
              :resource "c_casey-family@group.calendar.example.test"}
             (exchange server exact-4k))
          "exact 4096-byte line is accepted")
      (doseq [[label bytes end?]
              [["4097 ASCII bytes" (.getBytes (str over-4k "\n") "UTF-8") false]
               ["4097 UTF-8 bytes" (.getBytes (str utf8-over-4k "\n") "UTF-8") false]
               ["64 KiB frame" (.getBytes (str huge-64k "\n") "UTF-8") false]
               ["unterminated line" (.getBytes base "UTF-8") true]
               ["empty EOF" (byte-array 0) true]
               ["invalid UTF-8" (byte-array [(unchecked-byte 0xff) (unchecked-byte 0xfe) 10]) false]]]
        (testing label
          (let [before-audits (auth-audit-count)]
            (is (= [{:decision "deny" :reason "malformed"}] (exchange-bytes server bytes end?)))
            (is (= {:decision "deny" :reason "malformed" :delivery "frame_written"}
                   (latest-auth-audit (inc before-audits) "frame_written"))))))
      (testing "4097 bytes without LF refuses immediately at the socket frame limit without waiting for timeout"
        (let [before-audits (auth-audit-count)
              started (System/nanoTime)
              answers (exchange-bytes server (.getBytes over-4k "UTF-8") false)]
          (is (= [{:decision "deny" :reason "malformed"}] answers))
          (is (< (millis-since started) 500))
          (is (= {:decision "deny" :reason "malformed" :delivery "frame_written"}
                 (latest-auth-audit (inc before-audits) "frame_written")))))
      (testing "only one frame per connection is answered before closing"
        (let [before-audits (auth-audit-count)
              two-lines (.getBytes (str base "\n" base "\n") "UTF-8")
              answers (exchange-bytes server two-lines false)]
          (is (= [{:decision "allow"
                   :bearer   "ya29.FIXTURE-sub1-SENTINEL"
                   :resource "c_casey-family@group.calendar.example.test"}]
                 answers))
          (is (= (inc before-audits) (auth-audit-count)))))
      (is (= 1 (count (fake-google/calls *google* :refresh))) "malformed frames trigger no refreshes")
      (finally
        (authorize-socket/stop! server)))))

(deftest eight-independent-slots-and-immediate-busy-without-queueing
  (let [server (start! "slots.sock")
        held (vec (repeatedly 8 #(connect server)))]
    (try
      (await-slots server 8)
      (doseq [_ (range 2)]
        (let [before-audits (count (auth-audits))
              started (System/nanoTime)
              ans (exchange server (auth-line))]
          (is (= {:decision "deny" :reason "busy"} ans))
          (is (< (millis-since started) 300) "busy answers immediately without queueing")
          (is (= {:decision "deny" :reason "busy" :delivery "frame_written"}
                 (latest-auth-audit (inc before-audits) "frame_written")))))
      (is (= [] (fake-google/calls *google* :refresh)))
      (run! #(.close ^SocketChannel %) held)
      (is (eventually #(zero? (count @(:open server)))) "closing releases all 8 slots")
      (is (= "allow" (:decision (exchange server (auth-line)))) "a new request succeeds once slots free")
      (finally
        (run! #(.close ^SocketChannel %) held)
        (authorize-socket/stop! server)))))

(defn- seed-decide-credential! []
  (store/write! *store* {:command    :credential/create
                         :actor      "casey@example.test"
                         :credential {:name        "BRK_DECIDE01"
                                      :vault       "v1"
                                      :item        "i1"
                                      :field       "f1"
                                      :vault-title "Vault"
                                      :item-title  "Item"
                                      :field-label "Token"
                                      :header      "Authorization"
                                      :hosts       ["api.example.test"]}})
  (store/write! *store* {:command     :assignment/assign
                         :actor       "casey@example.test"
                         :credentials ["BRK_DECIDE01"]
                         :subjects    ["tag:t3-casey"]
                         :mode        "inject"
                         :approval    "auto"}))

(def ^:private decide-request
  (json/generate-string {:op         "decide"
                         :identity   "tag:t3-casey"
                         :node       "t3-casey"
                         :groups     ["agents"]
                         :modes      ["inject"]
                         :credential "BRK_DECIDE01"
                         :host       "api.example.test"
                         :header     "Authorization"
                         :mode       "inject"}))

(defn- decide-exchange [server line]
  (with-open [ch (connect server)]
    (.write ch (ByteBuffer/wrap (.getBytes (str line "\n") "UTF-8")))
    (.shutdownOutput ch)
    (let [lines (remove str/blank? (str/split-lines (read-all ch)))]
      (is (= 1 (count lines)))
      (json/parse-string (first lines) true))))

(deftest ordinary-decide-responds-independently-during-eight-slow-refresh-waits
  (seed-decide-credential!)
  (let [auth-server (start! "authorize.sock")
        decide-server (decide-socket/start! *store* (str (fs/path *dir* "decide.sock")) {})
        requests [(auth-line)
                  (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                              "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"})
                  (auth-line {"definition" {"id" "66666666-7777-4888-8999-aaaaaaaaaaaa" "name" "google-calendar-viki"}
                              "member" "viki"
                              "accountId" "acct_vikisharedaaaaaaaaaaaaaaaa"
                              "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaac"})
                  (auth-line {"accountId" "acct_caseyclubaaaaaaaaaaaaaaaaa"
                              "calendarId" "cal_clubaaaaaaaaaaaaaaaaaaaaaa"})
                  (auth-line {"definition" {"id" "66666666-7777-4888-8999-aaaaaaaaaaaa" "name" "google-calendar-viki"}
                              "member" "viki"
                              "accountId" "acct_vikiclubaaaaaaaaaaaaaaaaaa"
                              "calendarId" "cal_clubaaaaaaaaaaaaaaaaaaaaab"})
                  (auth-line {"definition" {"id" "66666666-7777-4888-8999-aaaaaaaaaaaa" "name" "google-calendar-viki"}
                              "member" "viki"
                              "operation" "calendar.calendarList.list"
                              "access" "setup"
                              "accountId" "acct_vikinewaaaaaaaaaaaaaaaaaaa"
                              "calendarId" nil
                              "setup" "stp_vikinewopenaaaaaaaaaaaaaa"})
                  (auth-line)
                  (auth-line {"accountId" "acct_caseyclubaaaaaaaaaaaaaaaaa"
                              "calendarId" "cal_clubaaaaaaaaaaaaaaaaaaaaaa"})]]
    (try
      (testing "while all 8 authorize slots block on slow refreshes, decide answers immediately and 9th gets busy"
        (let [refreshes-started (CountDownLatch. 4)
              release (latch)]
          (fake-google/script! *google* :refresh
                               (fn [_]
                                 (.countDown refreshes-started)
                                 (await! release)
                                 :ok))
          (let [slow (mapv #(future (exchange auth-server %)) requests)]
            (try
              (await-slots auth-server 8)
              (is (.await refreshes-started 5 TimeUnit/SECONDS) "all four distinct subjects are refreshing")
              (let [started (System/nanoTime)
                    decides (vec (repeatedly 8 #(future (decide-exchange decide-server decide-request))))
                    results (mapv #(deref % 2000 ::hung) decides)
                    elapsed (millis-since started)]
                (is (< elapsed 1000) (str "ordinary decides answered independently in ms: " elapsed))
                (is (every? #(= {:decision "allow"
                                 :approval nil
                                 :secret   {:vault "v1" :item "i1" :field "f1"}
                                 :inject   {:header "Authorization"}}
                                %)
                            results))
                (is (= {:decision "deny" :reason "malformed"}
                       (decide-exchange decide-server (auth-line)))
                    "decide.sock refuses connector-authorize and never returns a bearer"))
              (let [started (System/nanoTime)]
                (is (= {:decision "deny" :reason "busy"} (exchange auth-server (auth-line))))
                (is (< (millis-since started) 300)))
              (finally
                (.countDown release)))
            (let [auth-results (mapv #(deref % 5000 ::hung) slow)]
              (is (every? #(= "allow" (:decision %)) auth-results))
              (is (eventually #(zero? (count @(:open auth-server)))))))))

      (testing "when all 8 slow refreshes exceed the 2 s deadline, all 8 time out, free slots, and decide stays fast"
        (advance! (Duration/ofHours 2))
        (let [{fresh-stp :setup} (setup/open! *reg* "viki" "acct_vikinewaaaaaaaaaaaaaaaaaaa")
              timeout-requests (assoc requests 5
                                      (auth-line {"definition" {"id" "66666666-7777-4888-8999-aaaaaaaaaaaa" "name" "google-calendar-viki"}
                                                  "member" "viki"
                                                  "operation" "calendar.calendarList.list"
                                                  "access" "setup"
                                                  "accountId" "acct_vikinewaaaaaaaaaaaaaaaaaaa"
                                                  "calendarId" nil
                                                  "setup" fresh-stp}))
              refreshes-started (CountDownLatch. 4)
              release (latch)]
          (fake-google/script! *google* :refresh
                               (fn [_]
                                 (.countDown refreshes-started)
                                 (await! release)
                                 :ok))
          (let [started (System/nanoTime)
                slow (mapv #(future (exchange-raw auth-server %)) timeout-requests)]
            (try
              (await-slots auth-server 8)
              (is (.await refreshes-started 5 TimeUnit/SECONDS))
              (let [decide-start (System/nanoTime)
                    decides (vec (repeatedly 8 #(future (decide-exchange decide-server decide-request))))
                    results (mapv #(deref % 1000 ::hung) decides)]
                (is (< (millis-since decide-start) 800))
                (is (every? #(= "allow" (:decision %)) results)))
              (is (= {:decision "deny" :reason "busy"} (exchange auth-server (auth-line))))
              (let [auth-results (mapv #(deref % 4000 ::hung) slow)
                    elapsed (millis-since started)]
                (is (= (vec (repeat 8 "")) auth-results)
                    "all 8 close without writing a late frame or bearer")
                (is (<= 1800 elapsed 2800) (str "elapsed ms: " elapsed))
                (is (eventually #(zero? (count @(:open auth-server)))) "all 8 slots freed at deadline"))
              (finally
                (.countDown release))))
          (is (eventually #(contains? @(:tokens *coord*) 1)) "late refresh still fills cache")
          (is (= "allow" (:decision (exchange auth-server (auth-line)))) "subsequent request succeeds")))
      (finally
        (decide-socket/stop! decide-server)
        (authorize-socket/stop! auth-server)))))

(deftest two-second-total-deadline-from-accept-covers-all-stages-and-blocks-late-allow
  (testing "stalled frame closes at the default 2 s deadline from accept with no frame and not_started audit"
    (let [server (start! "slow-frame.sock")
          before-audits (count (auth-audits))]
      (try
        (let [started (System/nanoTime)
              raw (with-open [ch (connect server)]
                    (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                    (read-all ch))
              elapsed (millis-since started)]
          (is (= "" raw))
          (is (<= 1800 elapsed 2600) (str "elapsed ms: " elapsed))
          (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
                 (latest-auth-audit (inc before-audits) "not_started")))
          (is (= [] (fake-google/calls *google* :refresh)))
          (is (eventually #(zero? (count @(:open server))))))
        (finally
          (authorize-socket/stop! server)))))

  (testing "slow peer lookup consumes the total budget across frame read and refresh"
    (let [server (start! "slow-peer.sock" {:deadline-ms 600})
          before-audits (count (auth-audits))
          real-peer listener/peer-user]
      (try
        (with-redefs [listener/peer-user (fn [ch] (Thread/sleep 350) (real-peer ch))]
          (fake-google/script! *google* :refresh (fn [_] (Thread/sleep 400) :ok))
          (let [started (System/nanoTime)
                raw (exchange-raw server (auth-line))
                elapsed (millis-since started)]
            (is (= "" raw))
            (is (<= 550 elapsed 900) (str "elapsed ms: " elapsed))
            (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
                   (select-keys (latest-auth-audit (inc before-audits) "not_started")
                                [:decision :reason :delivery])))))
        (finally
          (authorize-socket/stop! server)))))

  (testing "peer lookup past the deadline refuses before reading buffered input"
    (let [server (start! "peer-over.sock" {:deadline-ms 200})
          before-audits (count (auth-audits))
          before-refreshes (count (fake-google/calls *google* :refresh))
          real-peer listener/peer-user]
      (try
        (with-redefs [listener/peer-user (fn [ch] (Thread/sleep 300) (real-peer ch))]
          (is (= "" (exchange-raw server (auth-line))))
          (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
                 (latest-auth-audit (inc before-audits) "not_started")))
          (is (= before-refreshes (count (fake-google/calls *google* :refresh)))))
        (finally
          (authorize-socket/stop! server)))))

  (testing "queued refresh behind a held subject lock times out at the deadline without calling Google"
    (let [server (start! "queued.sock" {:deadline-ms 400})
          shared-line (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                                  "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"})
          before-refreshes (count (fake-google/calls *google* :refresh))
          release (hold-writer!)
          {:keys [location cookie]} (coordinator/start-consent! *coord* {:member "viki" :intent "add"})
          consent (future (coordinator/finish-consent! *coord*
                                                       {:member "viki"
                                                        :actor  "viki@example.test"
                                                        :cookie cookie
                                                        :params (fake-google/consent! *google* location "100000000000000000002")}))]
      (try
        (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))))
        (let [started (System/nanoTime)
              raw (exchange-raw server shared-line)
              elapsed (millis-since started)]
          (is (= "" raw))
          (is (<= 350 elapsed 750) (str "elapsed ms: " elapsed)))
        (finally
          (release)
          (deref consent 5000 nil)
          (authorize-socket/stop! server)))
      (Thread/sleep 150)
      (is (= before-refreshes (count (fake-google/calls *google* :refresh))))))

  (testing "blocked store writer during recheck times out without auditing allow and watchdog does not wait on SQLite"
    (let [server (start! "recheck.sock" {:deadline-ms 350})
          before-audits (auth-audit-count)
          _ (fake-google/script! *google* :refresh (constantly :ok))
          release (hold-writer!)]
      (try
        (let [started (System/nanoTime)
              raw (exchange-raw server (auth-line))
              elapsed (millis-since started)]
          (is (= "" raw))
          (is (< elapsed 750) (str "watchdog closed without waiting on SQLite writer; ms: " elapsed))
          (is (eventually #(zero? (count @(:open server))))
              "live slot released while SQLite writer is still held"))
        (finally
          (release)
          (authorize-socket/stop! server)))
      (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
             (select-keys (latest-auth-audit (inc before-audits) "not_started")
                          [:decision :reason :delivery]))))))

(deftest stop-cleans-up-socket-closes-open-connections-and-restart-serves
  (let [path (fs/path *dir* "authorize.sock")
        server (start! "authorize.sock")
        stalled (connect server)]
    (try
      (is (= "rw-rw----" (fs/posix->str (fs/posix-file-permissions path))))
      (await-slots server 1)
      (is (= "allow" (:decision (exchange server (auth-line)))))
      (authorize-socket/stop! server)
      (is (not (fs/exists? path)) "stop removes the socket file")
      (is (closed-within? stalled 2000) "stop closes open connections")
      (finally
        (.close stalled)))
    (with-open [_stale (doto (ServerSocketChannel/open StandardProtocolFamily/UNIX)
                         (.bind (UnixDomainSocketAddress/of path)))])
    (let [restarted (start! "authorize.sock")]
      (try
        (is (= "rw-rw----" (fs/posix->str (fs/posix-file-permissions path))))
        (is (= {:decision "allow"
                :bearer   "ya29.FIXTURE-sub1-SENTINEL"
                :resource "c_casey-family@group.calendar.example.test"}
               (exchange restarted (auth-line)))
            "restart replaces a stale socket and serves again")
        (finally
          (authorize-socket/stop! restarted))))))

(deftest audit-and-redaction-leak-no-secrets-to-audit-logs-denies-or-db
  (let [served (start! "served.sock" {:deadline-ms 250})
        foreign (start! "foreign.sock" {:peer-user "ts-egress"})
        planted-bearer "ya29.PLANTED-CALLER-SENTINEL"
        planted-cal "c_planted-caller@group.calendar.example.test"
        planted-refresh "1//PLANTED-REFRESH-SENTINEL"
        deny-answers (atom [])
        record-deny! (fn [ans] (when (= "deny" (:decision ans)) (swap! deny-answers conj ans)) ans)]
    (try
      (let [allow-ans (exchange served (auth-line))]
        (is (= "allow" (:decision allow-ans)))
        (is (= "ya29.FIXTURE-sub1-SENTINEL" (:bearer allow-ans)) "positive control: allow carries bearer")
        (is (= "c_casey-family@group.calendar.example.test" (:resource allow-ans)) "positive control: allow carries resource"))
      (is (= "allow" (:decision (exchange served (auth-line {"operation" "calendar.calendarList.list"
                                                             "access" "setup"
                                                             "calendarId" nil
                                                             "setup" "stp_caseypersonalopenaaaaaaaa"})))))
      (fake-google/script! *google* :refresh (constantly :rotate))
      (advance! (Duration/ofHours 1))
      (is (= "allow" (:decision (exchange served (auth-line)))))
      (fake-google/script! *google* :refresh (constantly :invalid-grant))
      (record-deny! (exchange served (auth-line {"accountId" "acct_caseysharedaaaaaaaaaaaaaaa"
                                                 "calendarId" "cal_familyaaaaaaaaaaaaaaaaaaab"})))
      (record-deny! (exchange foreign (auth-line)))
      (record-deny! (exchange served (json/generate-string {"op" "connector-authorize"
                                                            "bad" planted-bearer
                                                            "cal" planted-cal
                                                            "ref" planted-refresh})))
      (record-deny! (exchange served (str "{\"pad\":\"" planted-bearer (apply str (repeat 4096 "x")) "\"}")))
      (with-open [ch (connect served)]
        (is (= "" (read-all ch))))
      (let [held (vec (repeatedly 8 #(connect served)))]
        (try
          (await-slots served 8)
          (record-deny! (exchange served (auth-line)))
          (finally
            (run! #(.close ^SocketChannel %) held)
            (is (eventually #(zero? (count @(:open served))))))))
      (finally
        (authorize-socket/stop! served)
        (authorize-socket/stop! foreign)))
    (flush-writer!)
    (let [all-tokens (map str/lower-case (concat (fake-google/tokens *google*)
                                                 (map :bearer (vals (:tokens overlay)))))
          access-tokens (map str/lower-case (concat (filter #(str/starts-with? % "fake-access")
                                                            (fake-google/tokens *google*))
                                                    (map :bearer (vals (:tokens overlay)))))
          planted (map str/lower-case [planted-bearer planted-cal planted-refresh])
          all-sentinels (concat world-sentinels ["stp_caseypersonalopenaaaaaaaa" "fixture-grant-"] all-tokens planted)
          audit-rows (read store/audit {:kind "authorization"} 100)
          reasons (set (map #(get-in % [:detail :reason]) audit-rows))
          log-text (str *log*)]
      (is (pos? (count access-tokens)) "positive control: access tokens were minted")
      (is (= #{nil "reconnect_required" "peer" "malformed" "timeout" "busy"} reasons)
          "every refusal and allow wrote its authorization audit row")
      (is (str/includes? log-text "authorize: refused peer") "positive control: scan reads stderr log")
      (is (str/includes? log-text "authorize: refused a connection: too many open"))
      (assert-no-leaks! "all audit rows" (json/generate-string (read store/audit {} 200)) all-sentinels)
      (assert-no-leaks! "deny wire answers" (json/generate-string @deny-answers) all-sentinels)
      (assert-no-leaks! "stderr log" log-text
                        (concat all-sentinels ["acct_" "cal_" "1111" "6666" "google-calendar" "xxxx"]))
      (let [db (sq/open (:path *store*))]
        (sq/query db "pragma wal_checkpoint(truncate)")
        (sq/close! db))
      (let [db-text (str/join (for [f [(:path *store*) (str (:path *store*) "-wal")]
                                    :when (fs/exists? f)]
                                (String. ^bytes (fs/read-all-bytes f) "ISO-8859-1")))]
        (assert-no-leaks! "database file and WAL" db-text (concat access-tokens [planted-bearer]))))))

(defn- await-uninterruptibly! [^CountDownLatch l ms]
  (let [end (+ (System/nanoTime) (* (long ms) 1000000))]
    (loop []
      (let [left (- end (System/nanoTime))]
        (when (pos? left)
          (when-not (try (.await l left TimeUnit/NANOSECONDS)
                         (catch InterruptedException _ false))
            (recur)))))))

(deftest stalled-dispatch-peer-and-clock-skew-bound-elapsed-time-and-recover-capacity
  (testing "slow peer lookup times out at the monotonic budget and frees capacity immediately"
    (let [server (start! "slow-peer-bound.sock" {:deadline-ms 200 :max-connections 1})
          real-peer listener/peer-user
          before-audits (auth-audit-count)
          before-refreshes (count (fake-google/calls *google* :refresh))]
      (try
        (with-redefs [listener/peer-user (fn [ch] (Thread/sleep 1500) (real-peer ch))]
          (let [started (System/nanoTime)
                raw (exchange-raw server (auth-line))
                elapsed (millis-since started)]
            (is (= "" raw))
            (is (<= 150 elapsed 550) (str "slow peer elapsed ms: " elapsed))))
        (let [rows (await-auth-audits! (inc before-audits))]
          (is (= (inc before-audits) (count rows)) "single timeout audit written")
          (is (= {:decision "deny" :reason "timeout" :delivery "not_started"} (peek rows))))
        (is (= before-refreshes (count (fake-google/calls *google* :refresh))))
        (is (eventually #(zero? (count @(:open server)))) "slot released at deadline")
        (let [started (System/nanoTime)
              ans (exchange server (auth-line))
              elapsed (millis-since started)]
          (is (= "allow" (:decision ans)) "worker and single slot recover immediately")
          (is (< elapsed 500) (str "recovery request elapsed ms: " elapsed)))
        (finally
          (authorize-socket/stop! server)))))

  (testing "stalled worker dispatch times out at the accept budget and frees capacity immediately"
    (let [server (start! "stalled-dispatch.sock" {:deadline-ms 200 :max-connections 1})
          real-run @#'listener/run-connection
          before-audits (auth-audit-count)
          before-refreshes (count (fake-google/calls *google* :refresh))]
      (try
        (with-redefs [listener/run-connection (fn [conn] (Thread/sleep 1500) (real-run conn))]
          (let [started (System/nanoTime)
                raw (exchange-raw server (auth-line))
                elapsed (millis-since started)]
            (is (= "" raw))
            (is (<= 150 elapsed 550) (str "stalled dispatch elapsed ms: " elapsed))))
        (let [rows (await-auth-audits! (inc before-audits))]
          (is (= (inc before-audits) (count rows)) "single timeout audit written")
          (is (= {:decision "deny" :reason "timeout" :delivery "not_started"} (peek rows))))
        (is (= before-refreshes (count (fake-google/calls *google* :refresh))))
        (is (eventually #(zero? (count @(:open server)))) "slot released promptly")
        (let [started (System/nanoTime)
              ans (exchange server (auth-line))
              elapsed (millis-since started)]
          (is (= "allow" (:decision ans)) "worker recovers cleanly after dispatch cancel")
          (is (< elapsed 500) (str "recovery request elapsed ms: " elapsed)))
        (finally
          (authorize-socket/stop! server)))))

  (testing "backward wall-clock jump does not extend the monotonic accept budget"
    (advance! (Duration/ofHours 2))
    (let [server (start! "clock-backward.sock" {:deadline-ms 250 :max-connections 1})
          before-audits (count (auth-audits))
          offset *offset*
          release (latch)]
      (try
        (fake-google/script! *google* :refresh
                             (fn [_]
                               (swap! offset #(.plus ^Duration % (Duration/ofSeconds -30)))
                               (await! release)
                               :ok))
        (let [started (System/nanoTime)
              raw (exchange-raw server (auth-line))
              elapsed (millis-since started)]
          (is (= "" raw))
          (is (<= 200 elapsed 650) (str "backward clock elapsed ms: " elapsed))
          (is (eventually #(zero? (count @(:open server)))) "slot released at monotonic deadline")
          (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
                 (select-keys (latest-auth-audit (inc before-audits) "not_started")
                              [:decision :reason :delivery]))))
        (finally
          (.countDown release)
          (authorize-socket/stop! server))))))

(deftest serialization-and-write-delays-stay-within-monotonic-budget-with-no-late-allow
  (testing "slow serialization after committed allow closes at monotonic budget with no bearer, immutable allow, and not_started"
    (let [server (start! "slow-encode.sock" {:deadline-ms 250 :max-connections 1})
          real-encode listener/encode-line
          before-audits (auth-audit-count)]
      (try
        (with-redefs [listener/encode-line (fn [resp]
                                             (when (= "allow" (get resp "decision"))
                                               (Thread/sleep 1200))
                                             (real-encode resp))]
          (let [started (System/nanoTime)
                raw (exchange-raw server (auth-line))
                elapsed (millis-since started)]
            (is (= "" raw))
            (is (not (str/includes? raw "ya29.")))
            (is (<= 200 elapsed 650) (str "slow encode elapsed ms: " elapsed))))
        (is (= (inc before-audits) (auth-audit-count)) "no competing timeout audit after committed allow")
        (is (= {:decision "allow" :reason nil :delivery "not_started"}
               (select-keys (latest-auth-audit (inc before-audits) "not_started")
                            [:decision :reason :delivery])))
        (is (eventually #(zero? (count @(:open server)))) "slot released at deadline")
        (let [started (System/nanoTime)
              ans (exchange server (auth-line))
              elapsed (millis-since started)]
          (is (= "allow" (:decision ans)) "worker recovers cleanly after encode timeout")
          (is (< elapsed 500) (str "recovery elapsed ms: " elapsed)))
        (finally
          (authorize-socket/stop! server)))))

  (testing "stalled socket write closes channel at monotonic budget with no allow, no second audit, and immediate recovery"
    (let [server (start! "stalled-write.sock" {:deadline-ms 250 :max-connections 1})
          real-write @#'listener/write-channel!
          before-audits (auth-audit-count)]
      (try
        (with-redefs [listener/write-channel! (fn [conn ^bytes data allow?]
                                                (when (str/includes? (String. data "UTF-8") "\"allow\"")
                                                  (Thread/sleep 1500))
                                                (real-write conn data allow?))]
          (let [started (System/nanoTime)
                raw (exchange-raw server (auth-line))
                elapsed (millis-since started)]
            (is (= "" raw) "stalled write aborts without writing a late allow or partial interleaved reply")
            (is (<= 200 elapsed 650) (str "stalled write elapsed ms: " elapsed))))
        (is (= (inc before-audits) (auth-audit-count)) "socket does not emit a second audit on write abort")
        (is (= {:decision "allow" :reason nil :delivery "not_started"}
               (select-keys (latest-auth-audit (inc before-audits) "not_started")
                            [:decision :reason :delivery]))
            "write-channel! exited before attempting any socket write")
        (is (eventually #(zero? (count @(:open server)))) "slot released at deadline")
        (let [started (System/nanoTime)
              ans (exchange server (auth-line))
              elapsed (millis-since started)]
          (is (= "allow" (:decision ans)) "worker recovers cleanly after write abort")
          (is (< elapsed 500) (str "recovery elapsed ms: " elapsed)))
        (finally
          (authorize-socket/stop! server)))))

  (testing "delayed watchdog still blocks late allow bearer at the write boundary"
    (let [server (start! "delayed-write-wd.sock" {:deadline-ms 150 :max-connections 1})
          real-write @#'listener/write-channel!
          before-audits (auth-audit-count)]
      (try
        (with-redefs [listener/write-channel! (fn [conn ^bytes data allow?]
                                                (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 500))
                                                (Thread/sleep 220)
                                                (real-write conn data allow?))]
          (let [raw (exchange-raw server (auth-line))]
            (is (= "" raw) "delayed watchdog cannot leak a late bearer past the monotonic deadline")
            (is (not (str/includes? raw "ya29.")))))
        (is (= (inc before-audits) (auth-audit-count)))
        (is (= {:decision "allow" :reason nil :delivery "not_started"}
               (select-keys (latest-auth-audit (inc before-audits) "not_started")
                            [:decision :reason :delivery])))
        (finally
          (authorize-socket/stop! server))))))

(deftest bounded-leftover-work-and-reader-worker-recovery
  (testing "8 expired blocked peer lookups release live permits once at expiry, allow healthy requests before release, and bound repeated leftovers"
    (let [server (start! "bounded-leftover.sock" {:deadline-ms 150 :max-connections 8})
          real-peer listener/peer-user
          entered1 (CountDownLatch. 8)
          entered2 (CountDownLatch. 8)
          release (latch)
          mode (atom :wave1)]
      (try
        (with-redefs [listener/peer-user (fn [ch]
                                           (case @mode
                                             :wave1 (do (.countDown entered1)
                                                        (await-uninterruptibly! release 5000)
                                                        (real-peer ch))
                                             :wave2 (do (.countDown entered2)
                                                        (await-uninterruptibly! release 5000)
                                                        (real-peer ch))
                                             :healthy (real-peer ch)))]
          (let [started (System/nanoTime)
                w1 (vec (repeatedly 8 #(future (exchange-raw server (auth-line)))))
                w1-results (mapv #(deref % 2000 ::hung) w1)
                elapsed (millis-since started)]
            (is (= (vec (repeat 8 "")) w1-results))
            (is (<= 120 elapsed 600) (str "all 8 timed out at monotonic deadline, ms: " elapsed))
            (is (.await entered1 1 TimeUnit/SECONDS))
            (is (= 8 (.availablePermits ^Semaphore (:slots server)))
                "all 8 live connection permits are released at expiry before leftover workers exit")
            (is (zero? (count @(:open server))))
            (is (= 8 (.availablePermits ^Semaphore (:worker-slots server)))
                "8 of 16 bounded worker permits remain occupied by leftover lookups")
            (reset! mode :healthy)
            (let [hstart (System/nanoTime)
                  healthy (exchange server (auth-line))]
              (is (= "allow" (:decision healthy))
                  "healthy request succeeds after 8 expired blocked lookups before releasing them")
              (is (< (millis-since hstart) 500)))
            (is (eventually #(= 8 (.availablePermits ^Semaphore (:worker-slots server)))))
            (reset! mode :wave2)
            (let [w2 (vec (repeatedly 8 #(future (exchange-raw server (auth-line)))))
                  w2-results (mapv #(deref % 2000 ::hung) w2)]
              (is (= (vec (repeat 8 "")) w2-results))
              (is (.await entered2 1 TimeUnit/SECONDS)))
            (reset! mode :healthy)
            (doseq [_ (range 3)]
              (let [bstart (System/nanoTime)
                    ans (exchange server (auth-line))]
                (is (= {:decision "deny" :reason "busy"} ans)
                    "repeated pathological leftovers exhaust bounded worker pool and fail closed with busy")
                (is (< (millis-since bstart) 300))))
            (is (<= (.getPoolSize ^ThreadPoolExecutor (:workers server)) 16)
                "worker pool size never exceeds bounded max-workers")))
        (.countDown release)
        (is (eventually #(= 16 (.availablePermits ^Semaphore (:worker-slots server))))
            "all worker permits return once leftover lookups finish")
        (is (= 8 (.availablePermits ^Semaphore (:slots server)))
            "live connection permits were released exactly once at expiry, never double-released on worker exit")
        (let [recovered (mapv #(deref % 2000 ::hung)
                              (vec (repeatedly 4 #(future (exchange server (auth-line))))))]
          (is (= (vec (repeat 4 "allow")) (mapv :decision recovered))
              "server recovers cleanly after all leftover lookups exit"))
        (finally
          (.countDown release)
          (authorize-socket/stop! server)))))

  (testing "store reader exhaustion times out within budget and recovers both readers and workers"
    (let [server (start! "reader-exhaust.sock" {:deadline-ms 200 :max-connections 4})
          held (CountDownLatch. 4)
          release (latch)
          holders (vec (repeatedly 4 #(future (store/read *store* (fn [_]
                                                                    (.countDown held)
                                                                    (await! release))))))]
      (try
        (is (.await held 2 TimeUnit/SECONDS) "all 4 store readers are held")
        (let [started (System/nanoTime)
              reqs (vec (repeatedly 4 #(future (exchange-raw server (auth-line)))))
              results (mapv #(deref % 2000 ::hung) reqs)
              elapsed (millis-since started)]
          (is (= (vec (repeat 4 "")) results))
          (is (<= 150 elapsed 650) (str "reader exhaustion timeout elapsed ms: " elapsed))
          (is (eventually #(zero? (count @(:open server)))) "all 4 listener slots released"))
        (.countDown release)
        (run! #(deref % 2000 nil) holders)
        (let [recovered (mapv #(deref % 2000 ::hung)
                              (vec (repeatedly 4 #(future (exchange server (auth-line))))))]
          (is (= (vec (repeat 4 "allow")) (mapv :decision recovered))
              "store readers and listener workers all recover"))
        (finally
          (.countDown release)
          (run! #(deref % 2000 nil) holders)
          (authorize-socket/stop! server))))))

(deftest stop-drains-active-handlers-before-closing-store
  (let [local-dir (fs/create-temp-dir {:prefix "ts-broker-auth-drain"})
        db-path (str (fs/path local-dir "broker.db"))
        clock #(Instant/now)
        google (fake-google/start! :clock clock)
        local-store (store/start! db-path {:audit-out (constantly nil) :clock clock :readers 2})
        local-coord (coordinator/coordinator local-store (fake-google/client google) {:consent? true :clock clock})
        local-reg (setup/registry local-store definitions {:clock clock})
        local-env {:store local-store :coordinator local-coord :registry local-reg :definitions definitions}
        in-handler (latch)
        handler-done (atom false)
        real-peer listener/peer-user]
    (world/seed! db-path transport-world)
    (seed-google! google)
    (let [server (authorize-socket/start! local-env
                                          (str (fs/path local-dir "drain.sock"))
                                          {:peer-user me :deadline-ms 5000 :max-connections 2})]
      (try
        (with-redefs [listener/peer-user (fn [ch]
                                           (store/read local-store
                                                       (fn [_]
                                                         (.countDown in-handler)
                                                         (await-uninterruptibly! (latch) 180)
                                                         (reset! handler-done true)))
                                           (real-peer ch))]
          (let [client (future (exchange-bytes server (.getBytes (str (auth-line) "\n") "UTF-8") false))]
            (is (.await in-handler 2 TimeUnit/SECONDS) "handler holds a store reader")
            (let [stop-start (System/nanoTime)]
              (authorize-socket/stop! server)
              (is @handler-done "stop! waited for active handler and store reader to finish before returning")
              (is (>= (millis-since stop-start) 120) "stop! actually drained the active handler")
              (is (.isTerminated ^java.util.concurrent.ThreadPoolExecutor (:workers server)))
              (is (.isTerminated ^java.util.concurrent.ScheduledExecutorService (:timer server)))
              (is (empty? @(:open server)))
              (is (not (fs/exists? (:path server)))))
            (deref client 2000 nil)))
        (let [store-stop-start (System/nanoTime)]
          (store/stop! local-store)
          (is (< (millis-since store-stop-start) 1500)
              "store/stop! closes cleanly with all readers returned"))
        (is (nil? (authorize-socket/stop! server)) "second stop! call is idempotent")
        (finally
          (authorize-socket/stop! server)
          (setup/stop! local-reg)
          (fake-google/stop! google)
          (fs/delete-tree local-dir))))))

(deftest stop-signals-drain-failure-before-store-close-and-recovers-on-retry
  (testing "authorize-socket/stop! with 50ms drain and held worker throws ::drain-timeout, prevents premature store/stop!, and drains on retry"
    (let [local-dir (fs/create-temp-dir {:prefix "ts-broker-auth-drain-fail"})
          db-path (str (fs/path local-dir "broker.db"))
          clock #(Instant/now)
          google (fake-google/start! :clock clock)
          local-store (store/start! db-path {:audit-out (constantly nil) :clock clock :readers 2})
          local-coord (coordinator/coordinator local-store (fake-google/client google) {:consent? true :clock clock})
          local-reg (setup/registry local-store definitions {:clock clock})
          local-env {:store local-store :coordinator local-coord :registry local-reg :definitions definitions}
          in-handler (latch)
          release (latch)
          closed-prematurely (atom false)
          real-peer listener/peer-user]
      (world/seed! db-path transport-world)
      (seed-google! google)
      (let [server (authorize-socket/start! local-env
                                            (str (fs/path local-dir "drain-fail.sock"))
                                            {:peer-user       me
                                             :deadline-ms     5000
                                             :max-connections 2
                                             :stop-timeout-ms 50})]
        (try
          (with-redefs [listener/peer-user (fn [ch]
                                             (store/read local-store
                                                         (fn [_]
                                                           (.countDown in-handler)
                                                           (await-uninterruptibly! release 5000)))
                                             (real-peer ch))]
            (let [client (future (exchange-bytes server (.getBytes (str (auth-line) "\n") "UTF-8") false))]
              (is (.await in-handler 2 TimeUnit/SECONDS) "handler holds a store reader")
              (let [ex (try
                         (authorize-socket/stop! server)
                         (store/stop! local-store)
                         (reset! closed-prematurely true)
                         nil
                         (catch clojure.lang.ExceptionInfo e e))]
                (is (some? ex) "stop! threw on undrained worker")
                (is (= ::listener/drain-timeout (:type (ex-data ex))))
                (is (false? (:workers-terminated? (ex-data ex))))
                (is (false? @closed-prematurely) "caller did not fall through into store/stop!")
                (is (.isAlive ^Thread (:thread local-store)) "store writer stayed open"))
              (.countDown release)
              (deref client 2000 nil)
              (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000}))
                  "retrying stop! after release drains cleanly")
              (is (.isTerminated ^ThreadPoolExecutor (:workers server)))
              (is (= 2 (.size ^LinkedBlockingQueue (:pool local-store))))
              (store/stop! local-store)
              (is (not (.isAlive ^Thread (:thread local-store))))))
          (finally
            (.countDown release)
            (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))
            (setup/stop! local-reg)
            (when (.isAlive ^Thread (:thread local-store))
              (store/stop! local-store))
            (fake-google/stop! google)
            (fs/delete-tree local-dir))))))

  (testing "main/stop! aborts before store/stop! on listener drain timeout and succeeds on retry after release"
    (let [local-dir (fs/create-temp-dir {:prefix "ts-broker-main-drain-fail"})
          db-path (str (fs/path local-dir "broker.db"))
          local-store (store/start! db-path {:audit-out (constantly nil) :readers 2})
          ui (http/start! {:socket      (str (fs/path local-dir "ui.sock"))
                           :ctx         {:store local-store :clock #(Instant/now)}
                           :pages       {}
                           :actions     {}
                           :css         ""
                           :datastar-js ""
                           :members     nil})
          decide (assoc (decide-socket/start! local-store (str (fs/path local-dir "decide.sock")) {})
                        :stop-timeout-ms 50)
          system {:store local-store :socket decide :http ui}
          in-handler (latch)
          release (latch)
          real-next-line listener/next-line!]
      (try
        (with-redefs [listener/next-line! (fn [conn]
                                            (store/read local-store
                                                        (fn [_]
                                                          (.countDown in-handler)
                                                          (await-uninterruptibly! release 5000)))
                                            (real-next-line conn))]
          (with-open [_ch (connect decide)]
            (is (.await in-handler 2 TimeUnit/SECONDS))
            (let [ex (try
                       (main/stop! system)
                       nil
                       (catch clojure.lang.ExceptionInfo e e))]
              (is (= ::listener/drain-timeout (:type (ex-data ex))))
              (is (.isAlive ^Thread (:thread local-store))
                  "main/stop! did not close store while decide worker was still active"))
            (.countDown release)
            (is (nil? (main/stop! (assoc system :socket (assoc decide :stop-timeout-ms 2000))))
                "retrying main/stop! after worker release succeeds and closes store")
            (is (not (.isAlive ^Thread (:thread local-store))))))
        (finally
          (.countDown release)
          (try (decide-socket/stop! (assoc decide :stop-timeout-ms 2000)) (catch Exception _ nil))
          (try (http/stop! ui) (catch Exception _ nil))
          (when (.isAlive ^Thread (:thread local-store))
            (store/stop! local-store))
          (fs/delete-tree local-dir))))))

(defn- with-trigger [sql drop-sql f]
  (let [db (sq/open (:path *store*))]
    (sq/execute! db sql)
    (try
      (f)
      (finally
        (sq/execute! db drop-sql)
        (sq/close! db)))))

(deftest expiry-before-submission-without-sqlite-wait-in-watchdog
  (testing "accept already past deadline closes with no bytes, records unattributed timeout not_started, and frees permits"
    (let [before (count (auth-audits))
          slow-clock (let [real-clock (get-in (env) [:coordinator :clock])]
                       (fn [] (Thread/sleep 220) (real-clock)))
          slow-env (assoc-in (env) [:coordinator :clock] slow-clock)
          server (authorize-socket/start! slow-env
                                          (str (fs/path *dir* "accept-expired.sock"))
                                          {:peer-user me :deadline-ms 120 :max-connections 2})]
      (try
        (let [raw (exchange-raw server (auth-line))]
          (is (= "" raw))
          (is (= 2 (.availablePermits ^Semaphore (:slots server))))
          (is (= 4 (.availablePermits ^Semaphore (:worker-slots server)))))
        (finally
          (authorize-socket/stop! server)))
      (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
             (subvec (auth-audits) before)))))

  (testing "watchdog closes socket and releases live slot before submission while SQLite writer is held"
    (let [before (count (auth-audits))
          server (start! "wd-no-sqlite-wait.sock" {:deadline-ms 150 :max-connections 2})
          release (hold-writer!)]
      (try
        (let [started (System/nanoTime)
              raw (with-open [ch (connect server)]
                    (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                    (read-all ch))
              elapsed (millis-since started)]
          (is (= "" raw))
          (is (<= 120 elapsed 450) (str "watchdog closed without waiting on SQLite writer; ms: " elapsed))
          (is (eventually #(= 2 (.availablePermits ^Semaphore (:slots server))))
              "live slot released while SQLite writer is still held")
          (is (zero? (count @(:open server)))))
        (finally
          (release)
          (authorize-socket/stop! server)))
      (is (= [{:decision "deny" :reason "timeout" :delivery "not_started"}]
             (subvec (auth-audits) before))))))

(deftest expiry-after-recheck-before-commit-preserves-immutable-policy-and-withholds-bearer
  (testing "allow candidate expiring after recheck before outer commit sends no bearer, never waits on SQLite in watchdog, and keeps immutable allow with not_started"
    (let [server (start! "recheck-allow.sock" {:deadline-ms 200 :max-connections 2})]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
        (let [before (count (auth-audits))
              decide-submitted (latch)
              hold-1-entered (latch)
              hold-1-release (latch)
              hold-2-entered (latch)
              hold-2-release (latch)
              real-submit store/submit!
              hold-1 (atom nil)
              hold-2 (atom nil)]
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
            (let [started (System/nanoTime)
                  client (future (exchange-raw server (auth-line)))]
              (is (await! decide-submitted))
              (is (await! hold-2-entered) "recheck ran and outer commit is now held open")
              (let [raw (deref client 2000 ::hung)
                    elapsed (millis-since started)]
                (is (= "" raw) "no bearer or competing timeout frame sent before confirmed outer commit")
                (is (not (str/includes? raw "ya29.")))
                (is (<= 150 elapsed 600) (str "watchdog closed without waiting on outer commit; ms: " elapsed))
                (is (eventually #(= 2 (.availablePermits ^Semaphore (:slots server))))
                    "live slot released while outer commit is still held"))
              (.countDown hold-2-release)
              (deref @hold-1 5000 nil)
              (deref @hold-2 5000 nil)))
          (let [added (subvec (auth-audits) before)]
            (is (= 1 (count added)) "no competing timeout audit row")
            (is (= {:decision "allow" :reason nil :delivery "not_started"}
                   (select-keys (first added) [:decision :reason :delivery])))))
        (finally
          (authorize-socket/stop! server)))))

  (testing "stale deny expiring after recheck before outer commit keeps immutable stale denial with not_started"
    (let [server (start! "recheck-stale.sock" {:deadline-ms 200 :max-connections 2})]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
        (let [before (count (auth-audits))
              decide-submitted (latch)
              hold-1-entered (latch)
              hold-1-release (latch)
              hold-2-entered (latch)
              hold-2-release (latch)
              real-submit store/submit!
              hold-1 (atom nil)
              hold-2 (atom nil)]
          (let [test-store *store*]
            (with-redefs [store/submit!
                          (fn [st cmd]
                            (if (= :authorization/decide (:command cmd))
                              (do
                                (binding [*store* test-store]
                                  (apply-change! {:op         "deselect"
                                                  :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                                                  :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"}))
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
              (let [started (System/nanoTime)
                    client (future (exchange-raw server (auth-line)))]
                (is (await! decide-submitted))
                (is (await! hold-2-entered) "recheck ran stale and outer commit is held open")
                (let [raw (deref client 2000 ::hung)
                      elapsed (millis-since started)]
                  (is (= "" raw) "no frame written after observed expiry")
                  (is (<= 150 elapsed 600) (str "watchdog closed without waiting on outer commit; ms: " elapsed))
                  (is (eventually #(= 2 (.availablePermits ^Semaphore (:slots server))))))
                (.countDown hold-2-release)
                (deref @hold-1 5000 nil)
                (deref @hold-2 5000 nil))))
          (apply-change! {:op         "select"
                          :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
                          :name       "Family"
                          :accessRole "owner"
                          :access     "edit"})
          (let [added (subvec (auth-audits) before)]
            (is (= 1 (count added)) "no competing timeout audit row")
            (is (= {:decision "deny" :reason "stale" :delivery "not_started"}
                   (select-keys (first added) [:decision :reason :delivery])))))
        (finally
          (authorize-socket/stop! server))))))

(deftest expiry-after-commit-during-encoding-for-allow-and-deny
  (let [deny-line (auth-line {"calendarId" "cal_missingaaaaaaaaaaaaaaaaaaa"})]
    (doseq [[label req-line expected-policy]
            [["committed allow during encoding" (auth-line) {:decision "allow" :reason nil :delivery "not_started"}]
             ["committed attributed deny during encoding" deny-line {:decision "deny" :reason "not_found" :delivery "not_started"}]
             ["committed early malformed refusal during encoding" "{bad" {:decision "deny" :reason "malformed" :delivery "not_started"}]]]
      (testing (str label " with active watchdog")
        (let [server (start! (str "encode-active-" (hash label) ".sock") {:deadline-ms 180 :max-connections 1})
              real-encode listener/encode-line
              before (count (auth-audits))]
          (try
            (with-redefs [listener/encode-line (fn [resp]
                                                 (Thread/sleep 600)
                                                 (real-encode resp))]
              (let [started (System/nanoTime)
                    raw (exchange-raw server req-line)
                    elapsed (millis-since started)]
                (is (= "" raw) "no frame or competing timeout written after observed expiry")
                (is (not (str/includes? raw "ya29.")))
                (is (<= 140 elapsed 500) (str "elapsed ms: " elapsed))))
            (let [added (subvec (await-auth-audits! (inc before)) before)]
              (is (= 1 (count added)) "exactly one immutable policy row")
              (is (= expected-policy (select-keys (first added) [:decision :reason :delivery]))))
            (is (eventually #(zero? (count @(:open server)))))
            (is (= "allow" (:decision (exchange server (auth-line)))) "recovers cleanly after encode expiry")
            (finally
              (authorize-socket/stop! server)))))

      (testing (str label " with delayed watchdog")
        (let [server (start! (str "encode-delayed-" (hash label) ".sock") {:deadline-ms 120 :max-connections 1})
              real-encode listener/encode-line
              before (count (auth-audits))]
          (try
            (with-redefs [listener/encode-line (fn [resp]
                                                 (.execute ^ScheduledExecutorService (:timer server) #(Thread/sleep 500))
                                                 (Thread/sleep 200)
                                                 (real-encode resp))]
              (let [raw (exchange-raw server req-line)]
                (is (= "" raw) "delayed watchdog still prevents writing after observed expiry")
                (is (not (str/includes? raw "ya29.")))))
            (let [added (subvec (await-auth-audits! (inc before)) before)]
              (is (= 1 (count added)))
              (is (= expected-policy (select-keys (first added) [:decision :reason :delivery]))))
            (finally
              (authorize-socket/stop! server))))))))

(deftest delayed-write-callbacks-over-real-socket-and-sqlite
  (let [deny-line (auth-line {"calendarId" "cal_missingaaaaaaaaaaaaaaaaaaa"})
        real-outcome listener/write-encoded-outcome!]
    (doseq [[label req-line expected-base]
            [["allow" (auth-line) {:decision "allow" :reason nil}]
             ["deny" deny-line {:decision "deny" :reason "not_found"}]]]
      (testing (str "pre-write callback expiry with delayed watchdog for " label " writes 0 bytes and records not_started")
        (let [server (start! (str "cb-pre-" label ".sock") {:deadline-ms 120 :max-connections 1})
              before (count (auth-audits))
              calls (atom 0)]
          (try
            (with-redefs [listener/write-encoded-outcome!
                          (fn [conn data allow? on-outcome]
                            (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 500))
                            (real-outcome conn data
                                          (fn []
                                            (when (= 2 (swap! calls inc))
                                              (await-uninterruptibly! (latch) 200))
                                            (allow?))
                                          on-outcome))]
              (let [raw (exchange-raw server req-line)]
                (is (= "" raw) "pre-write callback expiry writes no bytes")
                (is (not (str/includes? raw "ya29.")))))
            (let [added (subvec (await-auth-audits! (inc before)) before)]
              (is (= 1 (count added)))
              (is (= (assoc expected-base :delivery "not_started")
                     (select-keys (first added) [:decision :reason :delivery]))))
            (finally
              (authorize-socket/stop! server)))))

      (testing (str "completion callback expiry with delayed watchdog for " label " leaves delivery unknown with no second frame")
        (let [server (start! (str "cb-done-" label ".sock") {:deadline-ms 120 :max-connections 1})
              before (count (auth-audits))
              calls (atom 0)]
          (try
            (with-redefs [listener/write-encoded-outcome!
                          (fn [conn data allow? on-outcome]
                            (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 500))
                            (real-outcome conn data
                                          (fn []
                                            (when (= 3 (swap! calls inc))
                                              (await-uninterruptibly! (latch) 200))
                                            (allow?))
                                          on-outcome))]
              (let [raw (exchange-raw server req-line)
                    lines (remove str/blank? (str/split-lines raw))]
                (is (<= (count lines) 1) "never writes a second frame after completion callback expiry")))
            (await-idle! server)
            (let [added (subvec (auth-audits) before)]
              (is (= 1 (count added)) "no competing timeout audit row")
              (is (= (assoc expected-base :delivery "unknown")
                     (select-keys (first added) [:decision :reason :delivery]))
                  "completion callback expiry never records frame_written or not_started"))
            (finally
              (authorize-socket/stop! server))))))))

(deftest rejected-insert-and-rejected-outer-commit-never-release-bearer
  (testing "SQLite before-insert trigger fails closed with unavailable, no bearer, zero audit rows, and sanitized log"
    (let [server (start! "reject-insert.sock")]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm cache")
        (let [before (count (auth-audits))]
          (with-trigger
            "create trigger reject_sock_ins before insert on audit begin select raise(abort, 'sock-ins-secret'); end"
            "drop trigger if exists reject_sock_ins"
            (fn []
              (let [ans (exchange server (auth-line))]
                (is (= {:decision "deny" :reason "unavailable"} ans))
                (is (nil? (:bearer ans))))))
          (is (= before (count (auth-audits))) "rejected insert left zero new audit rows")
          (is (str/includes? (str *log*) "authorize: store failed: ExceptionInfo"))
          (assert-no-leaks! "rejected insert log" (str *log*) (concat world-sentinels ["sock-ins-secret"])))
        (finally
          (authorize-socket/stop! server)))))

  (testing "outer SQLite commit failure releases no bearer, leaves zero rows, does not alias delivery, and recovers"
    (let [server (start! "reject-commit.sock")]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm cache")
        (let [before (count (auth-audits))
              real-execute sq/execute!
              failed? (atom false)]
          (with-redefs [sq/execute!
                        (fn [conn sql]
                          (if (and (= "commit" sql) (compare-and-set! failed? false true))
                            (throw (ex-info "sock-outer-commit-secret" {:kind :outer}))
                            (real-execute conn sql)))]
            (let [ans (exchange server (auth-line))]
              (is (= {:decision "deny" :reason "unavailable"} ans))
              (is (nil? (:bearer ans)))))
          (is (= before (count (auth-audits))) "rolled-back outer commit left zero new audit rows")
          (is (str/includes? (str *log*) "authorize: store failed: ExceptionInfo"))
          (assert-no-leaks! "rejected commit log" (str *log*) (concat world-sentinels ["sock-outer-commit-secret"]))
          (let [ok (exchange server (auth-line))]
            (is (= "allow" (:decision ok)))
            (is (= {:decision "allow" :reason nil :delivery "frame_written"}
                   (select-keys (latest-auth-audit (inc before) "frame_written")
                                [:decision :reason :delivery])))))
        (finally
          (authorize-socket/stop! server))))))

(deftest delivery-update-rejection-preserves-immutable-policy-and-unknown-delivery
  (let [server (start! "reject-delivery.sock" {:deadline-ms 180})
        deny-line (auth-line {"calendarId" "cal_missingaaaaaaaaaaaaaaaaaaa"})]
    (try
      (with-trigger
        "create trigger reject_sock_upd before update on audit begin select raise(abort, 'sock-upd-secret'); end"
        "drop trigger if exists reject_sock_upd"
        (fn []
          (testing "on-time allow delivers frame and keeps immutable allow with delivery unknown"
            (let [before (count (auth-audits))
                  ans (exchange server (auth-line))]
              (is (= "allow" (:decision ans)))
              (is (string? (:bearer ans)))
              (let [added (subvec (auth-audits) before)]
                (is (= [{:decision "allow" :reason nil :delivery "unknown"}]
                       (mapv #(select-keys % [:decision :reason :delivery]) added))))))

          (testing "on-time deny delivers frame and keeps immutable deny with delivery unknown"
            (let [before (count (auth-audits))
                  ans (exchange server deny-line)]
              (is (= {:decision "deny" :reason "not_found"} ans))
              (let [added (subvec (auth-audits) before)]
                (is (= [{:decision "deny" :reason "not_found" :delivery "unknown"}]
                       (mapv #(select-keys % [:decision :reason :delivery]) added))))))

          (testing "expired allow during encoding writes 0 bytes and keeps immutable allow with delivery unknown"
            (let [before (count (auth-audits))
                  real-encode listener/encode-line]
              (with-redefs [listener/encode-line (fn [resp]
                                                   (Thread/sleep 400)
                                                   (real-encode resp))]
                (is (= "" (exchange-raw server (auth-line)))))
              (let [added (subvec (auth-audits) before)]
                (is (= [{:decision "allow" :reason nil :delivery "unknown"}]
                       (mapv #(select-keys % [:decision :reason :delivery]) added))))))))
      (is (pos? (count (re-seq #"authorize: delivery update failed: ExceptionInfo" (str *log*)))))
      (assert-no-leaks! "rejected delivery log" (str *log*) (concat world-sentinels ["sock-upd-secret"]))
      (finally
        (authorize-socket/stop! server)))))

(deftest peer-disconnect-and-partial-output-leave-delivery-unknown-with-no-second-frame
  (testing "peer closing socket before allow write leaves committed allow with delivery unknown"
    (let [server (start! "peer-disconnect.sock" {:deadline-ms 2000 :max-connections 2})
          before (count (auth-audits))
          refresh-entered (latch)
          refresh-release (latch)]
      (try
        (fake-google/script! *google* :refresh
                             (fn [_]
                               (.countDown refresh-entered)
                               (await! refresh-release)
                               :ok))
        (let [ch (connect server)]
          (.write ch (ByteBuffer/wrap (.getBytes (str (auth-line) "\n") "UTF-8")))
          (is (await! refresh-entered))
          (.close ch)
          (Thread/sleep 30)
          (.countDown refresh-release))
        (is (eventually #(zero? (count @(:open server)))))
        (let [added (subvec (auth-audits) before)]
          (is (= 1 (count added)))
          (is (= {:decision "allow" :reason nil :delivery "unknown"}
                 (select-keys (first added) [:decision :reason :delivery]))
              "failed socket write after peer disconnect leaves delivery unknown"))
        (finally
          (.countDown refresh-release)
          (authorize-socket/stop! server)))))

  (testing "peer closing socket before busy write leaves busy audit with delivery unknown"
    (let [server (start! "busy-disconnect.sock" {:deadline-ms 2000 :max-connections 1})
          held (connect server)
          real-nonblocking listener/write-nonblocking!
          before (count (auth-audits))]
      (try
        (await-slots server 1)
        (with-redefs [listener/write-nonblocking!
                      (fn [ch data]
                        (Thread/sleep 50)
                        (real-nonblocking ch data))]
          (let [ch (connect server)]
            (.close ch)
            (Thread/sleep 120)))
        (let [added (subvec (auth-audits) before)]
          (is (= 1 (count added)))
          (is (= {:decision "deny" :reason "busy" :delivery "unknown"}
                 (select-keys (first added) [:decision :reason :delivery]))))
        (finally
          (.close held)
          (authorize-socket/stop! server)))))

  (let [deny-line (auth-line {"calendarId" "cal_missingaaaaaaaaaaaaaaaaaaa"})
        real-encode listener/encode-line
        pad-2m (fn [resp]
                 (let [s (String. ^bytes (real-encode resp) "UTF-8")
                       body (subs s 0 (dec (count s)))]
                   (.getBytes (str body (apply str (repeat (* 2 1024 1024) " ")) "\n") "UTF-8")))]
    (doseq [[label req-line expected-policy delay-wd?]
            [["partial allow with active watchdog" (auth-line) {:decision "allow" :reason nil :delivery "unknown"} false]
             ["partial deny with active watchdog" deny-line {:decision "deny" :reason "not_found" :delivery "unknown"} false]
             ["partial allow with delayed watchdog" (auth-line) {:decision "allow" :reason nil :delivery "unknown"} true]]]
      (testing label
        (let [server (start! (str "partial-" (hash label) ".sock") {:deadline-ms 150 :max-connections 1})
              before (count (auth-audits))
              encode-entered (latch)
              real-write @#'listener/write-channel!]
          (try
            (with-redefs [listener/encode-line (fn [resp]
                                                 (.countDown encode-entered)
                                                 (pad-2m resp))
                          listener/write-channel! (fn [conn data allow?]
                                                    (when delay-wd?
                                                      (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 600)))
                                                    (real-write conn data allow?))]
              (with-open [ch (connect server)]
                (.write ch (ByteBuffer/wrap (.getBytes (str req-line "\n") "UTF-8")))
                (is (await! encode-entered))
                (Thread/sleep 320)
                (let [raw (read-all ch)]
                  (is (pos? (count raw)) "positive control: partial bytes were written to local socket buffer")
                  (is (< (count raw) (* 2 1024 1024)) "write stopped partially at monotonic deadline")
                  (is (not (str/includes? raw "\"timeout\"")) "no second timeout frame follows partial output")
                  (is (not (str/ends-with? raw "\n")) "partial frame was never completed"))))
            (await-idle! server)
            (let [added (subvec (auth-audits) before)]
              (is (= 1 (count added)) "no competing timeout audit after partial output")
              (is (= expected-policy (select-keys (first added) [:decision :reason :delivery]))
                  "partial output leaves delivery unknown and policy untouched"))
            (is (eventually #(zero? (count @(:open server)))))
            (let [ok (exchange server (auth-line))]
              (is (= "allow" (:decision ok)))
              (is (= {:decision "allow" :reason nil :delivery "frame_written"}
                     (select-keys (latest-auth-audit (+ before 2) "frame_written")
                                  [:decision :reason :delivery]))))
            (finally
              (authorize-socket/stop! server))))))))

(deftest watchdog-close-and-permit-release-independent-of-paused-submit-bookkeeping
  (let [server (start! "paused-submit-expiry.sock" {:deadline-ms 250 :max-connections 1})
        real-submit store/submit!
        enqueued (latch)
        release (latch)
        paused-once (atom false)]
    (try
      (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
      (await-idle! server)
      (let [before (count (auth-audits))]
        (with-redefs [store/submit!
                      (fn [st cmd]
                        (if (and (= :authorization/decide (:command cmd))
                                 (compare-and-set! paused-once false true))
                          (let [p (real-submit st cmd)]
                            (.countDown enqueued)
                            (await-uninterruptibly! release 5000)
                            p)
                          (real-submit st cmd)))]
          (let [started (System/nanoTime)
                client (future
                         (let [raw (exchange-raw server (auth-line))]
                           {:raw raw :elapsed (millis-since started)}))]
            (is (await! enqueued) "real store command enqueued before submit! returns")
            (let [{:keys [raw elapsed]} (deref client 500 ::still-open)]
              (is (= "" raw) "client closed at 250ms budget without waiting on paused submit!")
              (is (not (str/includes? (str raw) "ya29.")))
              (is (<= 200 elapsed 480) (str "closed at deadline well before 650ms; ms: " elapsed)))
            (is (= 1 (.availablePermits ^Semaphore (:slots server)))
                "admission permit released while submit! is still paused")
            (is (zero? (count @(:open server))))
            (let [healthy (exchange server (auth-line))]
              (is (= "allow" (:decision healthy))
                  "healthy follow-up succeeds while paused submit! is still held"))
            (is (eventually #(= 1 (.availablePermits ^Semaphore (:slots server)))))
            (is (eventually #(= 1 (.availablePermits ^Semaphore (:worker-slots server)))))
            (let [exp-start (System/nanoTime)
                  exp-raw (with-open [ch (connect server)]
                            (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                            (read-all ch))
                  exp-elapsed (millis-since exp-start)]
              (is (= "" exp-raw) "watchdog timer stays unblocked for subsequent expiring connections")
              (is (<= 200 exp-elapsed 500) (str "second expiry elapsed ms: " exp-elapsed)))
            (.countDown release)
            (is (eventually #(= 1 (.availablePermits ^Semaphore (:slots server)))))
            (is (eventually #(= 2 (.availablePermits ^Semaphore (:worker-slots server)))))))
        (authorize-socket/stop! server)
        (let [added (subvec (auth-audits) before)]
          (is (= 3 (count added)) "one row for paused request, one for healthy follow-up, one for second expiry")
          (is (= [{:decision "allow" :reason nil :delivery "not_started"}
                  {:decision "allow" :reason nil :delivery "frame_written"}
                  {:decision "deny" :reason "timeout" :delivery "not_started"}]
                 (mapv #(select-keys % [:decision :reason :delivery]) added))
              "paused request settles with single immutable allow row and eventual truthful not_started delivery"))
        (assert-no-leaks! "paused submit log" (str *log*) world-sentinels))
      (finally
        (.countDown release)
        (authorize-socket/stop! server)))))

(deftest stop-runtime-drains-delayed-rotating-refresh-and-background-store-users-safely
  (testing "direct stop! preserves shared coordinator for subsequent servers"
    (let [s1 (start! "shared-coord-1.sock")]
      (try
        (is (= "allow" (:decision (exchange s1 (auth-line)))))
        (finally
          (authorize-socket/stop! s1))))
    (let [s2 (start! "shared-coord-2.sock")]
      (try
        (is (= "allow" (:decision (exchange s2 (auth-line)))))
        (finally
          (authorize-socket/stop! s2)))))

  (testing "expired client with held fake Google returning rotating credential survives stop-runtime! with bounded retry and no late store use"
    (let [local-dir (fs/create-temp-dir {:prefix "ts-broker-auth-rot-drain"})
          db-path (str (fs/path local-dir "broker.db"))
          clock #(Instant/now)
          google (fake-google/start! :clock clock)
          local-store (store/start! db-path {:audit-out (constantly nil) :clock clock :readers 2})
          local-coord (coordinator/coordinator local-store (fake-google/client google) {:consent? true :clock clock})
          local-reg (setup/registry local-store definitions {:clock clock})
          local-env {:store local-store :coordinator local-coord :registry local-reg :definitions definitions}
          refresh-entered (latch)
          release-google (latch)
          drained? (atom false)
          late-store-ops (atom [])
          real-read store/read
          real-submit store/submit!]
      (world/seed! db-path transport-world)
      (seed-google! google)
      (let [before-cred (store/read local-store #(connections/link-credential % "casey" "acct_caseypersonalaaaaaaaaaaaaa"))
            server (authorize-socket/start! local-env
                                            (str (fs/path local-dir "rot-drain.sock"))
                                            {:peer-user       me
                                             :deadline-ms     180
                                             :max-connections 2
                                             :stop-timeout-ms 80})]
        (try
          (fake-google/script! google :refresh
                               (fn [_]
                                 (.countDown refresh-entered)
                                 (await! release-google)
                                 :rotate))
          (with-redefs [store/read (fn [& args]
                                     (when @drained? (swap! late-store-ops conj :read))
                                     (apply real-read args))
                        store/submit! (fn [& args]
                                        (when @drained? (swap! late-store-ops conj :submit))
                                        (apply real-submit args))]
            (let [client (future (exchange-raw server (auth-line)))]
              (is (await! refresh-entered) "fake Google holds rotating refresh")
              (is (= "" (deref client 2000 ::hung)) "client expires before Google responds")
              (let [ex (try
                         (authorize-socket/stop-runtime! server {:stop-timeout-ms 80})
                         nil
                         (catch clojure.lang.ExceptionInfo e e))]
                (is (= ::coordinator/drain-timeout (:type (ex-data ex)))
                    "bounded stop-runtime! refuses to declare store safe while rotating refresh runs")
                (is (= 1 (get-in (ex-data ex) [:tasks :refresh])))
                (is (.isAlive ^Thread (:thread local-store))
                    "bounded failure leaves store open for rotation commit and retry")
                (is (= {:error "unavailable"}
                       (coordinator/access-token! local-coord
                                                  {:member     "casey"
                                                   :account-id "acct_caseypersonalaaaaaaaaaaaaa"
                                                   :deadline   (.plusSeconds (clock) 2)}))
                    "new coordinator work is refused once shutdown starts"))
              (.countDown release-google)
              (is (nil? (authorize-socket/stop-runtime! server {:stop-timeout-ms 2000}))
                  "retrying stop-runtime! drains cleanly after rotation commits")
              (reset! drained? true)
              (is (nil? (authorize-socket/stop-runtime! server {:stop-timeout-ms 50}))
                  "stop-runtime! is idempotent once drained")
              (store/stop! local-store)
              (Thread/sleep 80)
              (is (= [] @late-store-ops)
                  "no late store reads or writes occur after stop-runtime! declares store safe")))
          (let [db (sq/open db-path)
                after-cred (connections/link-credential db "casey" "acct_caseypersonalaaaaaaaaaaaaa")]
            (sq/close! db)
            (is (= (inc (:generation before-cred)) (:generation after-cred))
                "delayed rotating credential committed to SQLite before store closed")
            (is (not= (:refresh-token before-cred) (:refresh-token after-cred)))
            (is (= 1 (count (fake-google/calls google :refresh)))))
          (finally
            (.countDown release-google)
            (try (authorize-socket/stop-runtime! server {:stop-timeout-ms 2000}) (catch Exception _ nil))
            (setup/stop! local-reg)
            (when (.isAlive ^Thread (:thread local-store))
              (store/stop! local-store))
            (fake-google/stop! google)
            (fs/delete-tree local-dir))))))

  (testing "stop-runtime! drains expired acquire-access-token! background store readers and stop! drains authorize check-pool reads"
    (let [local-dir (fs/create-temp-dir {:prefix "ts-broker-auth-bg-drain"})
          db-path (str (fs/path local-dir "broker.db"))
          clock #(Instant/now)
          google (fake-google/start! :clock clock)
          local-store (store/start! db-path {:audit-out (constantly nil) :clock clock :readers 2})
          local-coord (coordinator/coordinator local-store (fake-google/client google) {:consent? true :clock clock})
          local-reg (setup/registry local-store definitions {:clock clock})
          local-env {:store local-store :coordinator local-coord :registry local-reg :definitions definitions}
          in-acquire-read (latch)
          release-acquire (latch)
          blocked-once (atom false)
          real-cred connections/link-credential]
      (world/seed! db-path transport-world)
      (seed-google! google)
      (let [server (authorize-socket/start! local-env
                                            (str (fs/path local-dir "bg-drain.sock"))
                                            {:peer-user       me
                                             :deadline-ms     150
                                             :max-connections 2})]
        (try
          (with-redefs [connections/link-credential
                        (fn [db member account-id]
                          (when (compare-and-set! blocked-once false true)
                            (.countDown in-acquire-read)
                            (await-uninterruptibly! release-acquire 5000))
                          (real-cred db member account-id))]
            (let [client (future (exchange-raw server (auth-line)))]
              (is (await! in-acquire-read))
              (is (= "" (deref client 2000 ::hung)))
              (let [ex (try
                         (authorize-socket/stop-runtime! server {:stop-timeout-ms 60})
                         nil
                         (catch clojure.lang.ExceptionInfo e e))]
                (is (= ::coordinator/drain-timeout (:type (ex-data ex)))
                    "stop-runtime! catches background acquire-access-token! store reader even after handler exits")
                (is (= 1 (get-in (ex-data ex) [:tasks :acquire]))))
              (.countDown release-acquire)
              (is (nil? (authorize-socket/stop-runtime! server {:stop-timeout-ms 2000})))
              (store/stop! local-store)
              (is (not (.isAlive ^Thread (:thread local-store))))))
          (finally
            (.countDown release-acquire)
            (try (authorize-socket/stop-runtime! server {:stop-timeout-ms 2000}) (catch Exception _ nil))
            (setup/stop! local-reg)
            (when (.isAlive ^Thread (:thread local-store))
              (store/stop! local-store))
            (fake-google/stop! google)
            (fs/delete-tree local-dir)))))

    (let [local-dir (fs/create-temp-dir {:prefix "ts-broker-auth-check-drain"})
          db-path (str (fs/path local-dir "broker.db"))
          clock #(Instant/now)
          google (fake-google/start! :clock clock)
          local-store (store/start! db-path {:audit-out (constantly nil) :clock clock :readers 2})
          local-coord (coordinator/coordinator local-store (fake-google/client google) {:consent? true :clock clock})
          local-reg (setup/registry local-store definitions {:clock clock})
          local-env {:store local-store :coordinator local-coord :registry local-reg :definitions definitions}
          in-check (latch)
          release-check (latch)
          blocked-once (atom false)
          real-auth connections/authorization]
      (world/seed! db-path transport-world)
      (seed-google! google)
      (let [server (authorize-socket/start! local-env
                                            (str (fs/path local-dir "check-drain.sock"))
                                            {:peer-user       me
                                             :deadline-ms     150
                                             :max-connections 2})]
        (try
          (with-redefs [connections/authorization
                        (fn [db member account-id calendar-id]
                          (when (compare-and-set! blocked-once false true)
                            (.countDown in-check)
                            (await-uninterruptibly! release-check 5000))
                          (real-auth db member account-id calendar-id))]
            (let [client (future (exchange-raw server (auth-line)))]
              (is (await! in-check))
              (is (= "" (deref client 2000 ::hung)))
              (let [ex (try
                         (authorize-socket/stop! server {:stop-timeout-ms 60})
                         nil
                         (catch clojure.lang.ExceptionInfo e e))]
                (is (= ::listener/drain-timeout (:type (ex-data ex)))
                    "direct stop! drains background authorize check-pool reads")
                (is (false? (:checks-drained? (ex-data ex)))))
              (.countDown release-check)
              (is (nil? (authorize-socket/stop-runtime! server {:stop-timeout-ms 2000})))
              (store/stop! local-store)
              (is (not (.isAlive ^Thread (:thread local-store))))))
          (finally
            (.countDown release-check)
            (try (authorize-socket/stop-runtime! server {:stop-timeout-ms 2000}) (catch Exception _ nil))
            (setup/stop! local-reg)
            (when (.isAlive ^Thread (:thread local-store))
              (store/stop! local-store))
            (fake-google/stop! google)
            (fs/delete-tree local-dir)))))))

(deftest blocked-expiry-delivery-submission-and-overload-logging-never-stall-other-expiries
  (testing "blocked delivery submission on published decision expiry runs off timer and never stalls another active expiry"
    (let [server (start! "expiry-delivery-iso.sock" {:deadline-ms 150 :max-connections 2 :max-completions 2})
          real-encode listener/encode-line
          real-submit store/submit!
          encode-slowed (atom false)
          delivery-blocked (atom false)
          delivery-entered (latch)
          delivery-release (latch)
          delivery-thread (promise)]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
        (await-idle! server)
        (let [before (count (auth-audits))]
          (with-redefs [listener/encode-line
                        (fn [resp]
                          (when (and (= "allow" (get resp "decision"))
                                     (compare-and-set! encode-slowed false true))
                            (await-uninterruptibly! (latch) 350))
                          (real-encode resp))
                        store/submit!
                        (fn [st cmd]
                          (if (and (= :authorization/delivery (:command cmd))
                                   (= "not_started" (:delivery cmd))
                                   (compare-and-set! delivery-blocked false true))
                            (do
                              (deliver delivery-thread (.getName (Thread/currentThread)))
                              (.countDown delivery-entered)
                              (await-uninterruptibly! delivery-release 5000)
                              (real-submit st cmd))
                            (real-submit st cmd)))]
            (let [started (System/nanoTime)
                  c1 (future (exchange-raw server (auth-line)))
                  c2 (future (with-open [ch (connect server)]
                               (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                               (read-all ch)))
                  r1 (deref c1 600 ::still-open)
                  r2 (deref c2 600 ::still-open)
                  elapsed (millis-since started)]
              (is (= ["" ""] [r1 r2])
                  "other active connection expires on time while first expiry blocks in delivery submission")
              (is (<= 110 elapsed 550) (str "both channels expired on time; ms: " elapsed))
              (is (await! delivery-entered))
              (let [tname (deref delivery-thread 1000 ::none)]
                (is (str/includes? tname "-expire-") (str "delivery submission ran on expiry pool, not timer: " tname))
                (is (not (str/includes? tname "-timer-"))))
              (is (= 2 (.availablePermits ^Semaphore (:slots server))))
              (is (empty? @(:open server))))
            (let [ex (try
                       (authorize-socket/stop! server {:stop-timeout-ms 60})
                       nil
                       (catch clojure.lang.ExceptionInfo e e))]
              (is (= ::listener/drain-timeout (:type (ex-data ex)))
                  "stop! throws ::drain-timeout while expiry completion is blocked")
              (is (false? (:completions-terminated? (ex-data ex)))))
            (.countDown delivery-release)
            (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000}))
                "retrying stop! drains cleanly after delivery submission unblocks"))
          (let [added (subvec (auth-audits) before)
                summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
            (is (= 2 (count added)))
            (is (= {{:decision "allow" :reason nil :delivery "not_started"}      1
                    {:decision "deny" :reason "timeout" :delivery "not_started"} 1}
                   summary)))
          (assert-no-leaks! "expiry delivery isolation log" (str *log*) world-sentinels))
        (finally
          (.countDown delivery-release)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "blocked synchronous stderr overload logging during expiry runs off timer, never stalls another expiry, and preserves durable policy rows"
    (let [limited-env (assoc (env) :max-pending-submissions 2)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "expiry-stderr-iso.sock"))
                                          {:peer-user       me
                                           :deadline-ms     150
                                           :max-connections 2
                                           :max-completions 2})
          d1 (authorize/open-request limited-env (.plus ^Instant ((:clock *coord*)) (Duration/ofSeconds 2)))
          d2 (authorize/open-request limited-env (.plus ^Instant ((:clock *coord*)) (Duration/ofSeconds 2)))
          _ (is (= :decided (:status (authorize/refuse-request! d1 "peer"))))
          _ (is (= :decided (:status (authorize/refuse-request! d2 "peer"))))
          before (count (auth-audits))
          release-writer (hold-writer!)
          err-entered (latch)
          err-release (latch)
          err-blocked (atom false)
          err-thread (promise)
          admitted-owners (atom [])
          real-open authorize/open-request
          prev-err *err*
          delegate-log *log*
          blocking-err (proxy [Writer] []
                         (write
                           ([x]
                            (let [s (if (integer? x) (str (char x)) (str x))]
                              (.write ^StringWriter delegate-log s)
                              (when (and (str/includes? s "pending submission limit reached")
                                         (compare-and-set! err-blocked false true))
                                (deliver err-thread (.getName (Thread/currentThread)))
                                (.countDown err-entered)
                                (await-uninterruptibly! err-release 5000))))
                           ([cbuf off len]
                            (let [s (String. ^chars cbuf (int off) (int len))]
                              (.write ^StringWriter delegate-log s)
                              (when (and (str/includes? s "pending submission limit reached")
                                         (compare-and-set! err-blocked false true))
                                (deliver err-thread (.getName (Thread/currentThread)))
                                (.countDown err-entered)
                                (await-uninterruptibly! err-release 5000)))))
                         (flush [])
                         (close []))]
      (try
        (is (= {:updated? false :delivery "unknown" :pending? true}
               (authorize/record-delivery! d1 :frame_written {:await? false})))
        (is (= {:updated? false :delivery "unknown" :pending? true}
               (authorize/record-delivery! d2 :frame_written {:await? false})))
        (alter-var-root #'*err* (constantly blocking-err))
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))]
          (let [started (System/nanoTime)
                c1 (future (with-open [ch (connect server)]
                             (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                             (read-all ch)))
                c2 (future (with-open [ch (connect server)]
                             (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                             (read-all ch)))
                r1 (deref c1 600 ::still-open)
                r2 (deref c2 600 ::still-open)
                elapsed (millis-since started)]
            (is (= ["" ""] [r1 r2])
                "both admitted connections expire on time while delivery overload stderr logging blocks")
            (is (<= 110 elapsed 550) (str "overload logging expiry elapsed ms: " elapsed))
            (is (await! err-entered))
            (let [tname (deref err-thread 1000 ::none)]
              (is (str/includes? tname "-expire-") (str "overload logging ran on expiry pool, not timer: " tname))
              (is (not (str/includes? tname "-timer-"))))
            (is (= 2 (.availablePermits ^Semaphore (:slots server))))
            (is (empty? @(:open server)))))
        (let [ex (try
                   (authorize-socket/stop! server {:stop-timeout-ms 60})
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
          (is (= ::listener/drain-timeout (:type (ex-data ex))))
          (is (false? (:completions-terminated? (ex-data ex)))))
        (.countDown err-release)
        (release-writer)
        (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000})))
        (let [added (subvec (auth-audits) before)
              ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)]
          (is (= 2 (count @admitted-owners)))
          (is (every? integer? ids) "every admitted owner committed a durable row")
          (is (= 2 (count (set ids))) "each admitted owner committed a distinct row")
          (is (= [{:decision "deny" :reason "timeout" :delivery "unknown"}
                  {:decision "deny" :reason "timeout" :delivery "unknown"}]
                 (mapv #(select-keys % [:decision :reason :delivery]) added))
              "delivery overload preserves both durable timeout policy rows with separate unknown delivery"))
        (assert-no-leaks! "expiry stderr isolation log" (str *log*) world-sentinels)
        (finally
          (alter-var-root #'*err* (constantly prev-err))
          (.countDown err-release)
          (release-writer)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil)))))))

(deftest complete-write-detaches-before-stalled-delivery-bookkeeping-and-serves-replacement
  (let [server (start! "detach-delivery.sock" {:deadline-ms 200 :max-connections 1 :max-workers 2})
        real-submit store/submit!
        stall-count (atom 0)
        stall-1-entered (latch)
        stall-2-entered (latch)
        release (latch)]
    (try
      (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
      (await-idle! server)
      (let [before (count (auth-audits))]
        (with-redefs [store/submit!
                      (fn [st cmd]
                        (if (and (= :authorization/delivery (:command cmd))
                                 (= "frame_written" (:delivery cmd)))
                          (let [n (swap! stall-count inc)]
                            (case n
                              1 (do (.countDown stall-1-entered)
                                    (await-uninterruptibly! release 5000)
                                    (real-submit st cmd))
                              2 (do (.countDown stall-2-entered)
                                    (await-uninterruptibly! release 5000)
                                    (real-submit st cmd))
                              (real-submit st cmd)))
                          (real-submit st cmd)))]
          (let [ans1 (exchange server (auth-line))]
            (is (= "allow" (:decision ans1))
                "client receives full allow frame and EOF before stalled frame_written bookkeeping finishes")
            (is (string? (:bearer ans1)))
            (is (await! stall-1-entered))
            (is (= 1 (.availablePermits ^Semaphore (:slots server)))
                "live admission permit released immediately on complete write")
            (is (= (:completion-capacity server) (.availablePermits ^Semaphore (:completion-slots server)))
                "completion reservation released immediately on complete write before stalled delivery finishes")
            (is (empty? @(:open server)))
            (is (= 1 (.availablePermits ^Semaphore (:worker-slots server)))
                "one bounded worker permit remains occupied by stalled delivery callback"))
          (Thread/sleep 230)
          (let [ans2 (exchange server (auth-line))]
            (is (= "allow" (:decision ans2))
                "healthy replacement succeeds past original deadline before stalled delivery callback is released")
            (is (string? (:bearer ans2)))
            (is (await! stall-2-entered))
            (is (= 1 (.availablePermits ^Semaphore (:slots server))))
            (is (= (:completion-capacity server) (.availablePermits ^Semaphore (:completion-slots server))))
            (is (= 0 (.availablePermits ^Semaphore (:worker-slots server)))))
          (let [started (System/nanoTime)
                busy (exchange server (auth-line))]
            (is (= {:decision "deny" :reason "busy"} busy)
                "saturating bounded workers with stalled delivery callbacks fails closed as busy")
            (is (< (millis-since started) 300))
            (is (<= (.getPoolSize ^ThreadPoolExecutor (:workers server)) 2)))
          (let [ex (try
                     (authorize-socket/stop! server {:stop-timeout-ms 60})
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::listener/drain-timeout (:type (ex-data ex)))
                "stop! throws ::drain-timeout while stalled delivery callbacks hold workers")
            (is (false? (:workers-terminated? (ex-data ex)))))
          (.countDown release)
          (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000}))
              "retrying stop! drains cleanly after stalled delivery callbacks exit"))
        (is (= 1 (.availablePermits ^Semaphore (:slots server)))
            "admission permit was released exactly once per connection, never double-released on worker exit")
        (is (= 2 (.availablePermits ^Semaphore (:worker-slots server))))
        (let [added (subvec (auth-audits) before)
              summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
          (is (= 3 (count added)))
          (is (= {{:decision "allow" :reason nil :delivery "frame_written"}   2
                  {:decision "deny" :reason "busy" :delivery "frame_written"} 1}
                 summary)
              "accurate frame_written delivery recorded once stalled callbacks finish"))
        (assert-no-leaks! "detach delivery log" (str *log*) world-sentinels))
      (finally
        (.countDown release)
        (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

(defn- send-incomplete-frame [server]
  (with-open [ch (connect server)]
    (try
      (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
      (catch java.io.IOException _ nil))
    (read-all ch)))

(deftest saturated-expiry-completions-preserve-every-admitted-audit-and-recover
  (let [limited-env (assoc (env) :max-pending-submissions 10)
        server (authorize-socket/start! limited-env
                                        (str (fs/path *dir* "sat-recover.sock"))
                                        {:peer-user       me
                                         :deadline-ms     120
                                         :max-connections 2
                                         :max-workers     4
                                         :max-completions 1})
        real-submit store/submit!
        blocked? (atom false)
        entered (latch)
        release (latch)]
    (try
      (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
      (await-idle! server)
      (is (= 3 (:completion-capacity server)))
      (let [before (count (auth-audits))]
        (with-redefs [store/submit!
                      (fn [st cmd]
                        (if (and (= :authorization/record-deny (:command cmd))
                                 (= "timeout" (get-in cmd [:detail :reason]))
                                 (compare-and-set! blocked? false true))
                          (do (.countDown entered)
                              (await-uninterruptibly! release 5000)
                              (real-submit st cmd))
                          (real-submit st cmd)))]
          (let [t0 (System/nanoTime)
                c1 (future (send-incomplete-frame server))
                c2 (future (send-incomplete-frame server))
                r1 (deref c1 600 ::still-open)
                r2 (deref c2 600 ::still-open)
                elapsed (millis-since t0)]
            (is (= ["" ""] [r1 r2]) "blocked expiry callback never stalls concurrent admitted expiry")
            (is (<= 90 elapsed 500) (str "concurrent expiry elapsed ms: " elapsed))
            (is (await! entered)))
          (let [t3 (System/nanoTime)
                r3 (send-incomplete-frame server)
                e3 (millis-since t3)]
            (is (= "" r3) "third admitted incomplete frame uses final bounded completion reservation")
            (is (<= 90 e3 450) (str "third admitted expiry elapsed ms: " e3)))
          (is (= 2 (.availablePermits ^Semaphore (:slots server))))
          (is (eventually #(= 4 (.availablePermits ^Semaphore (:worker-slots server)))))
          (is (= 0 (.availablePermits ^Semaphore (:completion-slots server))))
          (let [t4 (System/nanoTime)
                busy-incomplete (send-incomplete-frame server)
                e4 (millis-since t4)
                t5 (System/nanoTime)
                busy-valid (exchange server (auth-line))
                e5 (millis-since t5)]
            (is (= {:decision "deny" :reason "busy"} (json/parse-string busy-incomplete true))
                "incomplete frame beyond saturated completion capacity is rejected as busy")
            (is (< e4 300) (str "busy incomplete refusal elapsed ms: " e4))
            (is (= {:decision "deny" :reason "busy"} busy-valid)
                "valid frame beyond saturated completion capacity is rejected as busy")
            (is (< e5 300) (str "busy valid refusal elapsed ms: " e5)))
          (is (<= (.getPoolSize ^ThreadPoolExecutor (:completions server)) 1))
          (.countDown release))
        (await-idle! server)
        (let [added (subvec (auth-audits) before)
              summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
          (is (= 5 (count added))
              "exactly one truthful SQLite row for every admitted timeout and every rejected busy")
          (is (= {{:decision "deny" :reason "timeout" :delivery "not_started"} 3
                  {:decision "deny" :reason "busy" :delivery "frame_written"}  2}
                 summary)))
        (dotimes [_ 3]
          (let [healthy (exchange server (auth-line))
                after-exp (send-incomplete-frame server)]
            (is (= "allow" (:decision healthy)) "recovers for healthy allow after completion saturation")
            (is (string? (:bearer healthy)))
            (is (= "" after-exp) "recovers for admitted incomplete timeout after completion saturation")))
        (await-idle! server)
        (let [added (subvec (auth-audits) before)
              summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
          (is (= 11 (count added)))
          (is (= {{:decision "deny" :reason "timeout" :delivery "not_started"} 6
                  {:decision "deny" :reason "busy" :delivery "frame_written"}  2
                  {:decision "allow" :reason nil :delivery "frame_written"}    3}
                 summary)))
        (is (not (str/includes? (str *log*) "pending submission limit reached"))
            "bounded async audit permits recovered across 12 subsequent submissions on a 10-permit pool")
        (assert-no-leaks! "saturated completion recovery log" (str *log*) world-sentinels))
      (finally
        (.countDown release)
        (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

(deftest stop-timeout-and-interrupted-stop-preserve-queued-expiry-audits-until-retry-drains
  (let [server (start! "sat-stop-retry.sock" {:deadline-ms     120
                                              :max-connections 2
                                              :max-workers     4
                                              :max-completions 1
                                              :stop-timeout-ms 60})
        real-submit store/submit!
        blocked? (atom false)
        entered (latch)
        release (latch)]
    (try
      (let [before (count (auth-audits))]
        (with-redefs [store/submit!
                      (fn [st cmd]
                        (if (and (= :authorization/record-deny (:command cmd))
                                 (= "timeout" (get-in cmd [:detail :reason]))
                                 (compare-and-set! blocked? false true))
                          (do (.countDown entered)
                              (await-uninterruptibly! release 5000)
                              (real-submit st cmd))
                          (real-submit st cmd)))]
          (is (= "" (send-incomplete-frame server)))
          (is (await! entered))
          (is (= "" (send-incomplete-frame server)))
          (is (= "" (send-incomplete-frame server)))
          (is (= {:decision "deny" :reason "busy"}
                 (json/parse-string (send-incomplete-frame server) true))
              "fourth request is rejected busy while three admitted expiries occupy completion capacity")
          (let [ex1 (try
                      (authorize-socket/stop! server {:stop-timeout-ms 60})
                      nil
                      (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::listener/drain-timeout (:type (ex-data ex1)))
                "timed-out stop! refuses success while admitted expiry completions remain")
            (is (false? (:completions-terminated? (ex-data ex1)))))
          (let [stop-started (latch)
                interrupted-stop (promise)
                t (doto (Thread.
                         (fn []
                           (.countDown stop-started)
                           (let [ex (try
                                      (authorize-socket/stop! server {:stop-timeout-ms 2000})
                                      nil
                                      (catch clojure.lang.ExceptionInfo e e))]
                             (deliver interrupted-stop {:ex ex :flag (.isInterrupted (Thread/currentThread))}))))
                    (.start))]
            (is (await! stop-started))
            (Thread/sleep 30)
            (.interrupt t)
            (.join t 2000)
            (let [{:keys [ex flag]} (deref interrupted-stop 2000 nil)]
              (is (= ::listener/drain-timeout (:type (ex-data ex)))
                  "interrupted stop! refuses success and preserves queued expiry audits")
              (is (true? (:interrupted? (ex-data ex))))
              (is (false? (:completions-terminated? (ex-data ex))))
              (is (true? flag))))
          (.countDown release)
          (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000}))
              "retrying stop! succeeds only after all queued admitted expiry audits finish"))
        (is (.isTerminated ^ThreadPoolExecutor (:completions server)))
        (is (.isTerminated ^ThreadPoolExecutor (:workers server)))
        (is (.isTerminated ^ScheduledExecutorService (:timer server)))
        (is (= 2 (.availablePermits ^Semaphore (:slots server))))
        (is (= 4 (.availablePermits ^Semaphore (:worker-slots server))))
        (is (= 3 (.availablePermits ^Semaphore (:completion-slots server))))
        (let [added (subvec (auth-audits) before)
              summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
          (is (= 4 (count added))
              "every admitted expired request and rejected busy request produced one truthful SQLite row")
          (is (= {{:decision "deny" :reason "timeout" :delivery "not_started"} 3
                  {:decision "deny" :reason "busy" :delivery "frame_written"}  1}
                 summary)))
        (assert-no-leaks! "stop retry audit log" (str *log*) world-sentinels))
      (finally
        (.countDown release)
        (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil)))))

  (testing "stalled worker and queued expiry completions drain in order across stop retries without losing audits"
    (let [server (start! "sat-stop-worker-then-comp.sock" {:deadline-ms     120
                                                           :max-connections 2
                                                           :max-workers     4
                                                           :max-completions 1
                                                           :stop-timeout-ms 60})
          real-submit store/submit!
          worker-blocked? (atom false)
          comp-blocked? (atom false)
          worker-entered (latch)
          worker-release (latch)
          comp-entered (latch)
          comp-release (latch)]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
        (await-idle! server)
        (let [before (count (auth-audits))]
          (with-redefs [store/submit!
                        (fn [st cmd]
                          (cond
                            (and (= :authorization/delivery (:command cmd))
                                 (= "frame_written" (:delivery cmd))
                                 (compare-and-set! worker-blocked? false true))
                            (do (.countDown worker-entered)
                                (await-uninterruptibly! worker-release 5000)
                                (real-submit st cmd))

                            (and (= :authorization/record-deny (:command cmd))
                                 (= "timeout" (get-in cmd [:detail :reason]))
                                 (compare-and-set! comp-blocked? false true))
                            (do (.countDown comp-entered)
                                (await-uninterruptibly! comp-release 5000)
                                (real-submit st cmd))

                            :else
                            (real-submit st cmd)))]
            (is (= "allow" (:decision (exchange server (auth-line)))))
            (is (await! worker-entered))
            (is (= "" (send-incomplete-frame server)))
            (is (await! comp-entered))
            (is (= "" (send-incomplete-frame server)))
            (let [ex1 (try
                        (authorize-socket/stop! server {:stop-timeout-ms 60})
                        nil
                        (catch clojure.lang.ExceptionInfo e e))]
              (is (= ::listener/drain-timeout (:type (ex-data ex1))))
              (is (false? (:workers-terminated? (ex-data ex1))))
              (is (false? (:completions-terminated? (ex-data ex1)))))
            (.countDown worker-release)
            (let [ex2 (try
                        (authorize-socket/stop! server {:stop-timeout-ms 60})
                        nil
                        (catch clojure.lang.ExceptionInfo e e))]
              (is (= ::listener/drain-timeout (:type (ex-data ex2))))
              (is (true? (:workers-terminated? (ex-data ex2))))
              (is (false? (:completions-terminated? (ex-data ex2)))))
            (.countDown comp-release)
            (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000}))))
          (let [added (subvec (auth-audits) before)
                summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
            (is (= 3 (count added)))
            (is (= {{:decision "allow" :reason nil :delivery "frame_written"}    1
                    {:decision "deny" :reason "timeout" :delivery "not_started"} 2}
                   summary)))
          (assert-no-leaks! "worker then completion stop retry log" (str *log*) world-sentinels))
        (finally
          (.countDown worker-release)
          (.countDown comp-release)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil)))))))

(defn- policy-pool-permits [limit]
  (let [{:keys [^Semaphore slots ^Semaphore delivery ^Semaphore busy ^Semaphore busy-delivery]}
        (#'authorize/submission-pool *store* limit)]
    {:policy        (.availablePermits slots)
     :delivery      (.availablePermits delivery)
     :busy          (.availablePermits busy)
     :busy-delivery (.availablePermits busy-delivery)}))

(defn- audit-rows-by-id []
  (flush-writer!)
  (into {} (map (juxt :id :detail)) (read store/audit {:kind "authorization"} 200)))

(deftest held-writer-reserves-policy-admission-across-all-stages-with-per-owner-uniqueness
  (testing "incomplete timeouts saturate policy admission, refuse excess before admission, and persist one unique row per admitted owner"
    (let [limit 3
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "policy-adm-timeouts.sock"))
                                          {:peer-user       me
                                           :deadline-ms     120
                                           :max-connections 2
                                           :max-workers     4
                                           :max-completions 1})
          admitted-owners (atom [])
          real-open authorize/open-request
          before (count (auth-audits))
          release (hold-writer!)]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))]
          (let [admitted-raws (mapv (fn [_] (send-incomplete-frame server)) (range limit))]
            (is (= (vec (repeat limit "")) admitted-raws)
                "first three incomplete frames are admitted and expire cleanly"))
          (is (eventually #(= 0 (:policy (policy-pool-permits limit)))))
          (is (= 2 (.availablePermits ^Semaphore (:slots server)))
              "live socket slots freed while policy permits stay held until SQLite outer completion")
          (doseq [[label send-fn]
                  [["excess incomplete frame" #(send-incomplete-frame server)]
                   ["excess malformed frame" #(exchange-raw server "{bad")]
                   ["excess valid frame" #(exchange-raw server (auth-line))]
                   ["excess busy beyond busy-pool bound 1" #(exchange-raw server (auth-line))]
                   ["excess busy beyond busy-pool bound 2" #(exchange-raw server "{bad")]]]
            (let [t0 (System/nanoTime)
                  raw (send-fn)
                  elapsed (millis-since t0)]
              (is (= {:decision "deny" :reason "busy"} (json/parse-string raw true))
                  (str label " fails closed as busy before admission"))
              (is (< elapsed 300) (str label " refused promptly; ms: " elapsed))))
          (is (= limit (count @admitted-owners))
              "excess requests never entered admitted owner creation"))
        (is (= {:policy 0 :delivery 0 :busy 0 :busy-delivery 0}
               (policy-pool-permits limit)))
        (release)
        (await-idle! server)
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit))
            "all policy, delivery, and busy permits return after outer SQLite completion")
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)
              summary (frequencies (map #(select-keys % [:decision :reason :delivery]) added))]
          (is (= limit (count owner-ids)))
          (is (every? integer? owner-ids) "every admitted owner committed a durable SQLite audit row")
          (is (= limit (count (set owner-ids))) "every admitted owner has a distinct SQLite audit row ID")
          (is (every? #(= {:decision "deny" :reason "timeout" :delivery "not_started"}
                          (select-keys (get by-id %) [:decision :reason :delivery]))
                      owner-ids))
          (is (= (+ limit limit) (count added))
              "three admitted timeouts plus three bounded busy audits; overflow busies stayed bounded")
          (is (= {{:decision "deny" :reason "timeout" :delivery "not_started"} 3
                  {:decision "deny" :reason "busy" :delivery "frame_written"}  3}
                 summary)))
        (is (= 5 (count (re-seq #"authorize: refused a connection: policy submission limit reached" (str *log*)))))
        (is (= 2 (count (re-seq #"authorize: pending submission limit reached: busy" (str *log*)))))
        (let [healthy (exchange server (auth-line))]
          (is (= "allow" (:decision healthy)) "healthy subsequent allow succeeds after recovery")
          (is (string? (:bearer healthy))))
        (assert-no-leaks! "held writer policy admission log" (str *log*) world-sentinels)
        (finally
          (release)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "all stages admitted before saturation persist unique rows and refuse excess before admission"
    (let [limit 4
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "policy-adm-stages.sock"))
                                          {:peer-user       me
                                           :deadline-ms     220
                                           :max-connections 4
                                           :max-workers     8
                                           :max-completions 2})
          admitted-owners (atom [])
          real-open authorize/open-request]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
        (await-idle! server)
        (let [before (count (auth-audits))
              release (hold-writer!)]
          (try
            (with-redefs [authorize/open-request
                          (fn [& args]
                            (let [o (apply real-open args)]
                              (when (:reserved? o)
                                (swap! admitted-owners conj o))
                              o))]
              (let [f-malformed (future (exchange-raw server "{bad"))
                    f-not-found (future (exchange-raw server (auth-line {"calendarId" "cal_missingaaaaaaaaaaaaaaaaaaa"})))
                    f-allow     (future (exchange-raw server (auth-line)))
                    f-timeout   (future (send-incomplete-frame server))]
                (is (eventually #(= limit (count @admitted-owners)))
                    "all four stages admitted and holding their reserved policy permits")
                (is (= 0 (:policy (policy-pool-permits limit))))
                (is (= {:decision "deny" :reason "busy"}
                       (exchange server (auth-line)))
                    "fifth request fails closed as busy before admission")
                (is (= ["" "" "" ""]
                       [(deref f-malformed 2000 ::hung)
                        (deref f-not-found 2000 ::hung)
                        (deref f-allow 2000 ::hung)
                        (deref f-timeout 2000 ::hung)])
                    "all four admitted requests close at deadline without leaking bearer or waiting on held writer")))
            (release)
            (await-idle! server)
            (let [by-id (audit-rows-by-id)
                  owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
                  owner-rows (mapv #(select-keys (get by-id %) [:operation :calendarId :decision :reason :delivery]) owner-ids)
                  added (subvec (auth-audits) before)]
              (is (= limit (count owner-ids)))
              (is (every? integer? owner-ids))
              (is (= limit (count (set owner-ids))) "all four stage owners committed distinct SQLite audit rows")
              (is (= {{:decision "deny" :reason "malformed" :delivery "not_started"} 1
                      {:operation "calendar.events.list"
                       :calendarId "cal_missingaaaaaaaaaaaaaaaaaaa"
                       :decision "deny" :reason "not_found" :delivery "not_started"} 1
                      {:operation "calendar.events.list"
                       :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
                       :decision "deny" :reason "timeout" :delivery "not_started"} 1
                      {:decision "deny" :reason "timeout" :delivery "not_started"} 1}
                     (frequencies owner-rows))
                  "each admitted stage preserved its single immutable policy decision with not_started delivery")
              (is (= (inc limit) (count added)) "four admitted stage rows plus one pre-admission busy row"))
            (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
                   (policy-pool-permits limit)))
            (finally
              (release))))
        (finally
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "busy flood never steals reserved policy capacity from an already-admitted connection"
    (let [limit 1
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "policy-adm-busy-iso.sock"))
                                          {:peer-user       me
                                           :deadline-ms     220
                                           :max-connections 1
                                           :max-workers     2
                                           :max-completions 1})
          admitted-owners (atom [])
          real-open authorize/open-request
          before (count (auth-audits))
          release (hold-writer!)]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))]
          (let [held (connect server)]
            (try
              (await-slots server 1)
              (dotimes [_ 4]
                (is (= {:decision "deny" :reason "busy"} (exchange server (auth-line)))))
              (is (= "" (read-all held)) "admitted connection expires cleanly at deadline")
              (finally
                (.close held)))))
        (release)
        (await-idle! server)
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)]
          (is (= 1 (count owner-ids)))
          (is (integer? (first owner-ids)))
          (is (= {:decision "deny" :reason "timeout" :delivery "not_started"}
                 (select-keys (get by-id (first owner-ids)) [:decision :reason :delivery]))
              "admitted connection kept its reserved policy permit despite busy flood")
          (is (= 2 (count added)) "one admitted timeout plus one bounded busy audit"))
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit)))
        (finally
          (release)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil)))))))

(deftest policy-admission-recovers-across-disconnect-stop-retry-sql-failures-and-ordinary-decides
  (testing "shutdown timeout, interrupted stop, and retry under held writer preserve every admitted timeout audit with unique owner IDs"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "policy-adm-stop-retry.sock"))
                                          {:peer-user       me
                                           :deadline-ms     120
                                           :max-connections 2
                                           :max-workers     4
                                           :max-completions 1
                                           :stop-timeout-ms 60})
          admitted-owners (atom [])
          real-open authorize/open-request
          real-submit store/submit!
          blocked? (atom false)
          entered (latch)
          release-cb (latch)
          before (count (auth-audits))
          release-writer (hold-writer!)]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))
                      store/submit!
                      (fn [st cmd]
                        (if (and (= :authorization/record-deny (:command cmd))
                                 (= "timeout" (get-in cmd [:detail :reason]))
                                 (compare-and-set! blocked? false true))
                          (do (.countDown entered)
                              (await-uninterruptibly! release-cb 5000)
                              (real-submit st cmd))
                          (real-submit st cmd)))]
          (is (= "" (send-incomplete-frame server)))
          (is (await! entered))
          (is (= "" (send-incomplete-frame server)))
          (is (= {:decision "deny" :reason "busy"}
                 (json/parse-string (send-incomplete-frame server) true))
              "third request rejected before admission while two admitted timeouts hold policy permits")
          (let [ex1 (try (authorize-socket/stop! server {:stop-timeout-ms 60}) nil
                         (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::listener/drain-timeout (:type (ex-data ex1))))
            (is (false? (:completions-terminated? (ex-data ex1)))))
          (let [stop-started (latch)
                interrupted-stop (promise)
                t (doto (Thread.
                         (fn []
                           (.countDown stop-started)
                           (let [ex (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) nil
                                         (catch clojure.lang.ExceptionInfo e e))]
                             (deliver interrupted-stop {:ex ex :flag (.isInterrupted (Thread/currentThread))}))))
                    (.start))]
            (is (await! stop-started))
            (Thread/sleep 30)
            (.interrupt t)
            (.join t 2000)
            (let [{:keys [ex flag]} (deref interrupted-stop 2000 nil)]
              (is (= ::listener/drain-timeout (:type (ex-data ex))))
              (is (true? (:interrupted? (ex-data ex))))
              (is (true? flag))))
          (.countDown release-cb)
          (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000}))))
        (release-writer)
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)]
          (is (= limit (count owner-ids)))
          (is (every? integer? owner-ids))
          (is (= limit (count (set owner-ids))) "both admitted timeout owners persisted distinct SQLite rows")
          (is (every? #(= {:decision "deny" :reason "timeout" :delivery "not_started"}
                          (select-keys (get by-id %) [:decision :reason :delivery]))
                      owner-ids))
          (is (= 3 (count added))))
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit)))
        (finally
          (.countDown release-cb)
          (release-writer)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "idle open connections closed on stop! settle truthfully and early disconnects return permits"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "policy-adm-idle-stop.sock"))
                                          {:peer-user       me
                                           :deadline-ms     2000
                                           :max-connections 2
                                           :max-workers     4
                                           :max-completions 1})
          admitted-owners (atom [])
          real-open authorize/open-request
          before (count (auth-audits))]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))]
          (let [c1 (connect server)
                c2 (connect server)]
            (try
              (await-slots server 2)
              (is (= 0 (:policy (policy-pool-permits limit))))
              (authorize-socket/stop! server)
              (is (= ["" ""] [(read-all c1) (read-all c2)])
                  "stop! writes no bytes to stopped channels")
              (finally
                (.close c1)
                (.close c2)))))
        (flush-writer!)
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit))
            "stop! settled idle admitted connections and returned permits on outer SQLite completion")
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)]
          (is (= limit (count owner-ids)))
          (is (every? integer? owner-ids))
          (is (= limit (count (set owner-ids))) "both idle admitted connections persisted distinct SQLite rows")
          (is (every? #(= {:decision "deny" :reason "unavailable" :delivery "not_started"}
                          (select-keys (get by-id %) [:decision :reason :delivery]))
                      owner-ids))
          (is (= limit (count added))))
        (finally
          (try (authorize-socket/stop! server) (catch Exception _ nil)))))
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          restarted (authorize-socket/start! limited-env
                                             (str (fs/path *dir* "policy-adm-disconnect.sock"))
                                             {:peer-user       me
                                              :deadline-ms     2000
                                              :max-connections 2
                                              :max-workers     4
                                              :max-completions 1})]
      (try
        (dotimes [_ 4]
          (with-open [ch (connect restarted)]
            (.shutdownOutput ch)
            (read-all ch)))
        (await-idle! restarted)
        (flush-writer!)
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit))
            "client disconnects return all policy and delivery permits")
        (is (= "allow" (:decision (exchange restarted (auth-line))))
            "healthy request succeeds on restarted server after disconnect and stop recovery")
        (finally
          (authorize-socket/stop! restarted)))))

  (testing "pre-dispatch SQLite failures return reserved permits, report unavailable distinct from busy, and recover"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "policy-adm-sql-fail.sock"))
                                          {:peer-user       me
                                           :deadline-ms     2000
                                           :max-connections 2
                                           :max-workers     4
                                           :max-completions 1})]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm cache")
        (await-idle! server)
        (doseq [[label failing-sql] [["begin immediate" "begin immediate"]
                                     ["savepoint command" "savepoint command"]
                                     ["outer commit" "commit"]]]
          (let [before (count (auth-audits))
                real-execute sq/execute!
                failures (+ limit 2)
                seen (atom 0)]
            (with-redefs [sq/execute!
                          (fn [conn sql]
                            (if (and (= failing-sql sql) (<= (swap! seen inc) failures))
                              (throw (ex-info (str "sock-sql-secret-" failing-sql) {:sql failing-sql}))
                              (real-execute conn sql)))]
              (dotimes [_ failures]
                (let [ans (exchange server (auth-line))]
                  (is (= {:decision "deny" :reason "unavailable"} ans)
                      (str label " fails closed as unavailable, not busy"))
                  (is (nil? (:bearer ans))))))
            (await-idle! server)
            (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
                   (policy-pool-permits limit))
                (str label " leaked zero policy permits"))
            (is (= before (count (auth-audits))))
            (assert-no-leaks! label (str *log*) (concat world-sentinels [(str "sock-sql-secret-" failing-sql)]))))
        (is (pos? (count (re-seq #"authorize: store failed: ExceptionInfo" (str *log*)))))
        (is (= "allow" (:decision (exchange server (auth-line))))
            "healthy subsequent allow succeeds after pre-dispatch SQLite failures")
        (finally
          (authorize-socket/stop! server)))))

  (testing "ordinary decide.sock stays unaffected while authorize policy admission is saturated and recovers after held writer"
    (seed-decide-credential!)
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          auth-server (authorize-socket/start! limited-env
                                               (str (fs/path *dir* "policy-adm-decide-auth.sock"))
                                               {:peer-user       me
                                                :deadline-ms     200
                                                :max-connections 2
                                                :max-workers     4
                                                :max-completions 1})
          decide-server (decide-socket/start! *store* (str (fs/path *dir* "policy-adm-decide.sock")) {})
          real-submit store/submit!
          blocked? (atom false)
          entered (latch)
          release-cb (latch)]
      (try
        (with-redefs [store/submit!
                      (fn [st cmd]
                        (if (and (= :authorization/record-deny (:command cmd))
                                 (= "timeout" (get-in cmd [:detail :reason]))
                                 (compare-and-set! blocked? false true))
                          (do (.countDown entered)
                              (await-uninterruptibly! release-cb 5000)
                              (real-submit st cmd))
                          (real-submit st cmd)))]
          (is (= "" (send-incomplete-frame auth-server)))
          (is (await! entered))
          (is (= "" (send-incomplete-frame auth-server)))
          (is (= 0 (:policy (policy-pool-permits limit))))
          (is (= {:decision "deny" :reason "busy"} (exchange auth-server (auth-line)))
              "authorize refuses excess before admission while policy capacity is saturated")
          (let [d-start (System/nanoTime)
                decides (mapv #(deref % 1000 ::hung)
                              (repeatedly 4 #(future (decide-exchange decide-server decide-request))))]
            (is (< (millis-since d-start) 500) "ordinary decides answer promptly while authorize policy admission is saturated")
            (is (every? #(= "allow" (:decision %)) decides)))
          (.countDown release-cb))
        (await-idle! auth-server)
        (flush-writer!)
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit)))
        (is (= "allow" (:decision (exchange auth-server (auth-line)))))
        (is (= "allow" (:decision (decide-exchange decide-server decide-request))))
        (finally
          (.countDown release-cb)
          (decide-socket/stop! decide-server)
          (authorize-socket/stop! auth-server))))))

(deftest policy-ownership-races-and-shutdown-settlement-persist-unique-rows
  (testing "pause after claim-decision! before submit-with-permit! cannot be stolen by watchdog completion (decide and refuse)"
    (doseq [[label payload expected-detail]
            [["decide"
              (auth-line)
              {:operation  "calendar.events.list"
               :definition "google-calendar-casey"
               :member     "casey"
               :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
               :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
               :decision   "deny"
               :reason     "timeout"
               :delivery   "not_started"}]
             ["refuse"
              "{bad"
              {:decision "deny"
               :reason   "malformed"
               :delivery "not_started"}]]]
      (let [limit 2
            limited-env (assoc (env) :max-pending-submissions limit)
            server (authorize-socket/start! limited-env
                                            (str (fs/path *dir* (str "ownership-race-" label ".sock")))
                                            {:peer-user       me
                                             :deadline-ms     150
                                             :max-connections 2
                                             :max-workers     4
                                             :max-completions 1})]
        (try
          (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
          (await-idle! server)
          (let [before (count (auth-audits))
                admitted-owners (atom [])
                real-open authorize/open-request
                real-claim @#'authorize/claim-decision!
                real-release-comp @#'listener/release-dispatched-completion!
                watchdog-done (latch)
                paused? (atom false)
                release-writer (hold-writer!)]
            (try
              (with-redefs [authorize/open-request
                            (fn [& args]
                              (let [o (apply real-open args)]
                                (when (:reserved? o)
                                  (swap! admitted-owners conj o))
                                o))
                            authorize/claim-decision!
                            (fn [owner]
                              (let [res (real-claim owner)]
                                (when (and res (compare-and-set! paused? false true))
                                  (await-uninterruptibly! watchdog-done 5000))
                                res))
                            listener/release-dispatched-completion!
                            (fn [conn]
                              (let [r (real-release-comp conn)]
                                (.countDown watchdog-done)
                                r))]
                (is (= "" (exchange-raw server payload))
                    (str label " writes no bytes after watchdog closes expired channel"))
                (is (await! watchdog-done) (str label " watchdog completion finished before worker resumed"))
                (await-idle! server))
              (is (= (dec limit) (:policy (policy-pool-permits limit)))
                  (str label " keeps claimed policy permit held until SQLite outer completion"))
              (release-writer)
              (let [by-id (audit-rows-by-id)
                    owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
                    added (subvec (auth-audits) before)]
                (is (= 1 (count owner-ids)))
                (is (integer? (first owner-ids))
                    (str label " persisted its claimed policy audit row without overload"))
                (is (= expected-detail (get by-id (first owner-ids))))
                (is (= 1 (count added)) (str label " emitted zero competing rows")))
              (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
                     (policy-pool-permits limit)))
              (is (not (str/includes? (str *log*) "pending submission limit reached")))
              (is (= "allow" (:decision (exchange server (auth-line))))
                  (str label " serves healthy allow after recovery"))
              (finally
                (.countDown watchdog-done)
                (release-writer))))
          (finally
            (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil)))))))

  (testing "partial frame confirmed admitted then stop! before expiry settles with one truthful denial and zero wire writes"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "partial-stop.sock"))
                                          {:peer-user       me
                                           :deadline-ms     2000
                                           :max-connections 2
                                           :max-workers     4
                                           :max-completions 1})
          admitted-owners (atom [])
          real-open authorize/open-request
          before (count (auth-audits))
          release-writer (hold-writer!)]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))]
          (let [ch (connect server)]
            (try
              (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
              (is (eventually #(and (= 1 (count @admitted-owners))
                                    (= 1 (count @(:open server))))))
              (is (= (dec limit) (:policy (policy-pool-permits limit))))
              (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000})))
              (is (= (dec limit) (:policy (policy-pool-permits limit)))
                  "policy permit stays held until outer SQLite completion of shutdown denial")
              (is (= "" (read-all ch)) "no bytes written to stopped channel")
              (finally
                (.close ch)))))
        (release-writer)
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)]
          (is (= 1 (count owner-ids)))
          (is (integer? (first owner-ids)))
          (is (= {:decision "deny" :reason "unavailable" :delivery "not_started"}
                 (get by-id (first owner-ids))))
          (is (= 1 (count added))))
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit)))
        (finally
          (release-writer)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "stop! after claim emits no competing decision and writes no bytes to stopped channel"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "stop-after-claim.sock"))
                                          {:peer-user       me
                                           :deadline-ms     2000
                                           :max-connections 2
                                           :max-workers     4
                                           :max-completions 1})]
      (try
        (is (= "allow" (:decision (exchange server (auth-line)))) "warm token cache")
        (await-idle! server)
        (let [before (count (auth-audits))
              admitted-owners (atom [])
              real-open authorize/open-request
              real-claim-encode listener/claim-encode!
              entered-encode (latch)
              release-encode (latch)
              paused? (atom false)]
          (try
            (with-redefs [authorize/open-request
                          (fn [& args]
                            (let [o (apply real-open args)]
                              (when (:reserved? o)
                                (swap! admitted-owners conj o))
                              o))
                          listener/claim-encode!
                          (fn [conn]
                            (when (compare-and-set! paused? false true)
                              (.countDown entered-encode)
                              (await-uninterruptibly! release-encode 5000))
                            (real-claim-encode conn))]
              (let [ch (connect server)]
                (try
                  (.write ch (ByteBuffer/wrap (.getBytes (str (auth-line) "\n") "UTF-8")))
                  (is (await! entered-encode) "allow decision committed before stop!")
                  (let [stopper (future (authorize-socket/stop! server {:stop-timeout-ms 2000}))]
                    (is (eventually #(true? @(:stopping server))))
                    (.countDown release-encode)
                    (is (nil? (deref stopper 5000 ::hung))))
                  (is (= "" (read-all ch)) "bearer is withheld and no bytes are written on stopped channel")
                  (finally
                    (.close ch)))))
            (flush-writer!)
            (let [by-id (audit-rows-by-id)
                  owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
                  added (subvec (auth-audits) before)]
              (is (= 1 (count owner-ids)))
              (is (integer? (first owner-ids)))
              (is (= {:operation  "calendar.events.list"
                      :definition "google-calendar-casey"
                      :member     "casey"
                      :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                      :calendarId "cal_familyaaaaaaaaaaaaaaaaaaaa"
                      :decision   "allow"
                      :reason     nil
                      :delivery   "not_started"}
                     (get by-id (first owner-ids))))
              (is (= 1 (count added)) "shutdown after claim emits zero competing denials"))
            (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
                   (policy-pool-permits limit)))
            (finally
              (.countDown release-encode))))
        (finally
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "queued and undispatched admitted connections settle on stop! under held writer with distinct durable rows"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "queued-stop.sock"))
                                          {:peer-user       me
                                           :deadline-ms     2000
                                           :max-connections 2
                                           :max-workers     2
                                           :max-completions 1})
          admitted-owners (atom [])
          real-open authorize/open-request
          real-run-conn @#'listener/run-connection
          queued-entered (latch)
          queued-release (latch)
          paused-second? (atom false)
          before (count (auth-audits))
          release-writer (hold-writer!)]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))
                      listener/run-connection
                      (fn [conn]
                        (if (and (= 2 (count @admitted-owners))
                                 (compare-and-set! paused-second? false true))
                          (do (.countDown queued-entered)
                              (await-uninterruptibly! queued-release 5000)
                              (real-run-conn conn))
                          (real-run-conn conn)))]
          (let [c1 (connect server)]
            (try
              (await-slots server 1)
              (.write c1 (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
              (let [c2 (connect server)]
                (try
                  (is (await! queued-entered))
                  (is (= 2 (count @admitted-owners)))
                  (is (= 0 (:policy (policy-pool-permits limit))))
                  (let [stopper (future (authorize-socket/stop! server {:stop-timeout-ms 2000}))]
                    (is (eventually #(true? @(:stopping server))))
                    (.countDown queued-release)
                    (is (nil? (deref stopper 5000 ::hung))))
                  (is (= ["" ""] [(read-all c1) (read-all c2)]))
                  (finally
                    (.close c2))))
              (finally
                (.close c1)))))
        (release-writer)
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)]
          (is (= limit (count owner-ids)))
          (is (every? integer? owner-ids))
          (is (= limit (count (set owner-ids)))
              "active and queued/undispatched owners both persisted distinct durable SQLite rows")
          (is (every? #(= {:decision "deny" :reason "unavailable" :delivery "not_started"}
                          (get by-id %))
                      owner-ids))
          (is (= limit (count added))))
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit)))
        (finally
          (.countDown queued-release)
          (release-writer)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "bounded stop! retry and interrupt preserve queued shutdown audits until drain completes"
    (let [limit 2
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "shutdown-drain-retry.sock"))
                                          {:peer-user       me
                                           :deadline-ms     2000
                                           :max-connections 2
                                           :max-workers     4
                                           :max-completions 1
                                           :stop-timeout-ms 60})
          admitted-owners (atom [])
          real-open authorize/open-request
          real-submit store/submit!
          blocked? (atom false)
          entered (latch)
          release-cb (latch)
          before (count (auth-audits))
          release-writer (hold-writer!)]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))
                      store/submit!
                      (fn [st cmd]
                        (if (and (= :authorization/record-deny (:command cmd))
                                 (= "unavailable" (get-in cmd [:detail :reason]))
                                 (compare-and-set! blocked? false true))
                          (do (.countDown entered)
                              (await-uninterruptibly! release-cb 5000)
                              (real-submit st cmd))
                          (real-submit st cmd)))]
          (let [c1 (connect server)
                c2 (connect server)]
            (try
              (.write c1 (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
              (.write c2 (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
              (await-slots server 2)
              (let [ex1 (try (authorize-socket/stop! server {:stop-timeout-ms 60}) nil
                             (catch clojure.lang.ExceptionInfo e e))]
                (is (await! entered))
                (is (= ::listener/drain-timeout (:type (ex-data ex1))))
                (is (true? (:workers-terminated? (ex-data ex1))))
                (is (false? (:completions-terminated? (ex-data ex1)))))
              (let [stop-started (latch)
                    interrupted-stop (promise)
                    t (doto (Thread.
                             (fn []
                               (.countDown stop-started)
                               (let [ex (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) nil
                                             (catch clojure.lang.ExceptionInfo e e))]
                                 (deliver interrupted-stop {:ex ex :flag (.isInterrupted (Thread/currentThread))}))))
                        (.start))]
                (is (await! stop-started))
                (Thread/sleep 30)
                (.interrupt t)
                (.join t 2000)
                (let [{:keys [ex flag]} (deref interrupted-stop 2000 nil)]
                  (is (= ::listener/drain-timeout (:type (ex-data ex))))
                  (is (true? (:interrupted? (ex-data ex))))
                  (is (false? (:completions-terminated? (ex-data ex))))
                  (is (true? flag))))
              (.countDown release-cb)
              (is (nil? (authorize-socket/stop! server {:stop-timeout-ms 2000})))
              (is (= ["" ""] [(read-all c1) (read-all c2)]))
              (finally
                (.close c1)
                (.close c2)))))
        (release-writer)
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)]
          (is (= limit (count owner-ids)))
          (is (every? integer? owner-ids))
          (is (= limit (count (set owner-ids))) "both shutdown owners persisted distinct SQLite rows")
          (is (every? #(= {:decision "deny" :reason "unavailable" :delivery "not_started"}
                          (get by-id %))
                      owner-ids))
          (is (= limit (count added))))
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit)))
        (finally
          (.countDown release-cb)
          (release-writer)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

  (testing "early client disconnects under held writer persist distinct malformed rows with accurate delivery and recover"
    (let [limit 4
          limited-env (assoc (env) :max-pending-submissions limit)
          server (authorize-socket/start! limited-env
                                          (str (fs/path *dir* "early-disconnect-held.sock"))
                                          {:peer-user       me
                                           :deadline-ms     200
                                           :max-connections 4
                                           :max-workers     8
                                           :max-completions 2})
          admitted-owners (atom [])
          real-open authorize/open-request
          before (count (auth-audits))
          release-writer (hold-writer!)]
      (try
        (with-redefs [authorize/open-request
                      (fn [& args]
                        (let [o (apply real-open args)]
                          (when (:reserved? o)
                            (swap! admitted-owners conj o))
                          o))]
          (let [f1 (future (with-open [ch (connect server)]
                             (.shutdownOutput ch)
                             (read-all ch)))
                f2 (future (with-open [ch (connect server)]
                             (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                             (.shutdownOutput ch)
                             (read-all ch)))
                f3 (future (let [ch (connect server)]
                             (.close ch)))
                f4 (future (let [ch (connect server)]
                             (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                             (.close ch)))]
            (is (= "" (deref f1 2000 ::hung)))
            (is (= "" (deref f2 2000 ::hung)))
            (deref f3 2000 ::hung)
            (deref f4 2000 ::hung)
            (await-idle! server)
            (is (= limit (count @admitted-owners)))))
        (release-writer)
        (let [by-id (audit-rows-by-id)
              owner-ids (mapv #(deref (:audit-id @(:state %))) @admitted-owners)
              added (subvec (auth-audits) before)]
          (is (= limit (count owner-ids)))
          (is (every? integer? owner-ids))
          (is (= limit (count (set owner-ids))) "all four early disconnects persisted distinct SQLite rows")
          (is (every? #(= {:decision "deny" :reason "malformed" :delivery "not_started"}
                          (select-keys (get by-id %) [:decision :reason :delivery]))
                      owner-ids))
          (is (= limit (count added))))
        (is (= {:policy limit :delivery limit :busy limit :busy-delivery limit}
               (policy-pool-permits limit)))
        (is (= "allow" (:decision (exchange server (auth-line)))))
        (finally
          (release-writer)
          (try (authorize-socket/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil)))))))
