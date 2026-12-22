(ns ts-broker.store-test
  (:require
   [babashka.fs :as fs]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [ts-broker.connections]
   [ts-broker.domain :as domain]
   [ts-broker.socket :as socket]
   [ts-broker.store :as store])
  (:import
   [java.io BufferedReader InputStreamReader]
   [java.net StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio.channels Channels SocketChannel]
   [java.time Duration Instant]
   [java.util.concurrent LinkedBlockingQueue]))

(def ^:dynamic *store* nil)
(def ^:dynamic *dir* nil)
(def ^:dynamic *clock* nil)

(use-fixtures :each
  (fn [f]
    (let [dir (fs/create-temp-dir {:prefix "ts-broker-test"})
          clock (atom (Instant/parse "2026-11-22T10:00:00Z"))
          st (store/start! (str (fs/path dir "broker.db")) {:clock #(deref clock) :audit-out (fn [_])})]
      (try
        (binding [*store* st *dir* dir *clock* clock]
          (f))
        (finally
          (store/stop! st)
          (fs/delete-tree dir))))))

(defn- write! [cmd]
  (store/write! *store* cmd))

(defn- seed! [approval]
  (write! {:command :credential/create :actor "casey"
           :credential {:name "GITHUB_TOKEN" :vault "vlt1" :item "itm1" :field "fld1"
                        :vault-title "Agents" :item-title "GitHub token" :field-label "credential" :header "Authorization"
                        :hosts ["API.github.com"]}})
  (write! {:command :assignment/assign :credentials ["GITHUB_TOKEN"] :subjects ["group:agents"]
           :mode "inject" :approval approval :actor "casey"}))

(def request
  {:op "decide" :identity "tag:t3-alice" :node "t3-alice" :groups ["agents"] :modes ["inject"]
   :credential "GITHUB_TOKEN" :host "api.github.com" :header "Authorization" :mode "inject"})

(defn- decide!
  ([]
   (decide! {}))
  ([override]
   (write! {:command :decide :request (domain/parse-request (merge request override))})))

(defn- audit-kinds []
  (mapv (juxt :kind :identity :actor :credential)
        (reverse (store/read *store* #(store/audit % {} 100)))))

(def allow
  {:decision "allow"
   :approval nil
   :secret   {:vault "vlt1" :item "itm1" :field "fld1"}
   :inject   {:header "Authorization"}})

(deftest auto-assignment-allows-and-audits
  (seed! "auto")
  (is (= allow (decide!)))
  (is (= [["credential" nil "casey" "GITHUB_TOKEN"]
          ["assignment" "group:agents" "casey" "GITHUB_TOKEN"]
          ["request" "tag:t3-alice" nil "GITHUB_TOKEN"]
          ["decision" "tag:t3-alice" nil "GITHUB_TOKEN"]
          ["use" "tag:t3-alice" nil "GITHUB_TOKEN"]]
         (audit-kinds))))

(deftest ask-approval-lifecycle
  (seed! "ask")
  (let [events (atom [])]
    (store/listen! *store* ::t #(swap! events into (remove (comp #{:changed} :event)) %))
    (is (= {:decision "pending" :approval "1"} (decide!)))
    (is (= {:decision "pending" :approval "1"} (decide!)))
    (is (= [:approval-needed] (map :event @events)) "one event per new pending approval")
    (write! {:command :approval/event :id 1 :event :approve :grant "1h" :actor "casey"})
    (is (= (assoc allow :approval "1") (decide!)))
    (testing "revoke applies on the next request"
      (write! {:command :approval/event :id 1 :event :revoke :actor "casey"})
      (is (= {:decision "pending" :approval "2"} (decide!))))
    (testing "deny closes the approval and the next request asks again"
      (write! {:command :approval/event :id 2 :event :deny :actor "casey"})
      (is (= {:decision "pending" :approval "3"} (decide!))))
    (testing "block denies until unblocked"
      (write! {:command :approval/event :id 3 :event :block :actor "casey"})
      (is (= {:decision "deny" :reason "blocked"} (decide!)))
      (write! {:command :approval/event :id 3 :event :unblock :actor "casey"})
      (is (= {:decision "pending" :approval "4"} (decide!))))
    (testing "a timed approval expires"
      (write! {:command :approval/event :id 4 :event :approve :grant "1h" :actor "casey"})
      (is (= "allow" (:decision (decide!))))
      (swap! *clock* #(.plus ^Instant % (Duration/ofMinutes 61)))
      (is (= {:decision "pending" :approval "5"} (decide!))))
    (is (= [[1 :revoked "casey"] [2 :denied "casey"] [3 :closed "casey"] [4 :expired "casey"] [5 :pending nil]]
           (store/read *store* (fn [db] (mapv #((juxt :id :state :approver) (store/approval db %)) (range 1 6))))))))

(deftest a-once-approval-survives-a-wrong-header
  (seed! "ask")
  (decide!)
  (write! {:command :approval/event :id 1 :event :approve :grant "once" :actor "casey"})
  (is (= [{:decision "deny" :reason "header"} (assoc allow :approval "1") {:decision "pending" :approval "2"}]
         [(decide! {:header "X-Other"}) (decide!) (decide!)])))

(deftest invalid-commands-roll-back-alone
  (seed! "ask")
  (let [before (audit-kinds)
        bad (store/submit! *store* {:command :approval/event :id 99 :event :approve :grant "once" :actor "casey"})
        good (store/submit! *store* {:command :decide :request (domain/parse-request request)})]
    (is (= ["Approval 99 cannot take approve."] (store/invalid-errors (:error @bad))))
    (is (= {:decision "pending" :approval "1"} (:result @good)))
    (is (= (into before [["request" "tag:t3-alice" nil "GITHUB_TOKEN"]
                         ["approval" "tag:t3-alice" nil "GITHUB_TOKEN"]
                         ["decision" "tag:t3-alice" nil "GITHUB_TOKEN"]])
           (audit-kinds)))))

(deftest concurrent-requests-share-one-pending-approval
  (seed! "ask")
  (let [answers (->> (range 20) (mapv (fn [_] (future (decide!)))) (mapv deref))]
    (is (= #{{:decision "pending" :approval "1"}} (set answers)))))

(defn- approval-states []
  (store/read *store* (fn [db] (mapv #((juxt :id :state) (store/approval db %)) (range 1 4)))))

(defn- approval-audits []
  (->> (store/read *store* #(store/audit % {:kind "approval"} 100))
       reverse
       (mapv (juxt :actor (comp :state :detail)))))

(deftest an-approval-covers-only-the-host-it-was-requested-for
  (write! {:command :credential/create :actor "casey"
           :credential {:name "GITHUB_TOKEN" :vault "vlt1" :item "itm1" :field "fld1"
                        :vault-title "Agents" :item-title "GitHub token" :field-label "credential" :header "Authorization"
                        :hosts ["api.github.com" "uploads.github.com"]}})
  (write! {:command :assignment/assign :credentials ["GITHUB_TOKEN"] :subjects ["group:agents"]
           :mode "inject" :approval "ask" :actor "casey"})
  (decide!)
  (write! {:command :approval/event :id 1 :event :approve :grant "once" :actor "casey"})
  (is (= {:decision "pending" :approval "2"} (decide! {:host "uploads.github.com"})))
  (is (= "1" (:approval (decide! {:host "API.github.com."}))))
  (testing "a block covers every host"
    (write! {:command :approval/event :id 2 :event :block :actor "casey"})
    (is (= {:decision "deny" :reason "blocked"} (decide!)))))

(deftest unblocking-lifts-the-block-on-every-host
  (write! {:command :credential/create :actor "casey"
           :credential {:name "GITHUB_TOKEN" :vault "vlt1" :item "itm1" :field "fld1"
                        :vault-title "Agents" :item-title "GitHub token" :field-label "credential" :header "Authorization"
                        :hosts ["api.github.com" "uploads.github.com"]}})
  (write! {:command :assignment/assign :credentials ["GITHUB_TOKEN"] :subjects ["group:agents"]
           :mode "inject" :approval "ask" :actor "casey"})
  (decide!)
  (decide! {:host "uploads.github.com"})
  (write! {:command :approval/event :id 1 :event :block :actor "casey"})
  (write! {:command :approval/event :id 2 :event :block :actor "casey"})
  (write! {:command :approval/event :id 2 :event :unblock :actor "casey"})
  (is (= [{:decision "pending" :approval "3"} {:decision "pending" :approval "4"}]
         [(decide!) (decide! {:host "uploads.github.com"})])))

(deftest deleting-a-credential-supersedes-its-approvals
  (seed! "ask")
  (decide!)
  (decide! {:identity "tag:t3-bob"})
  (write! {:command :approval/event :id 2 :event :approve :grant "forever" :actor "casey"})
  (decide! {:identity "tag:t3-carol"})
  (write! {:command :approval/event :id 3 :event :block :actor "casey"})
  (write! {:command :credential/delete :name "GITHUB_TOKEN" :actor "kim"
           :revision (:revision (store/read *store* #(store/credential % "GITHUB_TOKEN")))})
  (is (= [nil [] [[1 :superseded] [2 :superseded] [3 :closed]] {:decision "deny" :reason "unknown"}]
         [(store/read *store* #(store/credential % "GITHUB_TOKEN"))
          (store/read *store* store/assignments)
          (approval-states)
          (decide!)]))
  (is (= [["kim" "superseded"] ["kim" "superseded"] ["kim" "closed"]]
         (take-last 3 (approval-audits)))))

(deftest approvals-record-the-revision-and-host-they-were-requested-under
  (seed! "ask")
  (decide! {:host "API.github.com."})
  (is (= {:revision (:revision (store/read *store* #(store/credential % "GITHUB_TOKEN")))
          :host     "api.github.com"}
         (select-keys (store/read *store* #(store/approval % 1)) [:revision :host]))))

(deftest editing-a-credential-supersedes-its-approvals
  (seed! "ask")
  (decide!)
  (decide! {:identity "tag:t3-bob"})
  (write! {:command :approval/event :id 2 :event :approve :grant "forever" :actor "casey"})
  (decide! {:identity "tag:t3-carol"})
  (write! {:command :approval/event :id 3 :event :block :actor "casey"})
  (let [{:keys [revision]} (store/read *store* #(store/credential % "GITHUB_TOKEN"))]
    (write! {:command :credential/update :name "GITHUB_TOKEN" :revision revision :actor "kim"
             :header "Authorization" :hosts ["*.github.com"]}))
  (is (= [[1 :superseded] [2 :superseded] [3 :blocked]] (approval-states)))
  (is (= [["kim" "superseded"] ["kim" "superseded"]] (take-last 2 (approval-audits))))
  (is (= ["Approval 1 was superseded by a change to its credential. The next request asks again."]
         (store/invalid-errors
          (:error @(store/submit! *store* {:command :approval/event :id 1 :event :approve :grant "once"
                                           :actor "casey"}))))
      "approving a superseded approval is refused")
  (is (= [{:decision "pending" :approval "4"} {:decision "pending" :approval "5"} {:decision "deny" :reason "blocked"}]
         [(decide!) (decide! {:identity "tag:t3-bob"}) (decide! {:identity "tag:t3-carol"})])
      "the next request asks again under the new revision")
  (is (= (:revision (store/read *store* #(store/credential % "GITHUB_TOKEN")))
         (:revision (store/read *store* #(store/approval % 4))))))

(deftest a-save-without-changes-keeps-the-approvals
  (seed! "ask")
  (decide!)
  (let [{:keys [revision]} (store/read *store* #(store/credential % "GITHUB_TOKEN"))]
    (write! {:command :credential/update :name "GITHUB_TOKEN" :revision revision :actor "kim"
             :header "Authorization" :hosts ["api.github.com"]})
    (is (= [revision :pending]
           [(:revision (store/read *store* #(store/credential % "GITHUB_TOKEN")))
            (:state (store/read *store* #(store/approval % 1)))]))))

(deftest writer-syncs-in-full
  (is (= [{:synchronous 2}] (sq/query (:writer *store*) "pragma synchronous"))))

(defn- start-error [path]
  (try
    (store/stop! (store/start! path {:audit-out (fn [_])}))
    nil
    (catch clojure.lang.ExceptionInfo e
      (ex-message e))))

(defn- refusal [path version]
  (str "The database " path " has schema version " version " and ts-broker opens versions 3 to "
       store/schema-version "."))

(deftest opens-only-the-schema-versions-it-knows
  (is (= [{:user_version store/schema-version}] (sq/query (:writer *store*) "pragma user_version")))
  (is (nil? (start-error (:path *store*))) "a database it created opens again")
  (let [unversioned (str (fs/path *dir* "unversioned.db"))
        newer (str (fs/path *dir* "newer.db"))
        first-release (str (fs/path *dir* "first-release.db"))]
    (doto (sq/open first-release)
      (sq/execute! "pragma user_version = 1")
      (sq/close!))
    (is (= (refusal first-release 1) (start-error first-release))
        "approvals became per host after version 1")
    (doto (sq/open unversioned)
      (sq/execute! "create table credential (name text primary key)")
      (sq/close!))
    (doto (sq/open newer)
      (sq/execute! "pragma user_version = 99")
      (sq/close!))
    (is (= [(refusal unversioned 0) (refusal newer 99)]
           [(start-error unversioned) (start-error newer)]))))

;; Upgrade and rollback

(def ^:private v3-rows
  ["insert into credential values ('GITHUB_TOKEN', 'vlt1', 'itm1', 'fld1', 'Agents', 'GitHub token', 'credential',
     'Authorization', '[\"api.github.com\"]', 'rev-1', '2026-11-01T10:00:00Z', '2026-11-01T10:00:00Z', 'casey')"
   "insert into assignment values ('group:agents', 'GITHUB_TOKEN', 'inject', 'ask', 'casey', '2026-11-01T10:00:00Z')"
   "insert into approval values (1, 'tag:t3-alice', 'GITHUB_TOKEN', 'inject', 'rev-1', 'api.github.com', 'approved',
     '2026-11-01T10:01:00Z', '2026-11-01T10:02:00Z', 'casey', null, null)"
   "insert into audit values (1, '2026-11-01T10:01:00Z', 'approval', 'tag:t3-alice', 'casey', 'GITHUB_TOKEN', '{\"state\":\"approved\"}')"])

(defn- v3-database!
  "Writes a database of schema version 3, as the previous release left it,
  holding one credential, assignment, standing approval and audit row,
  and `extra` statements."
  [path & extra]
  (let [conn (sq/open path)]
    (doseq [stmt (concat (second (first store/migrations)) v3-rows extra)]
      (sq/execute! conn stmt))
    (sq/execute! conn "pragma user_version = 3")
    (sq/close! conn)))

(defn- contents [st]
  (store/read st (fn [db] {:credentials (store/credentials db)
                           :assignments (store/assignments db)
                           :approvals   (store/open-approvals db)
                           :audit       (store/audit db {} 100)})))

(defn- user-version [path]
  (let [conn (sq/open path)]
    (try (:user_version (first (sq/query conn "pragma user_version")))
         (finally (sq/close! conn)))))

(defn- tables [path]
  (let [conn (sq/open path)]
    (try (set (map :name (sq/query conn "select name from sqlite_master where type = 'table' and name not like 'sqlite_%'")))
         (finally (sq/close! conn)))))

(defn- with-open-store [path f]
  (let [st (store/start! path {:audit-out (fn [_])})]
    (try (f st) (finally (store/stop! st)))))

(deftest upgrades-a-version-3-database-and-keeps-its-grants
  (let [path (str (fs/path *dir* "v3.db"))
        _ (v3-database! path)
        st (store/start! path {:audit-out (fn [_])})]
    (try
      (is (= store/schema-version (user-version path)))
      (is (= {:credentials ["GITHUB_TOKEN"] :assignments [["group:agents" "ask"]] :approvals [[1 :approved]] :audit [1]}
             (-> (contents st)
                 (update :credentials #(mapv :name %))
                 (update :assignments #(mapv (juxt :subject :approval) %))
                 (update :approvals #(mapv (juxt :id :state) %))
                 (update :audit #(mapv :id %)))))
      (is (= (assoc allow :approval "1")
             (store/write! st {:command :decide :request (domain/parse-request request)}))
          "the standing approval still allows")
      (finally
        (store/stop! st)))))

(deftest a-failed-upgrade-leaves-version-3-untouched
  (let [path (str (fs/path *dir* "v3.db"))]
    (v3-database! path "create table google_link (account_id text)")
    (is (= "sqlite3: table google_link already exists" (start-error path)))
    (is (= 3 (user-version path)))
    (is (not (contains? (tables path) "google_connection")))
    (doto (sq/open path)
      (sq/execute! "drop table google_link")
      (sq/close!))
    (is (nil? (start-error path)) "a later start upgrades once the conflict is gone")
    (is (= store/schema-version (user-version path)))))

(deftest downgrade-returns-to-version-3-only-without-google-accounts
  (let [path (str (fs/path *dir* "v4.db"))
        _ (v3-database! path)
        st (store/start! path {:audit-out (fn [_])})
        consent {:command :google/consent :actor "casey@example.test" :member "casey" :intent "add"
                 :issuer "https://accounts.google.com" :client-id "client-1" :subject "sub-downgrade"
                 :scopes ["openid" "email" "https://www.googleapis.com/auth/calendar.calendarlist.readonly"
                          "https://www.googleapis.com/auth/calendar.events"]
                 :refresh-token "rt-downgrade-secret"}
        {:keys [account-id]} (store/write! st consent)]
    (store/stop! st)
    (let [e (try (store/downgrade! path) nil (catch clojure.lang.ExceptionInfo e e))]
      (is (= {:type ::store/downgrade :path path :held {"google_connection" 1 "google_link" 1}} (ex-data e)))
      (is (not (str/includes? (ex-message e) "rt-downgrade-secret"))))
    (is (= store/schema-version (user-version path)) "a refused downgrade changes nothing")
    (let [st (store/start! path {:audit-out (fn [_])})
          {:keys [retry-ref]} (store/write! st {:command :google/disconnect :actor "casey@example.test" :member "casey"
                                                :account-id account-id :confirm account-id})]
      (store/stop! st)
      (is (= {"google_revocation" 1} (:held (ex-data (try (store/downgrade! path) (catch Exception e e)))))
          "a pending revocation still holds a grant")
      (let [st (store/start! path {:audit-out (fn [_])})]
        (store/write! st {:command :google/revocation-finished :actor "casey@example.test" :member "casey"
                          :retry-ref retry-ref :upstream "ok" :presented "rt-downgrade-secret"})
        (store/stop! st)))
    (let [before (with-open-store path contents)]
      (store/downgrade! path)
      (is (= 3 (user-version path)))
      (is (= #{"credential" "assignment" "approval" "audit"} (tables path)))
      (is (= before (with-open-store path contents)) "upgrading again keeps every row"))
    (is (= store/schema-version (user-version path)))
    (testing "only the current version downgrades"
      (store/downgrade! path)
      (is (= ::store/schema (:type (ex-data (try (store/downgrade! path) (catch Exception e e)))))))))

(defn- credential []
  (store/read *store* #(store/credential % "GITHUB_TOKEN")))

(deftest updates-change-only-header-and-hosts
  (seed! "auto")
  (let [{:keys [revision] :as before} (credential)]
    (write! {:command :credential/update :name "GITHUB_TOKEN" :revision revision :actor "kim"
             :header "X-Api-Key" :hosts ["*.GitHub.com"] :vault "evil" :item "evil" :field "evil"})
    (is (= (assoc (select-keys before [:name :vault :item :field :field-label :created])
                  :header "X-Api-Key" :hosts ["*.github.com"] :editor "kim")
           (select-keys (credential) [:name :vault :item :field :field-label :created :header :hosts :editor])))
    (is (not= revision (:revision (credential))))
    (is (= ["This credential changed or was deleted since the form was shown. Reload the page."]
           (store/invalid-errors
            (:error @(store/submit! *store* {:command :credential/update :name "GITHUB_TOKEN" :revision revision
                                             :actor "kim" :header "Authorization" :hosts ["api.github.com"]}))))
        "a second edit from the same form is refused")))

(deftest title-refreshes-change-only-titles-and-keep-the-revision
  (seed! "auto")
  (let [before (credential)
        renamed {:name "GITHUB_TOKEN" :vault-title "Agents" :item-title "GitHub bot" :field-label "token"}]
    (is (= 1 (write! {:command :credential/titles
                      :titles  [renamed
                                {:name "NOPE" :vault-title "A" :item-title "B" :field-label "C"}
                                {:name "GITHUB_TOKEN" :vault-title "" :item-title "x" :field-label "y"}]})))
    (is (= (merge before (dissoc renamed :name)) (credential)))
    (is (= 0 (write! {:command :credential/titles :titles [renamed]})) "an unchanged title is not written again")
    (is (= ["credential" nil "GITHUB_TOKEN" {:action "titles" :item-title "GitHub bot" :field-label "token"}]
           ((juxt :kind :actor :credential #(select-keys (:detail %) [:action :item-title :field-label]))
            (first (store/read *store* #(store/audit % {:kind "credential"} 1))))))))

(deftest updates-refuse-a-recreated-credential
  (seed! "auto")
  (let [{:keys [revision]} (credential)]
    (write! {:command :credential/delete :name "GITHUB_TOKEN" :revision (:revision (credential)) :actor "kim"})
    (write! {:command :credential/create :actor "kim"
             :credential {:name "GITHUB_TOKEN" :vault "vlt2" :item "itm2" :field "fld2"
                          :vault-title "Other" :item-title "Other" :field-label "other" :header "Authorization" :hosts ["api.github.com"]}})
    (is (= ["This credential changed or was deleted since the form was shown. Reload the page."]
           (store/invalid-errors
            (:error @(store/submit! *store* {:command :credential/update :name "GITHUB_TOKEN" :revision revision
                                             :actor "casey" :header "X-Api-Key" :hosts ["api.github.com"]})))))
    (is (= {:item "itm2" :header "Authorization"} (select-keys (credential) [:item :header])))))

(deftest deletes-only-the-revision-the-form-showed
  (seed! "auto")
  (let [{:keys [revision]} (credential)]
    (write! {:command :credential/update :name "GITHUB_TOKEN" :revision revision
             :actor "kim" :header "X-Api-Key" :hosts ["api.github.com"]})
    (is (= ["This credential changed or was deleted since the form was shown. Reload the page."]
           (store/invalid-errors
            (:error @(store/submit! *store* {:command :credential/delete :name "GITHUB_TOKEN"
                                             :revision revision :actor "casey"})))))
    (is (= "X-Api-Key" (:header (credential))))
    (write! {:command :credential/delete :name "GITHUB_TOKEN" :revision (:revision (credential)) :actor "casey"})
    (is (nil? (credential)))))

(deftest deleting-a-missing-credential-changes-nothing
  (let [before (audit-kinds)]
    (is (= ["This credential changed or was deleted since the form was shown. Reload the page."]
           (store/invalid-errors
            (:error @(store/submit! *store* {:command :credential/delete :name "NOPE" :actor "casey"})))))
    (is (= before (audit-kinds)))))

(defn- connect ^SocketChannel [path]
  (doto (SocketChannel/open StandardProtocolFamily/UNIX)
    (.connect (UnixDomainSocketAddress/of (str path)))))

(defn- ask-socket [path lines]
  (with-open [ch (connect path)]
    (let [out (Channels/newOutputStream ch)
          in (BufferedReader. (InputStreamReader. (Channels/newInputStream ch)))]
      (mapv (fn [line]
              (.write out (.getBytes (str line "\n") "UTF-8"))
              (.flush out)
              (some-> (.readLine in) (json/parse-string true)))
            lines))))

(defn- with-socket [opts f]
  (let [path (fs/path *dir* "decide.sock")
        server (socket/start! *store* (str path) opts)]
    (try
      (f path)
      (finally
        (socket/stop! server)))))

(def malformed {:decision "deny" :reason "malformed"})

(deftest socket-answers-ndjson-requests-in-sequence
  (seed! "auto")
  (with-socket {}
    (fn [path]
      (is (= "rw-rw----" (fs/posix->str (fs/posix-file-permissions path))))
      (is (= [allow malformed malformed malformed {:decision "deny" :reason "unknown"}]
             (ask-socket path [(json/generate-string request)
                               "not json"
                               (json/generate-string (dissoc request :mode))
                               (json/generate-string (assoc request :credential "github_token"))
                               (json/generate-string (assoc request :credential "OTHER"))]))))))

(deftest socket-refuses-malformed-requests-before-the-audit
  (seed! "auto")
  (let [before (audit-kinds)]
    (with-socket {:max-line 4096}
      (fn [path]
        (is (= [malformed malformed malformed]
               (ask-socket path [(json/generate-string (assoc request :credential (apply str (repeat 65 "A"))))
                                 (json/generate-string (assoc request :identity (apply str (repeat 2000 "x"))))
                                 (json/generate-string (assoc request :node (apply str (repeat 300 "x"))))])))
        (with-open [ch (connect path)]
          (let [lines (str (json/generate-string (assoc request :groups [(apply str (repeat 5000 "g"))])) "\n"
                           (json/generate-string request) "\n")
                in (BufferedReader. (InputStreamReader. (Channels/newInputStream ch)))]
            (.write ch (java.nio.ByteBuffer/wrap (.getBytes lines "UTF-8")))
            (is (= [malformed nil] [(json/parse-string (.readLine in) true) (.readLine in)])
                "an over-long line is answered and closes the connection")))))
    (is (= before (audit-kinds)))))

(deftest socket-needs-one-object-per-terminated-line
  (seed! "auto")
  (let [before (audit-kinds)
        line (json/generate-string request)]
    (with-socket {}
      (fn [path]
        (is (= [malformed malformed malformed]
               (ask-socket path [(str line line) (str line " x") (str line " {}")])))
        (with-open [ch (connect path)]
          (let [in (BufferedReader. (InputStreamReader. (Channels/newInputStream ch)))]
            (.write ch (java.nio.ByteBuffer/wrap (.getBytes line "UTF-8")))
            (.shutdownOutput ch)
            (is (= [malformed nil] [(json/parse-string (.readLine in) true) (.readLine in)])
                "a request without its newline at the end of the stream is malformed")))))
    (is (= before (audit-kinds)))))

(defn- closed-within? [^SocketChannel ch ms]
  (let [read (future (.read ch (java.nio.ByteBuffer/allocate 1)))]
    (= -1 (deref read ms ::open))))

(deftest socket-closes-idle-connections
  (with-socket {:read-timeout-ms 200}
    (fn [path]
      (with-open [ch (connect path)]
        (.write ch (java.nio.ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
        (is (closed-within? ch 2000))))))

(deftest socket-caps-open-connections
  (seed! "auto")
  (with-socket {:max-connections 2}
    (fn [path]
      (with-open [a (connect path)
                  b (connect path)
                  c (connect path)]
        (is (closed-within? c 2000) "the third connection is refused")
        (is (not (closed-within? a 200)))
        (.close a)
        (.close b)
        (Thread/sleep 100)
        (is (= [allow] (ask-socket path [(json/generate-string request)]))
            "a closed connection frees its slot")))))

(deftest timed-read-refuses-non-positive-wait-and-returns-reader-on-interrupt
  (let [ran? (atom false)]
    (doseq [wait [Duration/ZERO (Duration/ofMillis -10)]]
      (is (= ::store/busy
             (try
               (store/read *store* wait (fn [_] (reset! ran? true)))
               nil
               (catch Exception e (:type (ex-data e))))))
      (is (false? @ran?))))
  (let [res (store/read *store* (Duration/ofSeconds 1)
                        (fn [_]
                          (.interrupt (Thread/currentThread))
                          :ok))
        interrupted? (Thread/interrupted)]
    (is (= :ok res))
    (is (true? interrupted?)))
  (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*)))))

(deftest submit-queues-command-when-caller-thread-is-interrupted
  (seed! "auto")
  (let [res (promise)
        t (Thread.
           ^Runnable
           (bound-fn []
             (.interrupt (Thread/currentThread))
             (deliver res
                      (try
                        (let [p (store/submit! *store* {:command :decide :request (domain/parse-request request)})]
                          {:promise p :interrupted? (.isInterrupted (Thread/currentThread))})
                        (catch Throwable e
                          {:thrown (.getName (class e))})))))]
    (.start t)
    (let [{:keys [promise interrupted? thrown]} (deref res 5000 ::hung)]
      (.join t 5000)
      (is (nil? thrown))
      (is (true? interrupted?))
      (is (= {:result allow} (deref promise 5000 ::hung))))))

(deftest on-complete-settles-once-for-commit-rollback-and-pre-dispatch-failures
  (seed! "auto")
  (testing "runs once before promise delivery on commit and savepoint rollback"
    (let [events (atom [])
          p-ok (store/submit! *store* {:command     :decide
                                       :request     (domain/parse-request request)
                                       :on-complete #(swap! events conj [:ok (boolean (:result %)) (boolean (:error %))])})
          p-bad (store/submit! *store* {:command     :approval/event
                                        :id          999
                                        :event       :approve
                                        :grant       "once"
                                        :actor       "casey"
                                        :on-complete #(swap! events conj [:bad (boolean (:result %)) (boolean (:error %))])})]
      (is (= {:result allow} (deref p-ok 5000 ::hung)))
      (is (some? (:error (deref p-bad 5000 ::hung))))
      (is (= [[:ok true false] [:bad false true]] @events))))

  (testing "runs once per queued command when begin immediate, savepoint, or outer commit fails"
    (doseq [failing-sql ["begin immediate" "savepoint command" "commit"]]
      (testing failing-sql
        (let [settled (atom [])
              real-execute sq/execute!
              failed? (atom false)
              p1 (promise)
              p2 (promise)]
          (with-redefs [sq/execute!
                        (fn [conn sql]
                          (if (and (= failing-sql sql) (compare-and-set! failed? false true))
                            (throw (ex-info (str "fail-" failing-sql) {:sql failing-sql}))
                            (real-execute conn sql)))]
            (let [s1 (store/submit! *store* {:command     :decide
                                             :request     (domain/parse-request request)
                                             :on-complete #(do (swap! settled conj [:c1 (boolean (:error %))])
                                                               (deliver p1 %))})
                  s2 (store/submit! *store* {:command     :decide
                                             :request     (domain/parse-request request)
                                             :on-complete #(do (swap! settled conj [:c2 (boolean (:error %))])
                                                               (deliver p2 %))})]
              (is (some? (:error (deref s1 5000 ::hung))))
              (is (some? (deref s2 5000 ::hung)))
              (is (some? (deref p1 5000 ::hung)))
              (is (some? (deref p2 5000 ::hung)))))
          (is (= #{:c1 :c2} (set (map first @settled))))
          (is (= 2 (count @settled)) "each command settles exactly once")))))

  (testing "throwing on-complete does not block promise delivery or later commands"
    (let [p1 (store/submit! *store* {:command     :decide
                                     :request     (domain/parse-request request)
                                     :on-complete (fn [_] (throw (ex-info "callback-boom" {})))})
          p2 (store/submit! *store* {:command :decide
                                     :request (domain/parse-request request)})]
      (is (= {:result allow} (deref p1 5000 ::hung)))
      (is (= {:result allow} (deref p2 5000 ::hung))))))
