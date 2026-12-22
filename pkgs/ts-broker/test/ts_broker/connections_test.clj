(ns ts-broker.connections-test
  (:refer-clojure :exclude [read])
  (:require
   [babashka.fs :as fs]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [ts-broker.connections :as connections]
   [ts-broker.google :as google]
   [ts-broker.store :as store])
  (:import
   [java.util.concurrent CountDownLatch]))

(def ^:dynamic *store* nil)
(def ^:dynamic *audits* nil)

(defn- with-store [f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-connections"})
        audits (atom [])
        st (store/start! (str (fs/path dir "broker.db")) {:audit-out #(swap! audits conj %)})]
    (try
      (binding [*store* st *audits* audits]
        (f))
      (finally
        (store/stop! st)
        (fs/delete-tree dir)))))

(use-fixtures :each with-store)

(def issuer "https://accounts.google.com")
(def client "client-1.apps.googleusercontent.com")
(def full ["openid" "email" google/scope-list google/scope-events])
(def read-only ["openid" "email" google/scope-list google/scope-events-read])

(defn- write! [cmd]
  (store/write! *store* cmd))

(defn- read [f & args]
  (store/read *store* #(apply f % args)))

(defn- consent-cmd [member subject token]
  {:command :google/consent :actor (str member "@example.test") :member member :intent "add"
   :issuer issuer :client-id client :subject subject :scopes full :refresh-token token})

(defn- consent!
  [member subject & {:keys [intent account-id scopes refresh-token] :or {intent "add" scopes full}}]
  (write! (assoc (consent-cmd member subject refresh-token)
                 :intent intent :account-id account-id :scopes scopes)))

(defn- disconnect! [member account-id]
  (write! {:command :google/disconnect :actor (str member "@example.test") :member member
           :account-id account-id :confirm account-id}))

(defn- finish! [member retry-ref upstream]
  (write! {:command :google/revocation-finished :actor (str member "@example.test") :member member
           :retry-ref retry-ref :upstream upstream}))

(defn- select!
  "Discovers `calendars` for the link and submits the ones with an
  `:access`."
  [member account-id calendars]
  (let [{:keys [revision]} (read connections/account member account-id)
        ids (:calendar-ids (write! {:command :google/calendar-ids :member member :account-id account-id
                                    :google-ids (mapv :google-id calendars)}))
        discovered (mapv #(assoc % :calendar-id (ids (:google-id %))) calendars)]
    (write! {:command    :google/select :actor (str member "@example.test") :member member
             :account-id account-id :revision revision :discovered discovered
             :selections (vec (for [c discovered :when (:access c)]
                                (select-keys c [:calendar-id :access])))})))

(defn- token-of [member account-id]
  (:refresh-token (read connections/link-credential member account-id)))

;; The contract's world as stored rows

(defn- seed!
  "Writes `world`'s connections, links, selections and pending revocations
  into the store's database, with each credential handle as the stored
  refresh token."
  [{:keys [connections links pendingRevocations]}]
  (let [db (sq/open (:path *store*))
        ids (into {}
                  (for [[sub {:keys [credentialHandle scopes working]}] connections]
                    [(name sub)
                     (:last-insert-rowid
                      (sq/execute! db ["insert into google_connection
                                          (issuer, client_id, subject, refresh_token, scopes, working, generation, created, updated)
                                        values (?, ?, ?, ?, ?, ?, 1, 'seed', 'seed')"
                                       issuer client (name sub) (or credentialHandle (str "handle-" (name sub)))
                                       (json/generate-string scopes) (if working 1 0)]))]))]
    (doseq [[id {:keys [member sub label state ceiling revision selections]}] links]
      (sq/execute! db ["insert into google_link (account_id, member, connection, label, ceiling, state, revision, created, updated)
                        values (?, ?, ?, ?, ?, ?, ?, 'seed', 'seed')"
                       (name id) member (ids sub) label ceiling state (or revision "r0")])
      (doseq [{:keys [calendarId access accessRole] calendar-name :name} selections]
        (sq/execute! db ["insert into google_calendar (calendar_id, account_id, google_id) values (?, ?, ?)"
                         calendarId (name id) (str "google-" calendarId)])
        (sq/execute! db ["insert into google_selection (calendar_id, name, access_role, access) values (?, ?, ?, ?)"
                         calendarId calendar-name accessRole access])))
    (doseq [[ref {:keys [member sub credentialHandle]}] pendingRevocations]
      (sq/execute! db ["insert into google_revocation
                          (retry_ref, member, issuer, client_id, subject, refresh_token, label, attempts, created, updated)
                        values (?, ?, ?, ?, ?, ?, null, 0, 'seed', 'seed')"
                       (name ref) member issuer client sub (or credentialHandle (str "handle-" sub))]))
    (sq/close! db)))

(def world
  (json/parse-string (slurp (io/resource "ts_broker/fixtures/world.json")) true))

(defn- fixture [suite]
  (json/parse-string (slurp (io/resource (str "ts_broker/fixtures/" suite ".json"))) true))

(defn- member-of [login]
  (get (:logins world) (keyword login)))

(defmacro ^:private in-fresh-store
  "Runs `body` against a new store seeded with `w`."
  [w & body]
  `(with-store (fn [] (seed! ~w) ~@body)))

;; Contract fixtures

(def ^:private endpoint-outcomes
  "Callback outcomes that the HTTP flow decides before the store sees a
  consent."
  #{"flow_unknown" "flow_foreign" "flow_used" "flow_expired" "consent_denied" "consent_failed"
    "exchange_failed" "identity_invalid"})

(defn- callback-world
  "Returns the world with a callback case's stored connections and pending
  revocations laid over it."
  [{:keys [connections pendingRevocations]}]
  (reduce (fn [w {:keys [sub scopes working links]}]
            (reduce (fn [w {:keys [accountId member]}]
                      (update-in w [:links (keyword accountId)]
                                 #(or % {:member member :sub sub :label nil
                                         :state (if working "ok" "reconnect_required")
                                         :ceiling (or (google/scope-ceiling scopes) "read")
                                         :selections []})))
                    (assoc-in w [:connections (keyword sub)] {:scopes scopes :working working})
                    links))
          (update world :pendingRevocations merge pendingRevocations)
          connections))

(deftest consent-follows-the-callback-fixtures
  (doseq [{:keys [case input expect]} (fixture "oauth-callback")
          :when (not (endpoint-outcomes (:outcome expect)))
          :let [{:keys [exchange login]} input
                flow (first (:flows input))]]
    (testing case
      (in-fresh-store (callback-world input)
        (let [result (consent! (member-of login) (get-in exchange [:idToken :sub])
                               :intent (:intent flow) :account-id (:accountId flow) :scopes (:scopes exchange)
                               :refresh-token (when (:refreshToken exchange) "fresh-refresh-token"))]
          (is (= (select-keys expect [:outcome :credential :link :ceiling])
                 (cond-> {:outcome    (:outcome result)
                          :credential (:credential result "none")
                          :link       ({"linked" "created" "reconnected" "updated"} (:outcome result) "none")}
                   (:ceiling result) (assoc :ceiling (:ceiling result)))))
          (when (= "already_linked" (:outcome result))
            (is (str/includes? (:redirect expect) (:account-id result)))))))))

(defn- picker-world [{:keys [accountId owner state ceiling credentialCeiling revision]}]
  {:connections {:sub-picker {:scopes  (if (= "read" credentialCeiling) read-only full)
                              :working (not= "off" credentialCeiling)}}
   :links       {(keyword accountId) {:member owner :sub "sub-picker" :label nil :state state
                                      :ceiling ceiling :revision revision :selections []}}})

(defn- add-calendars! [account-id calendar-ids]
  (let [db (sq/open (:path *store*))]
    (doseq [id calendar-ids]
      (sq/execute! db ["insert into google_calendar (calendar_id, account_id, google_id) values (?, ?, ?)"
                       id account-id (str "google-" id)]))
    (sq/close! db)))

(defn- kebab-selections [selections]
  (if (sequential? selections)
    (mapv #(if (map? %) {:calendar-id (:calendarId %) :access (:access %)} %) selections)
    selections))

(deftest selection-follows-the-picker-fixtures
  (doseq [{:keys [case input expect]} (fixture "picker")
          :let [{:keys [member link discovered submission]} input]]
    (testing case
      (in-fresh-store (picker-world link)
        (add-calendars! (:accountId link) (map :calendarId discovered))
        (let [result (write! {:command    :google/select :actor "x" :member member
                              :account-id (:accountId submission) :revision (:revision submission)
                              :discovered (mapv (fn [{:keys [calendarId accessRole]}]
                                                  {:calendar-id calendarId :name nil :access-role accessRole})
                                                discovered)
                              :selections (kebab-selections (:selections submission))})]
          (is (= expect
                 (if (= "saved" (:outcome result))
                   {:accept   true
                    :selected (mapv (fn [s] {:calendarId (:calendar-id s) :access (:access s)}) (:selected result))}
                   {:accept false :error (:outcome result)}))))))))

(defn- fake-revoke!
  "Revokes `member`'s pending record `ref` as the network layer will, with
  the record's own credential, which must be `expected`."
  [member ref upstream expected]
  (if-let [{:keys [refresh-token]} (read connections/revocation-credential member ref)]
    (do (is (= expected refresh-token) "revoke presents the record's own credential")
        {:outcome (:outcome (finish! member ref upstream)) :called true})
    {:outcome "not_found" :called false}))

(defn- socket-answer [{:keys [op member accountId]}]
  (case op
    "accounts" {:v 1 :ok true
                :accounts (mapv (fn [{:keys [account-id label state]}]
                                  {:accountId account-id :label label :state state})
                                (read connections/member-accounts member))}
    "calendars" (let [{:keys [error calendars]} (read connections/calendars member accountId)]
                  (if error
                    {:v 1 :ok false :error error}
                    {:v 1 :ok true :accountId accountId
                     :calendars (mapv (fn [c] {:calendarId (:calendar-id c) :name (:name c) :access (:access c)})
                                      calendars)}))))

(defn- lifecycle-step
  "Runs one step of a disconnect fixture case against the store. `refs`
  maps the fixture's retry references to the minted ones."
  [refs {:keys [step login accountId confirm revoke mint retryRef expectedHandle request method path sub]}]
  (let [member (member-of login)
        ref (@refs retryRef retryRef)]
    (case step
      "disconnect"
      (let [{:keys [outcome retry-ref]} (write! {:command :google/disconnect :actor login :member member
                                                 :account-id accountId :confirm confirm})]
        (cond
          (not= "revoking" outcome) {:result outcome :revokeCalled false :credential "retained"}

          (= "revoked" (:outcome (fake-revoke! member retry-ref revoke expectedHandle)))
          {:result "revoked" :revokeCalled true :credential "deleted"}

          :else
          (do (swap! refs assoc mint retry-ref)
              {:result "revocation_pending" :revokeCalled true :credential "pending" :retryRef mint})))

      "retry"
      (let [{:keys [outcome called]} (fake-revoke! member ref revoke expectedHandle)]
        {:result outcome :revokeCalled called})

      "discovery" {:accounts (mapv :account-id (read connections/member-accounts member))}
      "socket" (socket-answer request)

      "route"
      (if (if (= "GET" method)
            (read connections/account member (last (str/split path #"/")))
            (read connections/revocation-credential member ref))
        {:status 200}
        {:status 404 :reason "not_found"})

      "consent" {:outcome (:outcome (consent! member sub :refresh-token "fresh-refresh-token"))})))

(deftest lifecycle-follows-the-disconnect-fixtures
  (doseq [{:keys [case input expect]} (fixture "disconnect")]
    (testing case
      (in-fresh-store world
        (let [refs (atom {})]
          (is (= expect (mapv #(lifecycle-step refs %) (:steps input)))))))))

;; Shared subjects and partial grants

(deftest narrower-second-consent-keeps-the-first-members-edit
  (let [casey (:account-id (consent! "casey" "sub-shared" :refresh-token "rt-casey-edit"))
        _ (select! "casey" casey [{:google-id "g-family" :name "Family" :access-role "owner" :access "edit"}])
        viki (consent! "viki" "sub-shared" :scopes read-only :refresh-token "rt-viki-read")]
    (is (= {:outcome "linked" :credential "kept" :ceiling "read"} (dissoc viki :account-id)))
    (is (= "rt-casey-edit" (token-of "casey" casey) (token-of "viki" (:account-id viki)))
        "both links use the one credential that covers both")
    (is (= ["edit"] (mapv :access (:calendars (read connections/calendars "casey" casey)))))
    (testing "Viki cannot select edit on a calendar Google lets her own"
      (is (= {:outcome "above_ceiling"}
             (select! "viki" (:account-id viki) [{:google-id "g-family" :name "Family" :access-role "owner" :access "edit"}]))))
    (testing "a rotation serves both links"
      (let [{:keys [connection generation]} (read connections/link-credential "casey" casey)]
        (is (= {:outcome "rotated" :generation (inc generation)}
               (write! {:command :google/credential-rotated :connection connection :generation generation
                        :refresh-token "rt-rotated"})))
        (is (= "rt-rotated" (token-of "casey" casey) (token-of "viki" (:account-id viki))))
        (is (= ["edit"] (mapv :access (:calendars (read connections/calendars "casey" casey)))))))))

(deftest repeat-and-partial-grants-never-lose-a-working-credential
  (let [{:keys [account-id]} (consent! "casey" "sub-1" :refresh-token "rt-1")]
    (testing "repeat consent without a refresh token"
      (is (= {:outcome "reconnected" :credential "kept" :ceiling "edit" :account-id account-id}
             (consent! "casey" "sub-1" :intent "reconnect" :account-id account-id)))
      (is (= "rt-1" (token-of "casey" account-id))))
    (testing "a second add of the same subject"
      (is (= {:outcome "already_linked" :account-id account-id}
             (consent! "casey" "sub-1" :refresh-token "rt-2")))
      (is (= "rt-1" (token-of "casey" account-id))))
    (testing "a grant without Calendar"
      (is (= {:outcome "insufficient_scope"}
             (consent! "casey" "sub-1" :intent "reconnect" :account-id account-id
                       :scopes ["openid" "email" google/scope-list] :refresh-token "rt-3")))
      (is (= "rt-1" (token-of "casey" account-id))))
    (testing "a narrower reconnect narrows only this link"
      (is (= {:outcome "reconnected" :credential "kept" :ceiling "read" :account-id account-id}
             (consent! "casey" "sub-1" :intent "reconnect" :account-id account-id
                       :scopes read-only :refresh-token "rt-4")))
      (is (= "rt-1" (token-of "casey" account-id))))
    (testing "a new subject without a refresh token"
      (is (= {:outcome "no_refresh_token"} (consent! "casey" "sub-2")))
      (is (= [account-id] (mapv :account-id (read connections/member-accounts "casey")))))))

(deftest reconnect-to-another-subject-or-link-changes-nothing
  (let [{:keys [account-id]} (consent! "casey" "sub-1" :refresh-token "rt-1")]
    (is (= {:outcome "wrong_account"}
           (consent! "casey" "sub-2" :intent "reconnect" :account-id account-id :refresh-token "rt-2")))
    (is (= {:outcome "not_found"}
           (consent! "viki" "sub-1" :intent "reconnect" :account-id account-id :refresh-token "rt-3")))
    (is (= "rt-1" (token-of "casey" account-id)))))

;; Calendar IDs and selection

(deftest calendar-ids-stay-bound-to-one-link-and-google-calendar
  (let [casey (:account-id (consent! "casey" "sub-1" :refresh-token "rt-1"))
        viki (:account-id (consent! "viki" "sub-1"))
        family {:google-id "g-family" :name "Family" :access-role "owner" :access "edit"}
        ids (fn [member account-id]
              (:calendar-ids (write! {:command :google/calendar-ids :member member :account-id account-id
                                      :google-ids ["g-family"]})))
        first-id (get (ids "casey" casey) "g-family")]
    (select! "casey" casey [family])
    (select! "casey" casey [])
    (is (= "disabled" (:state (first (read connections/member-accounts "casey")))) "saving none disables Calendar")
    (is (some? (token-of "casey" casey)) "disabling Calendar keeps the Google grant")
    (select! "casey" casey [family])
    (consent! "casey" "sub-1" :intent "reconnect" :account-id casey)
    (is (= first-id (get (ids "casey" casey) "g-family")) "stable across deselection and reconnect")
    (is (= [first-id] (mapv :calendar-id (:selections (read connections/account "casey" casey))))
        "reconnect keeps the selection")
    (is (not= first-id (get (ids "viki" viki) "g-family")) "another link gets its own ID")
    (is (= {:outcome "not_found"}
           (write! {:command :google/calendar-ids :member "viki" :account-id casey :google-ids ["g-family"]})))
    (testing "a calendar ID of another link is unknown here"
      (is (= {:outcome "unknown_calendar"}
             (write! {:command    :google/select :actor "viki@example.test" :member "viki" :account-id viki
                      :revision   (:revision (read connections/account "viki" viki))
                      :discovered [{:calendar-id first-id :name "Family" :access-role "owner"}]
                      :selections [{:calendar-id first-id :access "read"}]}))))
    (testing "a form from before a save is stale"
      (let [{:keys [revision]} (read connections/account "casey" casey)]
        (select! "casey" casey [family])
        (is (= {:outcome "stale_form"}
               (write! {:command    :google/select :actor "casey@example.test" :member "casey" :account-id casey
                        :revision   revision :discovered [] :selections []})))))))

;; Refresh outcomes

(deftest refresh-outcomes-apply-only-to-the-credential-they-used
  (let [casey (:account-id (consent! "casey" "sub-1" :scopes read-only :refresh-token "rt-read"))
        viki (:account-id (consent! "viki" "sub-1"))
        before (read connections/link-credential "casey" casey)]
    (consent! "viki" "sub-1" :intent "reconnect" :account-id viki :refresh-token "rt-edit")
    (is (= "rt-edit" (token-of "casey" casey)) "the broader grant replaced the credential")
    (testing "a refresh that started before the replacement"
      (is (= {:outcome "stale"}
             (write! {:command :google/credential-rotated :connection (:connection before)
                      :generation (:generation before) :refresh-token "rt-read-rotated"})))
      (is (= {:outcome "stale"}
             (write! {:command :google/credential-invalid :connection (:connection before)
                      :generation (:generation before)})))
      (is (= "rt-edit" (token-of "casey" casey))))
    (testing "invalid_grant at the current generation needs every link reconnected"
      (let [{:keys [connection generation]} (read connections/link-credential "viki" viki)]
        (is (= {:outcome "invalidated"}
               (write! {:command :google/credential-invalid :connection connection :generation generation})))
        (is (= ["reconnect_required" "reconnect_required"]
               (mapv #(:state (first (read connections/member-accounts %))) ["casey" "viki"])))
        (is (= {:error "reconnect_required"} (read connections/calendars "casey" casey)))
        (is (nil? (token-of "viki" viki)))))
    (testing "one member's reconnect does not reconnect the other"
      (is (= "replaced" (:credential (consent! "viki" "sub-1" :intent "reconnect" :account-id viki
                                               :refresh-token "rt-new"))))
      (is (= "rt-new" (token-of "viki" viki)))
      (is (nil? (token-of "casey" casey))))))

(deftest a-stale-refresh-never-reaches-a-later-connection-of-the-subject
  (let [casey (:account-id (consent! "casey" "sub-1" :refresh-token "rt-old"))
        old (read connections/link-credential "casey" casey)
        {:keys [retry-ref]} (disconnect! "casey" casey)]
    (finish! "casey" retry-ref "ok")
    (let [again (:account-id (consent! "casey" "sub-1" :refresh-token "rt-new"))]
      (is (not= (:connection old) (:connection (read connections/link-credential "casey" again))))
      (is (= {:outcome "stale"}
             (write! {:command :google/credential-rotated :connection (:connection old)
                      :generation (:generation old) :refresh-token "rt-old-rotated"})))
      (is (= "rt-new" (token-of "casey" again))))))

;; Disconnect and revocation

(deftest pending-revocation-keeps-the-exact-credential-for-its-owner
  (let [casey (:account-id (consent! "casey" "sub-1" :refresh-token "rt-casey"))
        viki (:account-id (consent! "viki" "sub-1"))]
    (is (= {:outcome "kept_for_others"} (disconnect! "casey" casey)))
    (is (= "rt-casey" (token-of "viki" viki)) "the other member's link keeps working")
    (let [{:keys [outcome retry-ref]} (disconnect! "viki" viki)]
      (is (= "revoking" outcome))
      (is (google/id? "rvk_" retry-ref))
      (is (= [] (read connections/member-accounts "viki")) "the link is gone at once")
      (dotimes [_ 3]
        (is (= {:outcome "revocation_pending"} (finish! "viki" retry-ref "transient")))
        (is (= {:refresh-token "rt-casey"} (read connections/revocation-credential "viki" retry-ref))))
      (is (= [{:retry-ref retry-ref :label nil :attempts 3}]
             (mapv #(dissoc % :created) (read connections/pending-revocations "viki"))))
      (testing "only the owner sees or finishes the record"
        (is (nil? (read connections/revocation-credential "casey" retry-ref)))
        (is (= [] (read connections/pending-revocations "casey")))
        (is (= {:outcome "not_found"} (finish! "casey" retry-ref "ok"))))
      (testing "consent waits for the revocation, for every member"
        (is (= {:outcome "revocation_pending"} (consent! "casey" "sub-1" :refresh-token "rt-later")))
        (is (= {:outcome "revocation_pending"} (consent! "viki" "sub-1" :refresh-token "rt-later"))))
      (is (= {:outcome "revoked"} (finish! "viki" retry-ref "invalid_grant")))
      (is (= {:outcome "not_found"} (finish! "viki" retry-ref "ok")) "a finished record answers like an unknown one")
      (is (= "linked" (:outcome (consent! "casey" "sub-1" :refresh-token "rt-later")))))))

(deftest disconnect-needs-the-members-own-confirmed-link
  (let [casey (:account-id (consent! "casey" "sub-1" :refresh-token "rt-1"))]
    (is (= {:outcome "not_found"} (disconnect! "viki" casey)))
    (is (= {:outcome "confirmation_required"}
           (write! {:command :google/disconnect :actor "casey@example.test" :member "casey"
                    :account-id casey :confirm "acct_otheraaaaaaaaaaaaaaaaaaaaa"})))
    (is (= "rt-1" (token-of "casey" casey)))))

;; Races

(defn- concurrently
  "Submits `cmds` from one thread each, released together, and returns
  their results in order."
  [cmds]
  (let [start (CountDownLatch. 1)
        futures (mapv (fn [cmd] (future (.await start) (deref (store/submit! *store* cmd) 10000 ::timeout)))
                      cmds)]
    (.countDown start)
    (mapv (fn [f] (let [{:keys [result error]} @f]
                    (or result (throw error))))
          futures)))

(defn- subject-state [subject]
  (let [count-of (fn [db sql] (:n (first (sq/query db [sql subject]))))]
    (store/read *store*
                (fn [db]
                  {:connections (count-of db "select count(*) as n from google_connection where subject = ?")
                   :links       (count-of db "select count(*) as n from google_link l
                                              join google_connection c on c.id = l.connection where c.subject = ?")
                   :pending     (count-of db "select count(*) as n from google_revocation where subject = ?")}))))

(deftest concurrent-consents-make-one-connection-and-one-link-per-member
  (let [results (concurrently (for [i (range 12)]
                                (consent-cmd (["casey" "viki" "anna"] (mod i 3)) "sub-race" (str "rt-" i))))]
    (is (= {"linked" 3 "already_linked" 9} (frequencies (map :outcome results))))
    (is (= {:connections 1 :links 3 :pending 0} (subject-state "sub-race")))))

(deftest last-link-disconnects-race-new-consent
  (doseq [i (range 30)
          :let [subject (str "sub-" i)
                casey (:account-id (consent! "casey" subject :refresh-token "rt-1"))
                viki (:account-id (consent! "viki" subject))
                [c v a] (concurrently [{:command :google/disconnect :actor "c" :member "casey" :account-id casey :confirm casey}
                                       {:command :google/disconnect :actor "v" :member "viki" :account-id viki :confirm viki}
                                       (consent-cmd "anna" subject "rt-anna")])
                state (subject-state subject)]]
    (testing (str "round " i)
      (if (= "linked" (:outcome a))
        (do (is (= {:connections 1 :links 1 :pending 0} state))
            (is (= #{"kept_for_others"} (set (map :outcome [c v])))))
        (do (is (= "revocation_pending" (:outcome a)))
            (is (= {:connections 0 :links 0 :pending 1} state))
            (is (= #{"kept_for_others" "revoking"} (set (map :outcome [c v])))))))))

;; Secrets

(def ^:private secrets
  ["rt-secret-casey" "rt-secret-viki" "rt-secret-rotated" "at-secret-access" "sub-secret-subject"
   "google-secret-calendar" "Secret Calendar Name"])

(defn- leaks [x]
  (let [s (pr-str x)]
    (filterv #(str/includes? s %) secrets)))

(defn- file-text [path]
  (String. ^bytes (fs/read-all-bytes path) "ISO-8859-1"))

(deftest tokens-subjects-and-calendar-details-stay-out-of-audit-results-and-errors
  (let [results (atom [])
        exec! (fn [cmd] (let [r (write! (assoc cmd :access-token "at-secret-access"))] (swap! results conj r) r))
        casey (:account-id (exec! (consent-cmd "casey" "sub-secret-subject" "rt-secret-casey")))
        viki (:account-id (exec! (consent-cmd "viki" "sub-secret-subject" "rt-secret-viki")))
        cal (get-in (write! {:command :google/calendar-ids :member "casey" :account-id casey
                             :google-ids ["google-secret-calendar"]})
                    [:calendar-ids "google-secret-calendar"])
        {:keys [connection generation]} (read connections/link-credential "casey" casey)]
    (exec! {:command    :google/select :actor "casey@example.test" :member "casey" :account-id casey
            :revision   (:revision (read connections/account "casey" casey))
            :discovered [{:calendar-id cal :name "Secret Calendar Name" :access-role "owner"}]
            :selections [{:calendar-id cal :access "edit"}]})
    (exec! {:command :google/credential-rotated :connection connection :generation generation
            :refresh-token "rt-secret-rotated"})
    (exec! {:command :google/disconnect :actor "casey@example.test" :member "casey" :account-id casey :confirm casey})
    (let [{:keys [retry-ref]} (exec! {:command :google/disconnect :actor "viki@example.test" :member "viki"
                                      :account-id viki :confirm viki})]
      (exec! {:command :google/revocation-finished :actor "viki@example.test" :member "viki"
              :retry-ref retry-ref :upstream "transient"})
      (exec! {:command :google/revocation-finished :actor "viki@example.test" :member "viki"
              :retry-ref retry-ref :upstream "ok"}))
    (let [refusals (for [cmd [(assoc (consent-cmd "casey" "sub-secret-subject" "rt-secret-casey") :intent "bogus")
                              {:command :google/credential-rotated :connection 1 :generation 1 :refresh-token 42}
                              {:command :google/revocation-finished :member "viki" :retry-ref "rt-secret-viki"
                               :upstream "maybe"}]]
                     (try (write! cmd) nil (catch Exception e [(ex-message e) (ex-data e)])))]
      (is (= [] (leaks @results)) "command results")
      (is (= [] (leaks @*audits*)) "printed audit rows")
      (is (= [] (leaks (read store/audit {:kind "account"} 100))) "stored audit rows")
      (is (every? some? refusals))
      (is (= [] (leaks refusals)) "refusals"))
    (testing "the database file holds no access token and no revoked refresh token"
      (let [db (sq/open (:path *store*))]
        (sq/query db "pragma wal_checkpoint(truncate)")
        (sq/close! db))
      (let [text (str/join (for [f [(:path *store*) (str (:path *store*) "-wal")]
                                 :when (fs/exists? f)]
                             (file-text f)))]
        (is (= [] (filterv #(str/includes? text %)
                           ["at-secret-access" "rt-secret-casey" "rt-secret-viki" "rt-secret-rotated"])))))))
