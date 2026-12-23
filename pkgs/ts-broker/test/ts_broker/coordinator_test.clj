(ns ts-broker.coordinator-test
  (:refer-clojure :exclude [read])
  (:require
   [babashka.fs :as fs]
   [babashka.sqlite :as sq]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [ts-broker.connections :as connections]
   [ts-broker.contract-world :as world]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.domain :as domain]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.google :as google]
   [ts-broker.oauth :as oauth]
   [ts-broker.store :as store])
  (:import
   [java.io StringWriter]
   [java.net URI URLDecoder]
   [java.time Duration Instant]
   [java.util.concurrent CountDownLatch LinkedBlockingQueue TimeUnit]))

(def ^:dynamic *google* nil)
(def ^:dynamic *store* nil)
(def ^:dynamic *coord* nil)
(def ^:dynamic *audits* nil)
(def ^:dynamic *offset* nil)

(defn- with-system
  "Runs `f` with fake Google, a store seeded with `w` and an enabled
  coordinator, on a clock that tests move with [[advance!]]."
  ([f] (with-system {} f))
  ([w f]
   (let [offset (atom Duration/ZERO)
         clock #(.plus (Instant/now) ^Duration @offset)
         dir (fs/create-temp-dir {:prefix "ts-broker-coordinator"})
         path (str (fs/path dir "broker.db"))
         audits (atom [])
         google (fake-google/start! :clock clock)
         st (store/start! path {:audit-out #(swap! audits conj %) :clock clock})]
     (try
       (world/seed! path w)
       (binding [*google* google
                 *store*  st
                 *audits* audits
                 *offset* offset
                 *coord*  (coordinator/coordinator st (fake-google/client google) {:consent? true :clock clock})]
         (f))
       (finally
         (store/stop! st)
         (fake-google/stop! google)
         (fs/delete-tree dir))))))

(use-fixtures :each with-system)

(defn- advance! [^Duration d]
  (swap! *offset* #(.plus ^Duration % d)))

(defn- now []
  ((:clock *coord*)))

(defn- read [f & args]
  (store/read *store* #(apply f % args)))

(defn- actor [member]
  (str member "@example.test"))

(defn- start! [member & {:keys [intent account-id return] :or {intent "add"}}]
  (coordinator/start-consent! *coord* {:member member :intent intent :account-id account-id :return return}))

(defn- finish! [member cookie params]
  (coordinator/finish-consent! *coord* {:member member :actor (actor member) :cookie cookie :params params}))

(defn- connect!
  "Runs consent for `member` as Google `subject` from start to callback
  and returns the callback's answer. Options go to
  [[fake-google/consent!]], with `:intent` and `:account-id` for the
  start."
  [member subject & {:keys [intent account-id] :as opts}]
  (let [{:keys [location cookie]} (start! member :intent (or intent "add") :account-id account-id)]
    (finish! member cookie (apply fake-google/consent! *google* location subject (mapcat identity opts)))))

(defn- access! [member account-id & {:keys [within] :or {within (Duration/ofSeconds 2)}}]
  (coordinator/access-token! *coord* {:member member :account-id account-id :deadline (.plus ^Instant (now) ^Duration within)}))

(defn- disconnect! [member account-id]
  (coordinator/disconnect! *coord* {:actor (actor member) :member member :account-id account-id :confirm account-id}))

(defn- latch []
  (CountDownLatch. 1))

(defn- await! [^CountDownLatch l]
  (.await l 10 TimeUnit/SECONDS))

(defn- leaks [secrets x]
  (let [s (pr-str x)]
    (filterv #(str/includes? s %) secrets)))

(defn- eventually
  "Returns the first truthy value of `f` within two seconds, or nil."
  [f]
  (loop [n 100]
    (or (f) (when (pos? n) (Thread/sleep 20) (recur (dec n))))))

(defn- millis-since [start]
  (/ (- (System/nanoTime) start) 1e6))

(defn- hold-readers!
  "Takes every reader connection of the store and returns the function
  that gives them back."
  []
  (let [n (:readers *store*)
        taken (CountDownLatch. n)
        release (latch)
        holders (doall (repeatedly n #(future (store/read *store* (fn [_] (.countDown taken) (await! release))))))]
    (await! taken)
    #(do (.countDown release) (run! deref holders))))

(defmethod store/command ::hold [_ {:keys [^CountDownLatch entered release]}]
  (.countDown entered)
  (await! release)
  {:outcome "held"})

(defn- hold-writer!
  "Occupies the store writer and returns the function that frees it and
  waits for every command queued meanwhile."
  []
  (let [entered (latch)
        release (latch)
        held (store/submit! *store* {:command ::hold :entered entered :release release})]
    (await! entered)
    #(do (.countDown release)
         (deref held)
         (store/write! *store* {:command ::hold :entered (latch) :release (doto (latch) .countDown)}))))

(defn- refuse-links!
  "Makes every new member link fail in the store, as a failed write would."
  []
  (let [db (sq/open (:path *store*))]
    (sq/execute! db "create trigger refuse_links before insert on google_link begin select raise(abort, 'refused'); end")
    (sq/close! db)))

;; The authorization request

(defn- query [url]
  (let [uri (URI. url)]
    {:endpoint (str (.getScheme uri) "://" (.getHost uri) (.getPath uri))
     :params   (into {} (for [pair (str/split (.getRawQuery uri) #"&")
                              :let [[k v] (str/split pair #"=" 2)]]
                          [k (URLDecoder/decode v "UTF-8")]))}))

(deftest authorization-urls-follow-the-request-fixtures
  (let [own (:account-id (connect! "casey" "sub-1"))]
    (doseq [{:keys [case kind input]} (world/fixture "oauth-request")
            :when (= "accept" kind)
            :let [{:keys [intent url]} input
                  expected (query url)
                  {:keys [location cookie]} (start! "casey" :intent intent :account-id (when (= "reconnect" intent) own))
                  actual (query location)
                  random ["state" "nonce" "code_challenge"]]]
      (testing case
        (is (= (:endpoint expected) (:endpoint actual)))
        (is (= (apply dissoc (:params expected) random) (apply dissoc (:params actual) random)))
        (is (every? oauth/random-token? (map (:params actual) random)))
        (is (= 4 (count (distinct (conj (map (:params actual) random) cookie))))
            "state, nonce, challenge and cookie differ")))))

;; The callback, against the frozen cases

(defn- subject-row [subject]
  (read #(first (sq/query % ["select id, generation from google_connection where subject = ?" subject]))))

(defn- member-links [member]
  (read #(into {} (map (juxt :account_id :revision))
               (sq/query % ["select account_id, revision from google_link where member = ?" member]))))

(defn- credential-change [before after outcome]
  (cond
    (nil? before) (if after "created" "none")
    (not= (:generation before) (:generation after)) "replaced"
    (#{"linked" "reconnected"} outcome) "kept"
    :else "none"))

(defn- link-change [before after]
  (cond
    (seq (remove before (keys after))) "created"
    (not= before after) "updated"
    :else "none"))

(defn- fixture-claims
  "Returns ID token claims that break the flow's checks as the fixture
  case's claims break the fixture's flow."
  [{:keys [clientId flows exchange] fixture-now :now}]
  (when-let [{:keys [iss aud exp nonce sub]} (:idToken exchange)]
    (cond-> {:iss iss :sub sub}
      (not= aud clientId) (assoc :aud "client-2.apps.googleusercontent.com")
      (<= exp (.getEpochSecond (Instant/parse fixture-now))) (assoc :exp (- (.getEpochSecond ^Instant (now)) 60))
      (not= nonce (:nonce (first flows))) (assoc :nonce "f0reign-f0reign-f0reign-f0reign-f0reign-f0r"))))

(defn- run-callback-case
  "Runs one `oauth-callback` case: starts the case's flow as its member,
  lets fake Google answer as the case says, and finishes it as the case's
  caller. Returns what the case's `expect` describes."
  [{:keys [login cookie params flows exchange] fixture-now :now :as input}]
  (let [flow (first flows)
        owner (:member flow)
        caller (world/member-of login)
        started (start! owner :intent (:intent flow) :account-id (:accountId flow) :return (:returnVariant flow))]
    (if (:error started)
      {:outcome (:error started) :started false}
      (let [code (when (:code params)
                   (fake-google/consent! *google* (:location started) (get-in exchange [:idToken :sub])
                                         :scopes (:scopes exchange)
                                         :refresh-token? (:refreshToken exchange)
                                         :claims (fixture-claims input)
                                         :error (:error exchange)))
            state (if (= (:state params) (:state flow)) (get (:params (query (:location started))) "state") (:state params))
            callback (cond-> {"state" state}
                       code (assoc "code" (code "code"))
                       (:error params) (assoc "error" (:error params)))
            presented (if (= cookie (:binding flow)) (:cookie started) (oauth/random-token))
            subject (get-in exchange [:idToken :sub])]
        (when (:used flow)
          (finish! owner (:cookie started) callback))
        (when (.isBefore (Instant/parse (:expiresAt flow)) (.plusSeconds (Instant/parse fixture-now) 1))
          (advance! (Duration/ofMinutes 11)))
        (let [conn-before (subject-row subject)
              links-before (member-links caller)
              answer (finish! caller presented callback)
              result {:outcome    (:outcome answer)
                      :credential (credential-change conn-before (subject-row subject) (:outcome answer))
                      :link       (link-change links-before (member-links caller))
                      :ceiling    (some->> (:account-id answer) (read connections/account caller) :ceiling)
                      :redirect   (:redirect answer)
                      :account-id (:account-id answer)}]
          (assoc result :consumed (= "flow_used" (:outcome (finish! owner (:cookie started) callback)))))))))

(deftest callbacks-follow-the-callback-fixtures
  (doseq [{:keys [case input expect]} (world/fixture "oauth-callback")]
    (testing case
      (with-system (world/callback-world input)
        (fn []
          (let [{:keys [started account-id] :as result} (run-callback-case input)
                expect (cond-> expect
                         account-id (update :redirect str/replace "{new}" account-id))]
            (if (false? started)
              (is (= "not_found" (:outcome expect) (:outcome result))
                  "a reconnect of another member's link stops at the start")
              (is (= (cond-> expect (:used (first (:flows input))) (dissoc :consumed))
                     (cond-> (select-keys result (keys expect))
                       (:used (first (:flows input))) (dissoc :consumed)))))))))))

;; Flows

(deftest consent-is-off-unless-enabled
  (let [off (coordinator/coordinator *store* (fake-google/client *google*) {})]
    (is (= {:error "consent_disabled"}
           (coordinator/start-consent! off {:member "casey" :intent "add"})))
    (is (= "flow_unknown"
           (:outcome (coordinator/finish-consent! off {:member "casey" :actor "casey@example.test" :cookie "c"
                                                       :params {"state" (oauth/random-token) "code" "c"}}))))
    (is (= [] (fake-google/calls *google* :exchange)))))

(deftest a-flow-is-bound-to-its-pkce-verifier
  (let [a (start! "casey")
        b (start! "casey")
        code (get (fake-google/consent! *google* (:location a) "sub-1") "code")
        state-b (get (:params (query (:location b))) "state")]
    (is (= "exchange_failed" (:outcome (finish! "casey" (:cookie b) {"state" state-b "code" code})))
        "a code granted to one flow does not finish another")
    (is (= {} (member-links "casey")))))

(deftest an-id-token-needs-googles-signature
  (let [{:keys [location cookie]} (start! "casey")
        q (:params (query location))
        code "code-forged"
        forger (.generateKeyPair (doto (java.security.KeyPairGenerator/getInstance "RSA") (.initialize 2048)))
        epoch (.getEpochSecond ^Instant (now))]
    (fake-google/register-code! *google* code
                                {:challenge (q "code_challenge") :subject "sub-1" :scopes oauth/scopes
                                 :refresh-token? true :sign-with forger
                                 :claims {:iss "https://accounts.google.com" :aud fake-google/client-id :sub "sub-1"
                                          :iat epoch :exp (+ epoch 3600) :nonce (q "nonce")}})
    (is (= "identity_invalid" (:outcome (finish! "casey" cookie {"state" (q "state") "code" code}))))
    (is (= {} (member-links "casey")))))

(deftest open-flows-are-bounded-and-expire
  (dotimes [_ 8] (is (:location (start! "viki"))))
  (is (= {:error "busy"} (start! "viki")))
  (is (:location (start! "casey")) "another member is not affected")
  (advance! (Duration/ofMinutes 11))
  (is (:location (start! "viki")))
  (testing "a reconnect names the member's own link"
    (let [casey (:account-id (connect! "casey" "sub-1"))]
      (is (= {:error "not_found"} (start! "viki" :intent "reconnect" :account-id casey)))
      (is (= {:error "malformed"} (start! "viki" :intent "add" :account-id casey)))
      (is (= {:error "malformed"} (start! "viki" :return "https://example.test"))))))

(deftest a-link-removed-during-reconnect-is-not-found
  (let [casey (:account-id (connect! "casey" "sub-1"))
        viki (:account-id (connect! "viki" "sub-1"))
        {:keys [location cookie]} (start! "casey" :intent "reconnect" :account-id casey)]
    (is (= {:outcome "kept_for_others"} (disconnect! "casey" casey)))
    (is (= "not_found" (:outcome (finish! "casey" cookie (fake-google/consent! *google* location "sub-1")))))
    (is (some? (:bearer (access! "viki" viki))))))

;; Access tokens

(deftest one-refresh-serves-concurrent-callers
  (let [account (:account-id (connect! "casey" "sub-1"))
        release (latch)
        _ (fake-google/script! *google* :refresh (fn [_] (await! release) :ok))
        callers (doall (repeatedly 6 #(future (access! "casey" account))))]
    (Thread/sleep 200)
    (.countDown release)
    (let [answers (mapv deref callers)]
      (is (= 1 (count (fake-google/calls *google* :refresh))))
      (is (= 1 (count (distinct (map (comp oauth/reveal :bearer) answers))))))
    (testing "the cache serves until a minute before expiry"
      (access! "casey" account)
      (is (= 1 (count (fake-google/calls *google* :refresh))))
      (advance! (Duration/ofMinutes 59))
      (access! "casey" account)
      (is (= 2 (count (fake-google/calls *google* :refresh)))))))

(deftest internal-token-acquisition-carries-credential-binding-without-exposing-it-publicly
  (let [account (:account-id (connect! "casey" "sub-1"))
        acquire! #(coordinator/acquire-access-token! *coord*
                                                     {:member     "casey"
                                                      :account-id account
                                                      :deadline   (.plus ^Instant (now) (Duration/ofSeconds 2))})
        gen-1 (read connections/link-generation "casey" account)
        refreshed (acquire!)
        cached (acquire!)
        public-ans (access! "casey" account)]
    (is (= gen-1 (select-keys refreshed [:connection :generation])))
    (is (= #{:bearer :expires-at :connection :generation} (set (keys refreshed))))
    (is (= gen-1 (select-keys cached [:connection :generation])))
    (is (= #{:bearer :expires-at} (set (keys public-ans))) "public access-token! omits internal binding keys")
    (is (= 1 (count (fake-google/calls *google* :refresh))))
    (advance! (Duration/ofHours 1))
    (fake-google/script! *google* :refresh (constantly :rotate))
    (let [rotated (acquire!)
          gen-2 (read connections/link-generation "casey" account)
          cached-after-rotate (acquire!)]
      (is (= (update gen-1 :generation inc) gen-2))
      (is (= gen-2 (select-keys rotated [:connection :generation])))
      (is (= gen-2 (select-keys cached-after-rotate [:connection :generation])))
      (is (= 2 (count (fake-google/calls *google* :refresh)))))))

(deftest shared-subject-links-join-one-rotating-refresh
  (let [err-log (StringWriter.)
        out-log (StringWriter.)
        [casey viki casey-initial-refresh before-cred before-gen]
        (binding [*err* err-log *out* out-log]
          (let [casey (:account-id (connect! "casey" "sub-1"))
                casey-initial-refresh (:refresh-token (read connections/link-credential "casey" casey))
                viki (:account-id (connect! "viki" "sub-1"))]
            [casey
             viki
             casey-initial-refresh
             (read connections/link-credential "casey" casey)
             (read connections/link-generation "casey" casey)]))
        before-refreshes (into #{} (filter #(str/starts-with? % "fake-refresh")) (fake-google/tokens *google*))
        k [(:connection before-cred) (:generation before-cred)]
        at-google (latch)
        both-joined (latch)
        release (latch)
        acquire! (fn [member account-id]
                   (coordinator/acquire-access-token!
                    *coord*
                    {:member     member
                     :account-id account-id
                     :deadline   (.plus ^Instant (now) (Duration/ofSeconds 5))}))]
    (is (true? (not= casey viki)) "distinct account IDs for casey and viki")
    (is (true? (= before-gen (read connections/link-generation "viki" viki)))
        "both links share one connection and generation before refresh")
    (add-watch (:refreshes *coord*) ::both-joined
               (fn [_ _ _ state]
                 (when (= 2 (count (get-in state [k :deadlines])))
                   (.countDown both-joined))))
    (fake-google/script! *google* :refresh
                         (fn [_]
                           (.countDown at-google)
                           (await! release)
                           :replace))
    (let [{:keys [reached-google? joined? held-state casey-ans viki-ans
                  casey-cached viki-cached casey-public viki-public]}
          (try
            (binding [*err* err-log *out* out-log]
              (let [casey-call (future (acquire! "casey" casey))
                    reached-google? (await! at-google)
                    viki-call (future (acquire! "viki" viki))
                    joined? (await! both-joined)
                    held-state {:upstream-calls  (count (fake-google/calls *google* :refresh))
                                :waiting-callers (count (get-in @(:refreshes *coord*) [k :deadlines]))}]
                (.countDown release)
                {:reached-google? reached-google?
                 :joined?         joined?
                 :held-state      held-state
                 :casey-ans       (deref casey-call 5000 ::hung)
                 :viki-ans        (deref viki-call 5000 ::hung)
                 :casey-cached    (acquire! "casey" casey)
                 :viki-cached     (acquire! "viki" viki)
                 :casey-public    (access! "casey" casey)
                 :viki-public     (access! "viki" viki)}))
            (finally
              (.countDown release)
              (remove-watch (:refreshes *coord*) ::both-joined)))
          expected-gen (update before-gen :generation inc)
          after-casey-cred (read connections/link-credential "casey" casey)
          after-viki-cred (read connections/link-credential "viki" viki)
          minted-refreshes (vec (remove before-refreshes
                                        (filter #(str/starts-with? % "fake-refresh")
                                                (fake-google/tokens *google*))))
          replacement (first minted-refreshes)
          refresh-calls (fake-google/calls *google* :refresh)
          db-audits (read store/audit {} 200)
          rotation-rows (filterv #(= "credential-rotated" (get-in % [:detail :action])) db-audits)
          answers [casey-ans viki-ans casey-cached viki-cached casey-public viki-public]
          revealed-bearers (mapv #(some-> (:bearer %) oauth/reveal) answers)
          expected-bearer (first revealed-bearers)]
      (is (true? reached-google?) "first caller reached fake Google")
      (is (true? joined?) "second member link joined the in-flight refresh")
      (is (= {:upstream-calls 1 :waiting-callers 2} held-state))
      (is (true? (= expected-gen
                    (read connections/link-generation "casey" casey)
                    (read connections/link-generation "viki" viki)))
          "both links advance to the rotated generation")
      (is (= 1 (count minted-refreshes)) "fake Google minted one replacement refresh token")
      (is (true? (and (string? replacement) (not (str/blank? replacement))))
          "replacement refresh token is non-blank")
      (is (true? (not= (:refresh-token before-cred) replacement))
          "replacement refresh token differs from predecessor")
      (is (true? (= replacement (:refresh-token after-casey-cred) (:refresh-token after-viki-cred)))
          "both links store the exact replacement credential minted during :replace")
      (is (true? (fake-google/revoked? *google* (:refresh-token before-cred)))
          "predecessor refresh token is retired")
      (is (true? (and (string? replacement) (not (fake-google/revoked? *google* replacement))))
          "replacement refresh token remains active")
      (is (true? (instance? Instant (:expires-at casey-ans)))
          "acquire answer carries an Instant expiry")
      (is (true? (= (assoc expected-gen :expires-at (:expires-at casey-ans))
                    (dissoc casey-ans :bearer)
                    (dissoc viki-ans :bearer)
                    (dissoc casey-cached :bearer)
                    (dissoc viki-cached :bearer)))
          "internal acquire answers carry expected binding and expiry without extra keys")
      (is (true? (= {:expires-at (:expires-at casey-ans)}
                    (dissoc casey-public :bearer)
                    (dissoc viki-public :bearer)))
          "public access-token answers carry only bearer and expiry")
      (is (true? (every? oauth/secret? (map :bearer answers)))
          "every answer wraps its bearer in an opaque secret")
      (is (true? (and (string? expected-bearer) (not (str/blank? expected-bearer))))
          "revealed bearer is non-blank")
      (is (true? (every? #(= expected-bearer %) revealed-bearers))
          "all joined callers and cache hits received the same bearer")
      (is (= 1 (count refresh-calls))
          "both joined callers and subsequent cache hits used one upstream refresh")
      (is (true? (= [(:refresh-token before-cred)] (mapv :token refresh-calls)))
          "the single upstream refresh presented the predecessor credential")
      (is (true? (= [{:kind       "account"
                      :identity   nil
                      :actor      nil
                      :credential nil
                      :detail     {:action "credential-rotated" :accountIds (vec (sort [casey viki]))}}]
                    (mapv #(select-keys % [:kind :identity :actor :credential :detail]) rotation-rows)))
          "committed store audit records one credential-rotated row for both links")
      (let [secrets (into [fake-google/client-secret] (fake-google/tokens *google*))
            persisted-refreshes #{casey-initial-refresh (:refresh-token before-cred) replacement}
            wal-forbidden (vec (remove persisted-refreshes secrets))
            db-forbidden (vec (remove #{replacement} secrets))
            wal-path (str (:path *store*) "-wal")
            live-wal-bytes (when (fs/exists? wal-path)
                             (fs/read-all-bytes wal-path))
            live-wal-text (if live-wal-bytes
                            (String. ^bytes live-wal-bytes "ISO-8859-1")
                            "")
            ckpt (let [db (sq/open (:path *store*))]
                   (try
                     (sq/query db "pragma wal_checkpoint(truncate)")
                     (finally
                       (sq/close! db))))
            db-text (str (String. ^bytes (fs/read-all-bytes (:path *store*)) "ISO-8859-1")
                         (when (fs/exists? wal-path)
                           (String. ^bytes (fs/read-all-bytes wal-path) "ISO-8859-1")))]
        (is (pos? (count (leaks secrets revealed-bearers)))
            "positive control: revealed bearers match the secret scan")
        (is (= {:err 0 :out 0 :answers 0 :audits 0 :db-audits 0 :coord 0}
               {:err       (count (leaks secrets (str err-log)))
                :out       (count (leaks secrets (str out-log)))
                :answers   (count (leaks secrets answers))
                :audits    (count (leaks secrets @*audits*))
                :db-audits (count (leaks secrets db-audits))
                :coord     (count (leaks secrets *coord*))}))
        (is (true? (and (some? live-wal-bytes) (pos? (alength ^bytes live-wal-bytes))))
            "live WAL exists and is non-empty before truncation")
        (is (= {:client-secret true
                :auth-code     true
                :access-token  true}
               {:client-secret (boolean (some #{fake-google/client-secret} wal-forbidden))
                :auth-code     (boolean (some #(str/starts-with? % "fake-code") wal-forbidden))
                :access-token  (boolean (some #(str/starts-with? % "fake-access") wal-forbidden))})
            "live WAL scan covers client secret, authorization codes and access tokens")
        (is (true? (and (string? replacement) (str/includes? live-wal-text replacement)))
            "positive control: live WAL scan detects the persisted replacement credential before truncation")
        (is (zero? (count (filter #(str/includes? live-wal-text %) wal-forbidden)))
            "live WAL before truncation holds no client secret, authorization code, access token or unpersisted refresh token")
        (is (= 0 (:busy (first ckpt))) "WAL checkpoint completed without busy readers")
        (is (= {:client-secret        true
                :auth-code            true
                :access-token         true
                :retired-refresh      true
                :superseded-refreshes true}
               {:client-secret        (boolean (some #{fake-google/client-secret} db-forbidden))
                :auth-code            (boolean (some #(str/starts-with? % "fake-code") db-forbidden))
                :access-token         (boolean (some #(str/starts-with? % "fake-access") db-forbidden))
                :retired-refresh      (boolean (some #{(:refresh-token before-cred)} db-forbidden))
                :superseded-refreshes (<= 2 (count (filter #(str/starts-with? % "fake-refresh") db-forbidden)))})
            "checkpointed database scan covers client secret, authorization codes, access tokens and superseded refresh tokens")
        (is (true? (and (string? replacement) (str/includes? db-text replacement)))
            "positive control: checkpointed database scan detects the persisted replacement credential")
        (is (zero? (count (filter #(str/includes? db-text %) db-forbidden)))
            "checkpointed database holds no client secret, authorization code, access token or superseded refresh token")))))

(deftest a-caller-waits-only-until-its-deadline
  (let [account (:account-id (connect! "casey" "sub-1"))
        release (latch)
        _ (fake-google/script! *google* :refresh (fn [_] (await! release) :ok))
        started (System/nanoTime)
        answer (access! "casey" account :within (Duration/ofMillis 300))
        waited (/ (- (System/nanoTime) started) 1e6)]
    (is (= {:error "timeout"} answer))
    (is (< waited 1000) "the caller returns at its deadline")
    (.countDown release)
    (Thread/sleep 300)
    (is (some? (:bearer (access! "casey" account))) "the late refresh still fills the cache")
    (is (= 1 (count (fake-google/calls *google* :refresh))))
    (is (= {:error "timeout"} (access! "casey" account :within Duration/ZERO)) "a passed deadline never waits")))

(deftest refresh-outcomes-reach-the-store
  (let [casey (:account-id (connect! "casey" "sub-1"))
        viki (:account-id (connect! "viki" "sub-1"))
        before (read connections/link-credential "casey" casey)]
    (testing "a rotated refresh token replaces the stored one for both links"
      (fake-google/script! *google* :refresh (constantly :rotate))
      (is (some? (:bearer (access! "casey" casey))))
      (let [after (read connections/link-credential "viki" viki)]
        (is (= (inc (:generation before)) (:generation after)))
        (is (not= (:refresh-token before) (:refresh-token after)))
        (is (some? (:bearer (access! "viki" viki))) "the cached token serves the other link")))
    (testing "a failure at Google changes nothing stored"
      (advance! (Duration/ofHours 1))
      (fake-google/script! *google* :refresh (constantly :error))
      (is (= {:error "unavailable"} (access! "casey" casey)))
      (is (some? (read connections/link-credential "casey" casey))))
    (testing "invalid_grant needs every link of the subject reconnected"
      (fake-google/script! *google* :refresh (constantly :invalid-grant))
      (is (= {:error "reconnect_required"} (access! "casey" casey)))
      (is (= ["reconnect_required"] (mapv :state (read connections/member-accounts "viki"))))
      (is (= {:error "reconnect_required"} (access! "viki" viki))))))

(deftest a-stale-refresh-neither-serves-nor-breaks-the-new-credential
  (let [casey (:account-id (connect! "casey" "sub-1" :scopes ["openid" google/scope-list google/scope-events-read]))
        old (read connections/link-credential "casey" casey)
        release (hold-writer!)]
    (fake-google/script! *google* :refresh #(if (= % (:refresh-token old)) :invalid-grant :ok))
    (let [consent (future (connect! "viki" "sub-1"))
          _ (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))) "the consent holds the subject")
          pending (future (access! "casey" casey :within (Duration/ofSeconds 5)))]
      (is (eventually #(seq @(:refreshes *coord*))) "the refresh read the old credential and waits")
      (release)
      (is (= "linked" (:outcome @consent)) "a broader grant replaces the credential")
      (is (= {:error "stale"} @pending)))
    (is (= [(:refresh-token old)] (mapv :token (fake-google/calls *google* :refresh))))
    (is (some? (read connections/link-credential "casey" casey)) "the old grant's failure is ignored")
    (is (= (inc (:generation old)) (:generation (read connections/link-credential "casey" casey))))
    (is (some? (:bearer (access! "casey" casey))) "the new credential serves")))

(defn- settle!
  "Gives background work that should do nothing time to do something."
  []
  (Thread/sleep 500))

(defn- consent-holding-the-subject!
  "Starts viki's consent of `sub-1` behind a held store writer, so it holds
  the subject's lock. Returns `[consent release]`."
  []
  (let [release (hold-writer!)
        consent (future (connect! "viki" "sub-1"))]
    (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))) "the consent holds the subject")
    [consent release]))

(deftest an-authorization-waits-for-its-subject-only-until-its-deadline
  (let [casey (:account-id (connect! "casey" "sub-1"))
        _ (advance! (Duration/ofHours 1))]
    (testing "a refresh every caller gave up on never reaches Google"
      (let [[consent release] (consent-holding-the-subject!)
            started (System/nanoTime)]
        (is (= {:error "timeout"} (access! "casey" casey :within (Duration/ofMillis 300))))
        (is (< (millis-since started) 1000))
        (release)
        (is (= "linked" (:outcome @consent)))
        (settle!)
        (is (= [] (fake-google/calls *google* :refresh)))))
    (testing "a caller still waiting keeps the shared refresh"
      (let [[consent release] (consent-holding-the-subject!)
            quick (future (access! "casey" casey :within (Duration/ofMillis 300)))
            patient (future (access! "casey" casey :within (Duration/ofSeconds 5)))]
        (is (= {:error "timeout"} (deref quick 2000 ::hung)))
        (release)
        (is (= "already_linked" (:outcome @consent)))
        (is (some? (:bearer (deref patient 5000 ::hung))))
        (is (= 1 (count (fake-google/calls *google* :refresh))))))
    (is (some? (:bearer (access! "casey" casey))))
    (is (= 1 (count (fake-google/calls *google* :refresh))) "the shared refresh filled the cache")))

(defn- waiting-callers []
  (transduce (map (comp count :deadlines)) + (vals @(:refreshes *coord*))))

(deftest a-refresh-reaches-google-only-for-a-caller-within-its-deadline
  (let [casey (:account-id (connect! "casey" "sub-1"))
        _ (connect! "viki" "sub-1")
        _ (advance! (Duration/ofHours 1))]
    (testing "a refresh whose only caller's deadline passed on the clock never reaches Google"
      (let [[consent release] (consent-holding-the-subject!)
            caller (future (access! "casey" casey :within (Duration/ofSeconds 5)))]
        (is (eventually #(= 1 (waiting-callers))) "the refresh waits for the subject")
        (advance! (Duration/ofSeconds 10))
        (release)
        (is (= "already_linked" (:outcome @consent)))
        (is (= {:error "timeout"} (deref caller 2000 ::hung)))
        (settle!)
        (is (= [] (fake-google/calls *google* :refresh)))
        (is (some? (:bearer (access! "casey" casey))) "the next caller of the same credential refreshes")
        (is (= 1 (count (fake-google/calls *google* :refresh))))))
    (advance! (Duration/ofHours 1))
    (testing "a caller still within its deadline keeps one shared refresh"
      (let [[consent release] (consent-holding-the-subject!)
            quick (future (access! "casey" casey :within (Duration/ofSeconds 5)))
            deadline (.plus ^Instant (now) (Duration/ofSeconds 60))
            patient #(future (coordinator/access-token! *coord* {:member "casey" :account-id casey :deadline deadline}))
            patients [(patient) (patient)]]
        (is (eventually #(= 3 (waiting-callers))) "callers with one deadline wait separately")
        (advance! (Duration/ofSeconds 10))
        (release)
        (is (= "already_linked" (:outcome @consent)))
        (is (= {:error "timeout"} (deref quick 2000 ::hung)) "the expired caller gets no token")
        (is (= 1 (count (distinct (map #(some-> (deref % 2000 ::hung) :bearer oauth/reveal) patients)))))
        (is (some? (:bearer @(first patients))))
        (is (= 2 (count (fake-google/calls *google* :refresh))))))))

(deftest a-refresh-at-google-outlives-its-callers-deadlines
  (let [casey (:account-id (connect! "casey" "sub-1"))
        at-google (latch)
        answer (latch)]
    (fake-google/script! *google* :refresh (fn [_] (.countDown at-google) (await! answer) :ok))
    (let [caller (future (access! "casey" casey :within (Duration/ofSeconds 5)))]
      (await! at-google)
      (advance! (Duration/ofSeconds 10))
      (.countDown answer)
      (is (= {:error "timeout"} (deref caller 2000 ::hung))))
    (is (some? (:bearer (access! "casey" casey))))
    (is (= 1 (count (fake-google/calls *google* :refresh))) "the refresh filled the cache")))

(deftest a-read-that-ends-after-the-deadline-starts-no-refresh
  (let [account (:account-id (connect! "casey" "sub-1"))
        _ (advance! (Duration/ofHours 1))
        entered (latch)
        release (latch)
        returned (latch)
        real store/read
        late-read (fn [& args]
                    (.countDown entered)
                    (await! release)
                    (try (apply real args) (finally (.countDown returned))))]
    (with-redefs [store/read late-read]
      (let [started (System/nanoTime)]
        (is (= {:error "timeout"} (access! "casey" account :within (Duration/ofMillis 300))))
        (is (< (millis-since started) 1000)))
      (is (await! entered) "the read began before the deadline")
      (.countDown release)
      (is (await! returned) "the read completes after the deadline")
      (settle!))
    (is (= [] (fake-google/calls *google* :refresh)) "no refresh starts after the deadline")
    (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*))) "no reader leaks")
    (is (some? (:bearer (access! "casey" account))) "the next call refreshes")
    (is (= 1 (count (fake-google/calls *google* :refresh))))))

(deftest a-disconnect-during-a-refresh-hands-out-no-token
  (let [casey (:account-id (connect! "casey" "sub-1"))
        entered (latch)
        release (latch)]
    (fake-google/script! *google* :refresh (fn [_] (.countDown entered) (await! release) :ok))
    (let [pending (future (access! "casey" casey :within (Duration/ofSeconds 5)))]
      (await! entered)
      (let [disconnecting (future (disconnect! "casey" casey))]
        (is (eventually #(seq (read connections/pending-revocations "casey"))))
        (.countDown release)
        (is (= {:outcome "revoked"} (deref disconnecting 5000 ::hung))))
      (is (= {:error "stale"} @pending)))
    (is (= {:error "reconnect_required"} (access! "casey" casey)))))

(deftest a-rotation-that-loses-to-the-last-disconnect-revokes-the-successor
  (let [casey (:account-id (connect! "casey" "sub-1"))
        old (:refresh-token (read connections/link-credential "casey" casey))
        entered (latch)
        release (latch)]
    (fake-google/script! *google* :refresh (fn [_] (.countDown entered) (await! release) :replace))
    (let [pending (future (access! "casey" casey :within (Duration/ofSeconds 5)))]
      (await! entered)
      (let [disconnecting (future (disconnect! "casey" casey))]
        (is (eventually #(seq (read connections/pending-revocations "casey"))) "the disconnect commits first")
        (.countDown release)
        (is (= {:outcome "revoked"} (deref disconnecting 5000 ::hung))))
      (is (= {:error "stale"} (deref pending 5000 ::hung))))
    (let [[successor :as minted] (remove #{old} (filter #(str/starts-with? % "fake-refresh") (fake-google/tokens *google*)))]
      (is (= 1 (count minted)) "Google rotated once and retired the predecessor")
      (is (= [successor] (mapv :token (fake-google/calls *google* :revoke))) "the revocation presents the successor")
      (is (= true (fake-google/revoked? *google* successor))))
    (is (= [] (read connections/pending-revocations "casey")))
    (testing "a later grant of the subject is untouched"
      (let [again (:account-id (connect! "casey" "sub-1"))]
        (is (some? (:bearer (access! "casey" again))))
        (is (= 1 (count (fake-google/calls *google* :revoke))))))))

(defn- rotation-queued-behind-disconnect!
  "Has fake Google rotate casey's only link and retire the predecessor
  while its last disconnect commits, then holds the store writer so the
  rotation's write stays queued past the coordinator's `:write-wait`.
  Returns `{:refreshing :disconnecting :release :successor}`."
  []
  (let [casey (:account-id (connect! "casey" "sub-1"))
        predecessor (:refresh-token (read connections/link-credential "casey" casey))
        at-google (latch)
        answer (latch)]
    (fake-google/script! *google* :refresh (fn [_] (.countDown at-google) (await! answer) :replace))
    (let [refreshing (future (access! "casey" casey :within (Duration/ofSeconds 5)))
          _ (await! at-google)
          disconnecting (future (disconnect! "casey" casey))
          _ (is (eventually #(seq (read connections/pending-revocations "casey"))) "the last disconnect commits")
          release (hold-writer!)]
      (.countDown answer)
      (is (eventually #(pos? (.size ^LinkedBlockingQueue (:queue *store*)))) "the rotation write is queued")
      {:refreshing    refreshing
       :disconnecting disconnecting
       :release       release
       :successor     (first (remove #{predecessor} (filter #(str/starts-with? % "fake-refresh")
                                                            (fake-google/tokens *google*))))})))

(defn- later-grant-untouched! []
  (let [again (:account-id (connect! "casey" "sub-1"))
        revokes (count (fake-google/calls *google* :revoke))]
    (is (some? (:bearer (access! "casey" again))))
    (is (= revokes (count (fake-google/calls *google* :revoke))) "a later grant of the subject is not revoked")))

(defn- coordinator-with [opts]
  (coordinator/coordinator *store* (fake-google/client *google*) (merge {:consent? true :clock (:clock *coord*)} opts)))

(deftest a-rotation-delayed-in-the-writer-is-revoked-once-it-commits
  (binding [*coord* (coordinator-with {:write-wait (Duration/ofMillis 100)})]
    (let [{:keys [refreshing disconnecting release successor]} (rotation-queued-behind-disconnect!)]
      (Thread/sleep 400)
      (is (= [] (fake-google/calls *google* :revoke)) "nothing is presented while the rotation is unknown")
      (release)
      (is (= {:outcome "revoked"} (deref disconnecting 5000 ::hung)))
      (is (= {:error "stale"} (deref refreshing 5000 ::hung)))
      (is (= [successor] (mapv :token (fake-google/calls *google* :revoke))) "only the successor is presented")
      (is (= true (fake-google/revoked? *google* successor)))
      (is (= [] (read connections/pending-revocations "casey")))
      (later-grant-untouched!))))

(deftest a-rotation-still-queued-keeps-the-revocation-pending
  (binding [*coord* (coordinator-with {:write-wait (Duration/ofMillis 100) :subject-wait (Duration/ofMillis 1000)})]
    (let [{:keys [refreshing disconnecting release successor]} (rotation-queued-behind-disconnect!)
          {:keys [outcome retry-ref]} (deref disconnecting 5000 ::hung)]
      (is (= "revocation_pending" outcome) "the disconnect stops waiting for the subject")
      (is (= [] (fake-google/calls *google* :revoke)) "nothing is presented while the rotation is unknown")
      (release)
      (is (= {:error "stale"} (deref refreshing 5000 ::hung)))
      (is (= [{:retry-ref retry-ref :label nil :attempts 0}]
             (mapv #(dissoc % :created) (read connections/pending-revocations "casey")))
          "the committed rotation leaves the record pending")
      (is (= {:outcome "revoked"} (coordinator/retry-revocation! *coord* {:actor (actor "casey") :member "casey"
                                                                          :retry-ref retry-ref})))
      (is (= [successor] (mapv :token (fake-google/calls *google* :revoke))))
      (is (= true (fake-google/revoked? *google* successor)))
      (later-grant-untouched!))))

;; Store limits

(def ^:private decide-request
  {:op "decide" :identity "tag:t3-alice" :node "t3-alice" :groups ["agents"] :modes ["inject"]
   :credential "GITHUB_TOKEN" :host "api.github.com" :header "Authorization" :mode "inject"})

(deftest an-authorization-never-waits-past-its-deadline-for-a-reader
  (let [account (:account-id (connect! "casey" "sub-1"))
        _ (advance! (Duration/ofHours 1))
        queries (atom 0)
        real connections/link-credential]
    (with-redefs [connections/link-credential (fn [& args] (swap! queries inc) (apply real args))]
      (let [release (hold-readers!)]
        (try
          (let [started (System/nanoTime)
                callers (doall (repeatedly 16 #(future (access! "casey" account :within (Duration/ofMillis 300)))))]
            (is (= (repeat 16 {:error "timeout"}) (mapv #(deref % 3000 ::hung) callers)))
            (is (< (millis-since started) 1000) "every caller answers at its deadline"))
          (is (= {:error "timeout"} (deref (future (access! "casey" account :within Duration/ZERO)) 200 ::hung))
              "a passed deadline does no work")
          (is (map? (deref (future (store/write! *store* {:command :decide :request (domain/parse-request decide-request)}))
                           1000 ::hung))
              "ordinary decisions do not wait for readers")
          (finally
            (release))))
      (settle!)
      (is (= 0 @queries) "an expired call never queries once readers free up"))
    (is (= [] (fake-google/calls *google* :refresh)) "an expired call never refreshes")
    (is (some? (:bearer (access! "casey" account))) "the pool recovers")
    (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*))) "no reader leaks")))

(deftest a-slow-read-never-outlives-the-deadline
  (let [account (:account-id (connect! "casey" "sub-1"))
        slow-read (let [real store/read]
                    (fn [& args] (Thread/sleep 600) (apply real args)))
        started (System/nanoTime)]
    (is (= {:error "timeout"}
           (with-redefs [store/read slow-read]
             (access! "casey" account :within (Duration/ofMillis 300)))))
    (is (< (millis-since started) 500) "the answer comes at the deadline, not after the read")))

(deftest a-failed-read-answers-unavailable
  (let [account (:account-id (connect! "casey" "sub-1"))
        db (sq/open (:path *store*))]
    (sq/execute! db "alter table google_link rename to google_link_away")
    (try
      (is (= {:error "unavailable"} (access! "casey" account)))
      (finally
        (sq/execute! db "alter table google_link_away rename to google_link")
        (sq/close! db)))
    (is (some? (:bearer (access! "casey" account))))
    (is (= (:readers *store*) (.size ^LinkedBlockingQueue (:pool *store*))))))

(deftest busy-readers-bound-start-consent-disconnect-and-revocation-retry
  (binding [*coord* (coordinator-with {:read-wait (Duration/ofMillis 150)})]
    (let [acct (:account-id (connect! "casey" "sub-busy-1"))
          acct-pending (:account-id (connect! "casey" "sub-busy-2"))]
      (fake-google/script! *google* :revoke (constantly :transient))
      (let [{:keys [outcome retry-ref]} (disconnect! "casey" acct-pending)]
        (is (= "revocation_pending" outcome))
        (let [revokes-before (count (fake-google/calls *google* :revoke))
              release (hold-readers!)]
          (try
            (let [t0 (System/nanoTime)
                  reconn (start! "casey" :intent "reconnect" :account-id acct)]
              (is (= {:error "unavailable"} reconn))
              (is (< (millis-since t0) 800)))
            (let [t1 (System/nanoTime)
                  disc (disconnect! "casey" acct)]
              (is (= {:outcome "unavailable"} disc))
              (is (< (millis-since t1) 800)))
            (let [t2 (System/nanoTime)
                  ret (coordinator/retry-revocation! *coord* {:actor (actor "casey") :member "casey"
                                                              :retry-ref retry-ref})]
              (is (= {:outcome "revocation_pending"} ret))
              (is (< (millis-since t2) 800)))
            (finally
              (release)))
          (is (= revokes-before (count (fake-google/calls *google* :revoke)))
              "busy readers never invoke upstream revocation")
          (is (some? (read connections/account "casey" acct))
              "busy-reader disconnect never removes the link")
          (fake-google/script! *google* :revoke (constantly :ok))
          (is (= {:outcome "revoked"}
                 (coordinator/retry-revocation! *coord* {:actor (actor "casey") :member "casey"
                                                         :retry-ref retry-ref})))
          (is (= [] (read connections/pending-revocations "casey"))))))))

(deftest a-consent-the-store-rolls-back-ends-consent-failed
  (let [viki (:account-id (connect! "viki" "sub-1"))]
    (refuse-links!)
    (is (= {:outcome "consent_failed" :redirect "/accounts/google?notice=consent_failed&return=live"}
           (let [{:keys [location cookie]} (start! "casey" :return "live")]
             (finish! "casey" cookie (fake-google/consent! *google* location "sub-1")))))
    (is (= {} (member-links "casey")))
    (is (= [] (filter #(= (actor "casey") (:actor %)) @*audits*)) "nothing committed")
    (is (= [] (fake-google/calls *google* :revoke)) "the grant viki shares is not revoked")
    (is (some? (:bearer (access! "viki" viki))))))

(deftest a-consent-the-writer-has-not-answered-is-unconfirmed
  (binding [*coord* (coordinator/coordinator *store* (fake-google/client *google*)
                                             {:consent? true :clock (:clock *coord*) :write-wait (Duration/ofMillis 200)})]
    (let [unconfirmed {:outcome "consent_unconfirmed" :redirect "/accounts/google?notice=consent_unconfirmed"}]
      (testing "a write that commits after the answer"
        (let [release (hold-writer!)
              started (System/nanoTime)]
          (is (= unconfirmed (connect! "casey" "sub-1")))
          (is (< (millis-since started) 2000))
          (is (= {} (member-links "casey")))
          (release)
          (is (= 1 (count (member-links "casey"))) "the member finds the link on the accounts page")))
      (testing "a write that fails after the answer"
        (refuse-links!)
        (let [release (hold-writer!)]
          (is (= unconfirmed (connect! "viki" "sub-1")))
          (release)
          (is (= {} (member-links "viki")) "the member connects again"))
        (is (= [] (fake-google/calls *google* :revoke)))))))

;; Disconnect and revocation

(defn- revoke-expecting!
  "Scripts revocation to answer `upstream` only for `expected`, and records
  any other credential it is shown in `wrong`."
  [expected upstream wrong]
  (fake-google/script! *google* :revoke (fn [token]
                                          (if (= expected token)
                                            ({"ok" :ok "invalid_grant" :invalid-grant "transient" :transient} upstream)
                                            (do (swap! wrong conj token) :transient)))))

(defn- lifecycle-step
  "Runs one step of a `disconnect` case through the coordinator against
  fake Google. `refs` maps the case's retry references to minted ones."
  [refs wrong {:keys [step login accountId confirm revoke mint retryRef expectedHandle sub] :as s}]
  (let [member (world/member-of login)
        ref (@refs retryRef retryRef)
        calls #(count (fake-google/calls *google* :revoke))
        before (calls)]
    (when revoke (revoke-expecting! expectedHandle revoke wrong))
    (case step
      "disconnect"
      (let [{:keys [outcome retry-ref]} (coordinator/disconnect! *coord* {:actor login :member member
                                                                         :account-id accountId :confirm confirm})
            called (< before (calls))]
        (case outcome
          "revoked" {:result outcome :revokeCalled called :credential "deleted"}
          "revocation_pending" (do (swap! refs assoc mint retry-ref)
                                   {:result outcome :revokeCalled called :credential "pending" :retryRef mint})
          {:result outcome :revokeCalled called :credential "retained"}))

      "retry"
      {:result       (:outcome (coordinator/retry-revocation! *coord* {:actor login :member member :retry-ref ref}))
       :revokeCalled (< before (calls))}

      "consent"
      {:outcome (:outcome (connect! member sub))}

      (world/read-step read ref s))))

(deftest disconnects-follow-the-disconnect-fixtures
  (doseq [{:keys [case input expect]} (world/fixture "disconnect")]
    (testing case
      (with-system world/world
        (fn []
          (let [refs (atom {})
                wrong (atom [])]
            (is (= expect (mapv #(lifecycle-step refs wrong %) (:steps input))))
            (is (= [] @wrong) "every revocation presents the record's own credential")))))))

(deftest concurrent-retries-revoke-once
  (let [casey (:account-id (connect! "casey" "sub-1"))
        stored (:refresh-token (read connections/link-credential "casey" casey))
        wrong (atom [])
        _ (revoke-expecting! stored "transient" wrong)
        {:keys [retry-ref outcome]} (disconnect! "casey" casey)
        release (latch)]
    (is (= "revocation_pending" outcome))
    (fake-google/script! *google* :revoke (fn [token] (await! release) (if (= stored token) :ok :transient)))
    (let [retries (doall (repeatedly 4 #(future (coordinator/retry-revocation! *coord* {:actor "casey@example.test"
                                                                                        :member "casey"
                                                                                        :retry-ref retry-ref}))))]
      (Thread/sleep 200)
      (.countDown release)
      (is (= #{{:outcome "revoked"}} (set (map deref retries)))))
    (is (= 2 (count (fake-google/calls *google* :revoke))) "one transient call, then one shared retry")
    (is (= [stored stored] (mapv :token (fake-google/calls *google* :revoke))))
    (is (= [] @wrong))))

(defn- hold-answered-withdrawals!
  "Makes the coordinator keep a revocation that has answered among the
  running ones until `release`, widening the window in which a later
  call could join it."
  [release]
  (let [inflight (:inflight *coord*)]
    (set-validator! inflight (fn [running]
                               (when (some (fn [[k p]] (and (not (contains? running k)) (realized? p))) @inflight)
                                 (await! release))
                               true))))

(deftest a-retry-after-an-answer-asks-google-again
  (let [casey (:account-id (connect! "casey" "sub-1"))
        stored (:refresh-token (read connections/link-credential "casey" casey))
        wrong (atom [])
        _ (revoke-expecting! stored "transient" wrong)
        {:keys [retry-ref]} (disconnect! "casey" casey)
        retry! #(:outcome (coordinator/retry-revocation! *coord* {:actor (actor "casey") :member "casey" :retry-ref retry-ref}))
        release (latch)]
    (hold-answered-withdrawals! release)
    (try
      (let [outcomes [(retry!)
                      (do (revoke-expecting! stored "ok" wrong) (retry!))
                      (retry!)]]
        (is (= ["revocation_pending" "revoked" "not_found"] outcomes)))
      (finally
        (.countDown release)))
    (is (= [stored stored stored] (mapv :token (fake-google/calls *google* :revoke)))
        "the disconnect and the first two retries each reach Google")
    (is (= [] @wrong))))

(deftest another-members-retry-never-joins-the-owners-revocation
  (let [casey (:account-id (connect! "casey" "sub-1"))
        _ (fake-google/script! *google* :revoke (constantly :transient))
        {:keys [retry-ref]} (disconnect! "casey" casey)
        at-google (latch)
        release (latch)
        retry! (fn [member] (future (coordinator/retry-revocation! *coord* {:actor (actor member) :member member
                                                                             :retry-ref retry-ref})))]
    (fake-google/script! *google* :revoke (fn [_] (.countDown at-google) (await! release) :ok))
    (let [owner (retry! "casey")]
      (await! at-google)
      (try
        (is (= {:outcome "not_found"} (deref (retry! "viki") 2000 ::hung)))
        (finally
          (.countDown release)))
      (is (= {:outcome "revoked"} (deref owner 5000 ::hung))))
    (is (= 2 (count (fake-google/calls *google* :revoke))))))

(deftest consent-overlapping-a-revocation-of-its-subject-is-refused
  (let [casey (:account-id (connect! "casey" "sub-1"))
        {:keys [location cookie]} (start! "viki")
        params (fake-google/consent! *google* location "sub-1")
        exchanging (latch)
        release (latch)]
    (fake-google/script! *google* :exchange (fn [_] (.countDown exchanging) (await! release)))
    (let [viki (future (finish! "viki" cookie params))]
      (await! exchanging)
      (is (= {:outcome "revoked"} (disconnect! "casey" casey)) "Google revokes the subject's grant")
      (.countDown release)
      (is (= "revocation_pending" (:outcome @viki))
          "the code was exchanged before the revocation answered, so its grant may be gone"))
    (is (= {} (member-links "viki")))
    (fake-google/script! *google* :exchange identity)
    (is (= "linked" (:outcome (connect! "viki" "sub-1"))) "a fresh consent after the revocation links")))

;; Secrets

(deftest tokens-and-codes-stay-out-of-answers-audit-and-errors
  (let [answers (atom [])
        keep! #(do (swap! answers conj %) %)
        casey (:account-id (keep! (connect! "casey" "sub-secret")))
        viki (:account-id (keep! (connect! "viki" "sub-secret")))]
    (keep! (access! "casey" casey))
    (fake-google/script! *google* :refresh (constantly :rotate))
    (advance! (Duration/ofHours 1))
    (keep! (access! "viki" viki))
    (keep! (start! "casey" :intent "reconnect" :account-id casey))
    (keep! (disconnect! "casey" casey))
    (fake-google/script! *google* :revoke (constantly :transient))
    (let [{:keys [retry-ref] :as pending} (keep! (disconnect! "viki" viki))]
      (keep! (connect! "casey" "sub-secret"))
      (fake-google/script! *google* :revoke (constantly :ok))
      (keep! (coordinator/retry-revocation! *coord* {:actor "viki@example.test" :member "viki" :retry-ref retry-ref}))
      (is (= "revocation_pending" (:outcome pending))))
    (let [secrets (into [fake-google/client-secret] (fake-google/tokens *google*))
          stored-tokens (filter #(str/starts-with? % "fake-access") secrets)
          refusal (try (oauth/client {:client-id "x" :client-secret (oauth/secret fake-google/client-secret)
                                      :origin "http://plain"})
                       (catch Exception e [(ex-message e) (ex-data e)]))]
      (is (< 6 (count secrets)) "the positive control: fake Google minted tokens")
      (is (seq (leaks secrets (map #(update-vals % (fn [v] (if (oauth/secret? v) (oauth/reveal v) v)))
                                   (filter map? @answers))))
          "the positive control: revealed bearers are visible to the scan")
      (is (= [] (leaks secrets @answers)) "answers")
      (is (= [] (leaks secrets @*audits*)) "audit rows")
      (is (= [] (leaks secrets *coord*)) "the coordinator as printed")
      (is (= [] (leaks secrets refusal)) "a refused client")
      (testing "the database holds no access token"
        (let [db (sq/open (:path *store*))]
          (sq/query db "pragma wal_checkpoint(truncate)")
          (sq/close! db))
        (let [text (String. ^bytes (fs/read-all-bytes (:path *store*)) "ISO-8859-1")]
          (is (= [] (filterv #(str/includes? text %) stored-tokens))))))))

(deftest stop-drains-rotating-refresh-acquire-tasks-and-revocations-without-losing-credentials
  (testing "bounded stop! refuses new work, waits for delayed rotating refresh without cancelling it, and prevents late store use"
    (let [casey (:account-id (connect! "casey" "sub-stop-rot"))
          before-cred (read connections/link-credential "casey" casey)
          _ (advance! (Duration/ofHours 1))
          coord (coordinator-with {})
          at-google (latch)
          release-google (latch)
          stopped? (atom false)
          late-store-ops (atom [])
          real-read store/read
          real-submit store/submit!]
      (fake-google/script! *google* :refresh
                           (fn [_]
                             (.countDown at-google)
                             (await! release-google)
                             :rotate))
      (with-redefs [store/read (fn [& args]
                                 (when @stopped? (swap! late-store-ops conj :read))
                                 (apply real-read args))
                    store/submit! (fn [& args]
                                    (when @stopped? (swap! late-store-ops conj :submit))
                                    (apply real-submit args))]
        (let [caller (future (coordinator/access-token! coord {:member     "casey"
                                                               :account-id casey
                                                               :deadline   (.plus ^Instant ((:clock coord))
                                                                                  (Duration/ofMillis 120))}))]
          (is (await! at-google))
          (is (= {:error "timeout"} (deref caller 2000 ::hung)))
          (let [ex (try
                     (coordinator/stop! coord {:stop-timeout-ms 60})
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::coordinator/drain-timeout (:type (ex-data ex))))
            (is (pos? (:active (ex-data ex))))
            (is (= 1 (get-in (ex-data ex) [:tasks :refresh])))
            (is (= {:error "unavailable"}
                   (coordinator/access-token! coord {:member     "casey"
                                                     :account-id casey
                                                     :deadline   (.plus ^Instant ((:clock coord))
                                                                        (Duration/ofSeconds 2))})))
            (is (= {:error "unavailable"}
                   (coordinator/start-consent! coord {:member "casey" :intent "add"})))
            (is (= "consent_failed"
                   (:outcome (coordinator/finish-consent! coord {:member "casey"
                                                                 :actor  (actor "casey")
                                                                 :cookie "c"
                                                                 :params {}}))))
            (is (= {:outcome "unavailable"}
                   (coordinator/disconnect! coord {:actor (actor "casey") :member "casey"
                                                   :account-id casey :confirm casey})))
            (is (= {:outcome "revocation_pending"}
                   (coordinator/retry-revocation! coord {:actor (actor "casey") :member "casey"
                                                         :retry-ref "rev_missing"}))))
          (.countDown release-google)
          (is (nil? (coordinator/stop! coord {:stop-timeout-ms 2000}))
              "retry drains once rotating refresh commits")
          (reset! stopped? true)
          (is (nil? (coordinator/stop! coord {:stop-timeout-ms 50})) "stop! is idempotent")
          (Thread/sleep 80)
          (is (= [] @late-store-ops) "no late store reads or writes occur after stop! returns")))
      (let [after-cred (read connections/link-credential "casey" casey)]
        (is (= (inc (:generation before-cred)) (:generation after-cred)))
        (is (not= (:refresh-token before-cred) (:refresh-token after-cred)))
        (is (= 1 (count (fake-google/calls *google* :refresh)))))))

  (testing "stop! drains background acquire-access-token! tasks blocked in store/read even without a refresh"
    (let [casey (:account-id (connect! "casey" "sub-stop-acq"))
          _ (advance! (Duration/ofHours 1))
          before-refreshes (count (fake-google/calls *google* :refresh))
          coord (coordinator-with {})
          in-read (latch)
          release-read (latch)
          stopped? (atom false)
          late-store-ops (atom [])
          real-read store/read]
      (with-redefs [store/read (fn [st wait f]
                                 (when @stopped? (swap! late-store-ops conj :read))
                                 (real-read st wait
                                            (fn [db]
                                              (.countDown in-read)
                                              (await! release-read)
                                              (f db))))]
        (let [caller (future (coordinator/access-token! coord {:member     "casey"
                                                               :account-id casey
                                                               :deadline   (.plus ^Instant ((:clock coord))
                                                                                  (Duration/ofMillis 100))}))]
          (is (await! in-read))
          (is (= {:error "timeout"} (deref caller 2000 ::hung)))
          (let [ex (try
                     (coordinator/stop! coord {:stop-timeout-ms 60})
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::coordinator/drain-timeout (:type (ex-data ex))))
            (is (= 1 (get-in (ex-data ex) [:tasks :acquire]))))
          (.countDown release-read)
          (is (nil? (coordinator/stop! coord {:stop-timeout-ms 2000})))
          (reset! stopped? true)
          (Thread/sleep 80)
          (is (= [] @late-store-ops) "no late store reads after acquire task drained")))
      (is (= before-refreshes (count (fake-google/calls *google* :refresh)))
          "stopping prevented the drained acquire task from starting a new refresh")))

  (testing "stop! drains in-flight revocation future before returning"
    (let [casey (:account-id (connect! "casey" "sub-stop-rev"))
          coord (coordinator-with {})
          at-revoke (latch)
          release-revoke (latch)]
      (fake-google/script! *google* :revoke
                           (fn [_]
                             (.countDown at-revoke)
                             (await! release-revoke)
                             :ok))
      (let [disc (future (coordinator/disconnect! coord {:actor      (actor "casey")
                                                         :member     "casey"
                                                         :account-id casey
                                                         :confirm    casey}))]
        (is (await! at-revoke))
        (let [ex (try
                   (coordinator/stop! coord {:stop-timeout-ms 60})
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
          (is (= ::coordinator/drain-timeout (:type (ex-data ex))))
          (is (= 1 (get-in (ex-data ex) [:tasks :revoke]))))
        (.countDown release-revoke)
        (is (= {:outcome "revoked"} (deref disc 5000 ::hung)))
        (is (nil? (coordinator/stop! coord {:stop-timeout-ms 2000})))
        (is (= [] (read connections/pending-revocations "casey")))))))
