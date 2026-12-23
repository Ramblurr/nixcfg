(ns ts-broker.connectors-test
  (:require
   [babashka.fs :as fs]
   [babashka.http-client :as http-client]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.set :as set]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [org.httpkit.server :as http-kit]
   [ts-broker.accounts]
   [ts-broker.actions]
   [ts-broker.connections]
   [ts-broker.connectors :as connectors]
   [ts-broker.contract-world :as world]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.http :as http]
   [ts-broker.lib :as lib]
   [ts-broker.main :as main]
   [ts-broker.oauth :as oauth]
   [ts-broker.pages]
   [ts-broker.store :as store])
  (:import
   [java.io StringWriter]
   [java.net InetSocketAddress StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels ServerSocketChannel SocketChannel]
   [java.time Duration Instant]
   [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:private client
  (http-client/client {:version :http1.1}))

(def ^:private world-members
  (http/parse-members
   (json/generate-string {"members"     (:logins world/world)
                          "admins"      (:admins world/world)
                          "definitions" (:definitions world/world)})))

(def ^:private secrets
  "Stored values that no discovery response or log line may hold."
  (concat (map :credentialHandle (vals (:connections world/world)))
          (map name (keys (:connections world/world)))
          (map name (keys (:logins world/world)))
          (for [{:keys [selections]} (vals (:links world/world))
                {:keys [calendarId]} selections]
            (str "google-" calendarId))))

(defn- pump [^SocketChannel from ^SocketChannel to]
  (future
    (let [buf (ByteBuffer/allocate 8192)]
      (try
        (loop []
          (.clear buf)
          (when (<= 0 (.read from buf))
            (.flip buf)
            (while (.hasRemaining buf)
              (.write to buf))
            (recur)))
        (.shutdownOutput to)
        (catch Exception _
          (.close from)
          (.close to))))))

(defn- tcp-bridge [socket-path]
  (let [listener (doto (ServerSocketChannel/open)
                   (.bind (InetSocketAddress. "127.0.0.1" 0)))
        upstream (UnixDomainSocketAddress/of ^String socket-path)]
    (future
      (loop []
        (when-let [tcp (try (.accept listener) (catch Exception _ nil))]
          (let [uds (SocketChannel/open StandardProtocolFamily/UNIX)]
            (.connect uds upstream)
            (let [up (pump tcp uds)
                  down (pump uds tcp)]
              (future @up @down (.close tcp) (.close uds))))
          (recur))))
    {:url  (str "http://127.0.0.1:" (.getPort ^InetSocketAddress (.getLocalAddress listener)))
     :stop #(.close listener)}))

(defn- with-captured-err [f]
  (let [w (StringWriter.)
        prev *err*]
    (alter-var-root #'*err* (constantly w))
    (try
      (f w)
      (finally
        (alter-var-root #'*err* (constantly prev))))))

(defn- configured-handoff [configured?]
  {:enabled?           (boolean configured?)
   :google-configured? (boolean configured?)
   :consent-enabled?   false
   :definitions        #{}
   :coordinator        nil
   :setup-registry     nil
   :discovery          nil
   :status             {:google {:state (if configured? :running :disabled)}}})

(defn- with-broker
  "Starts a broker UI server over a unix socket with optional seeded
  `world-data` and `ctx-overrides`, passing `{:base :store :db :dir}` to
  `f`."
  [{:keys [world-data members ctx-overrides store-opts]
    :or   {members world-members}} f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-connectors-test"})
        db (str (fs/path dir "broker.db"))
        sock (str (fs/path dir "ui.sock"))
        st (store/start! db (merge {:audit-out (fn [_])} store-opts))]
    (when world-data
      (world/seed! db world-data))
    (let [ctx (merge {:store      st
                      :clock      #(Instant/now)
                      :connectors (configured-handoff true)}
                     ctx-overrides)
          srv (http/start! (merge (lib/routes 'ts-broker.accounts 'ts-broker.pages 'ts-broker.actions)
                                  {:socket      sock
                                   :ctx         ctx
                                   :css         "body {}"
                                   :datastar-js ""
                                   :members     members}))
          bridge (tcp-bridge sock)]
      (try
        (f {:base (:url bridge) :store st :db db :dir dir})
        (finally
          ((:stop bridge))
          (http/stop! srv)
          (try (store/stop! st) (catch Exception _ nil))
          (fs/delete-tree dir))))))

(defn- http-req [base method path & {:keys [headers body]}]
  (http-client/request {:client  client
                        :method  method
                        :uri     (str base path)
                        :headers (into {} (remove (comp nil? val)) headers)
                        :body    body
                        :throw   false
                        :timeout 5000}))

(defn- get-connectors [base login]
  (http-req base :get "/api/v1/connectors"
            :headers {"Tailscale-User-Login" login
                      "Accept"               "application/json"}))

(defn- assert-json-no-store! [resp]
  (is (= "application/json" (get-in resp [:headers "content-type"])))
  (is (= "no-store" (get-in resp [:headers "cache-control"])))
  (is (= "frame-ancestors 'none'" (get-in resp [:headers "content-security-policy"])))
  (is (= "DENY" (get-in resp [:headers "x-frame-options"]))))

(defn- parse-json [resp]
  (json/parse-string (:body resp) true))

(deftest frozen-discovery-document-cases
  (doseq [{:keys [case input expect]} (world/fixture "discovery-document")]
    (is (= expect (connectors/validate-document input)) case)))

(deftest frozen-broker-discovery-cases
  (doseq [{:keys [case input expect]} (world/fixture "broker-discovery")]
    (testing case
      (with-broker {:world-data    world/world
                    :ctx-overrides {:connectors (configured-handoff (:googleConfigured input))}}
        (fn [{:keys [base]}]
          (let [resp (get-connectors base (:login input))
                doc (parse-json resp)]
            (is (= 200 (:status resp)))
            (assert-json-no-store! resp)
            (is (= expect doc))
            (is (= {:valid true :connectorErrors {}} (connectors/validate-document doc)))
            (is (not-any? #(str/includes? (:body resp) %) secrets))))))))

(deftest duplicate-labels-mixed-states-and-derived-connector-states
  (testing "no linked accounts yields available connector with trusted relative path"
    (with-broker {}
      (fn [{:keys [base]}]
        (let [resp (get-connectors base "casey@example.test")
              doc (parse-json resp)]
          (is (= 200 (:status resp)))
          (assert-json-no-store! resp)
          (is (= {:version    1
                  :member     "casey"
                  :connectors [(assoc connectors/google-calendar
                                      :state "available"
                                      :accounts [])]}
                 doc))
          (is (= "/accounts/google" (get-in doc [:connectors 0 :path])))))))

  (testing "duplicate labels stay distinct by opaque accountId"
    (with-broker {:world-data
                  {:connections {:100000000000000000001 {:credentialHandle "h1"
                                                         :scopes           ["openid" "email"
                                                                            "https://www.googleapis.com/auth/calendar.calendarlist.readonly"
                                                                            "https://www.googleapis.com/auth/calendar.events"]
                                                         :working          true}
                                 :100000000000000000002 {:credentialHandle "h2"
                                                         :scopes           ["openid" "email"
                                                                            "https://www.googleapis.com/auth/calendar.calendarlist.readonly"
                                                                            "https://www.googleapis.com/auth/calendar.events"]
                                                         :working          true}}
                   :links       {:acct_caseyfirstaaaaaaaaaaaaaaa {:member     "casey"
                                                                  :sub        "100000000000000000001"
                                                                  :label      "Family"
                                                                  :state      "ok"
                                                                  :ceiling    "edit"
                                                                  :selections [{:calendarId "cal_firstaaaaaaaaaaaaaaaaaaaaaaa"
                                                                                :name       "Family"
                                                                                :access     "edit"
                                                                                :accessRole "owner"}]}
                                 :acct_caseysecondaaaaaaaaaaaaaa {:member     "casey"
                                                                  :sub        "100000000000000000002"
                                                                  :label      "Family"
                                                                  :state      "ok"
                                                                  :ceiling    "edit"
                                                                  :selections [{:calendarId "cal_secondaaaaaaaaaaaaaaaaaaaaaa"
                                                                                :name       "Family"
                                                                                :access     "read"
                                                                                :accessRole "reader"}]}}}}
      (fn [{:keys [base]}]
        (let [resp (get-connectors base "casey@example.test")
              doc (parse-json resp)]
          (is (= 200 (:status resp)))
          (is (= {:valid true :connectorErrors {}} (connectors/validate-document doc)))
          (is (= "connected" (get-in doc [:connectors 0 :state])))
          (is (= [{:accountId "acct_caseyfirstaaaaaaaaaaaaaaa" :label "Family" :state "connected"}
                  {:accountId "acct_caseysecondaaaaaaaaaaaaaa" :label "Family" :state "connected"}]
                 (get-in doc [:connectors 0 :accounts])))))))

  (testing "all disabled links derive disabled; disabled plus reconnect_required derives reconnect_required"
    (with-broker {:world-data
                  {:connections {:100000000000000000003 {:credentialHandle "h3" :scopes ["openid"] :working false}
                                 :100000000000000000004 {:credentialHandle "h4" :scopes ["openid"] :working true}}
                   :links       {:acct_vikinewaaaaaaaaaaaaaaaaaaa {:member "viki" :sub "100000000000000000004"
                                                                   :label "School" :state "ok" :ceiling "edit" :selections []}}}}
      (fn [{:keys [base store]}]
        (let [disabled-doc (parse-json (get-connectors base "viki@example.test"))]
          (is (= "disabled" (get-in disabled-doc [:connectors 0 :state])))
          (is (= [{:accountId "acct_vikinewaaaaaaaaaaaaaaaaaaa" :label "School" :state "disabled"}]
                 (get-in disabled-doc [:connectors 0 :accounts]))))
        (store/write! store {:command       :google/consent
                             :actor         "viki@example.test"
                             :member        "viki"
                             :intent        "add"
                             :issuer        world/issuer
                             :client-id     world/client
                             :subject       "100000000000000000009"
                             :scopes        ["openid" "email"
                                             "https://www.googleapis.com/auth/calendar.calendarlist.readonly"
                                             "https://www.googleapis.com/auth/calendar.events"]
                             :refresh-token "rt-viki-9"})
        (let [conn-id (:connection (first (sq/query (:writer store)
                                                    "select l.connection from google_link l where l.member = 'viki' and l.account_id != 'acct_vikinewaaaaaaaaaaaaaaaaaaa'")))]
          (store/write! store {:command :google/credential-invalid :connection conn-id :generation 1}))
        (let [mixed-doc (parse-json (get-connectors base "viki@example.test"))
              accounts (get-in mixed-doc [:connectors 0 :accounts])]
          (is (= "reconnect_required" (get-in mixed-doc [:connectors 0 :state])))
          (is (= #{"disabled" "reconnect_required"} (set (map :state accounts))))
          (is (= {:valid true :connectorErrors {}} (connectors/validate-document mixed-doc))))))))

(deftest two-member-isolation-and-admin-boundaries
  (with-broker {:world-data world/world}
    (fn [{:keys [base store]}]
      (let [casey-before (parse-json (get-connectors base "casey@example.test"))
            viki-before (parse-json (get-connectors base "viki@example.test"))]
        (is (= "casey" (:member casey-before)))
        (is (= "viki" (:member viki-before)))
        (is (= #{"acct_caseyclubaaaaaaaaaaaaaaaaa"
                 "acct_caseypersonalaaaaaaaaaaaaa"
                 "acct_caseysharedaaaaaaaaaaaaaaa"}
               (set (map :accountId (get-in casey-before [:connectors 0 :accounts])))))
        (is (= #{"acct_vikiclubaaaaaaaaaaaaaaaaaa"
                 "acct_vikinewaaaaaaaaaaaaaaaaaaa"
                 "acct_vikisharedaaaaaaaaaaaaaaaa"
                 "acct_vikiworkaaaaaaaaaaaaaaaaaa"}
               (set (map :accountId (get-in viki-before [:connectors 0 :accounts])))))
        (is (empty? (set/intersection
                     (set (map :accountId (get-in casey-before [:connectors 0 :accounts])))
                     (set (map :accountId (get-in viki-before [:connectors 0 :accounts])))))
            "two members never share account IDs even on shared Google subjects")
        (is (not (str/includes? (json/generate-string casey-before) "rvk_"))
            "pending revocation records never appear in discovery")

        (testing "disconnecting Casey's link to the shared subject removes only Casey's link"
          (is (= {:outcome "kept_for_others"}
                 (store/write! store {:command    :google/disconnect
                                      :actor      "casey@example.test"
                                      :member     "casey"
                                      :account-id "acct_caseysharedaaaaaaaaaaaaaaa"
                                      :confirm    "acct_caseysharedaaaaaaaaaaaaaaa"})))
          (let [casey-after (parse-json (get-connectors base "casey@example.test"))
                viki-after (parse-json (get-connectors base "viki@example.test"))]
            (is (= #{"acct_caseyclubaaaaaaaaaaaaaaaaa"
                     "acct_caseypersonalaaaaaaaaaaaaa"}
                   (set (map :accountId (get-in casey-after [:connectors 0 :accounts])))))
            (is (= viki-before viki-after))))

        (testing "unrelated routes and admin guards stay intact"
          (is (= 200 (:status (http-req base :get "/admin" :headers {"Tailscale-User-Login" "casey@example.test"}))))
          (is (= 403 (:status (http-req base :get "/admin" :headers {"Tailscale-User-Login" "viki@example.test"}))))
          (is (str/includes? (:body (http-req base :get "/admin" :headers {"Tailscale-User-Login" "viki@example.test"}))
                             "(admin_only)"))
          (is (= 200 (:status (http-req base :get "/" :headers {"Tailscale-User-Login" "viki@example.test"}))))
          (is (= 200 (:status (http-req base :get "/accounts/google" :headers {"Tailscale-User-Login" "viki@example.test"}))))
          (is (= 404 (:status (http-req base :get "/credentials" :headers {"Tailscale-User-Login" "casey@example.test"}))))
          (is (= 404 (:status (http-req base :get "/status" :headers {"Tailscale-User-Login" "viki@example.test"})))))))))

(deftest auth-method-and-error-responses-answer-json-no-store
  (with-broker {:world-data world/world}
    (fn [{:keys [base]}]
      (doseq [[label resp expected-status expected-error]
              [["missing login" (http-req base :get "/api/v1/connectors") 403 "no_login"]
               ["empty login (tagged node)"
                (http-req base :get "/api/v1/connectors"
                          :headers {"Tailscale-User-Login" "" "Tailscale-Node-Tags" "tag:t3-alice"})
                403 "no_login"]
               ["blank login"
                (http-req base :get "/api/v1/connectors" :headers {"Tailscale-User-Login" "   "})
                403 "no_login"]
               ["stranger login"
                (http-req base :get "/api/v1/connectors" :headers {"Tailscale-User-Login" "guest@example.test"})
                403 "not_member"]
               ["DELETE method"
                (http-req base :delete "/api/v1/connectors" :headers {"Tailscale-User-Login" "casey@example.test"})
                405 "method"]
               ["POST without Datastar CSRF headers"
                (http-req base :post "/api/v1/connectors" :headers {"Tailscale-User-Login" "casey@example.test"})
                403 "csrf"]
               ["POST with Datastar headers"
                (http-req base :post "/api/v1/connectors"
                          :headers {"Tailscale-User-Login" "casey@example.test"
                                    "Datastar-Request"     "true"
                                    "Sec-Fetch-Site"       "same-origin"}
                          :body "{}")
                404 "not_found"]]]
        (testing label
          (is (= expected-status (:status resp)))
          (assert-json-no-store! resp)
          (is (= {:version 1 :error expected-error} (parse-json resp)))))

      (testing "trailing slash and subpaths are 404"
        (is (= 200 (:status (get-connectors base "casey@example.test"))))
        (is (= 404 (:status (http-req base :get "/api/v1/connectors/" :headers {"Tailscale-User-Login" "casey@example.test"}))))
        (is (= 404 (:status (http-req base :get "/api/v1/connectors/google" :headers {"Tailscale-User-Login" "casey@example.test"})))))

      (testing "HTML routes keep plain text 403 for missing login"
        (let [resp (http-req base :get "/accounts")]
          (is (= 403 (:status resp)))
          (is (str/starts-with? (get-in resp [:headers "content-type"]) "text/plain"))
          (is (str/includes? (:body resp) "(no_login)"))))))

  (testing "absent member table fails closed with 403 not_member"
    (with-broker {:members nil}
      (fn [{:keys [base]}]
        (let [resp (get-connectors base "casey@example.test")]
          (is (= 403 (:status resp)))
          (assert-json-no-store! resp)
          (is (= {:version 1 :error "not_member"} (parse-json resp))))))))

(deftest fails-closed-on-store-handoff-and-contract-failures
  (testing "busy store readers return 503 unavailable without hanging"
    (with-captured-err
      (fn [log]
        (with-broker {:world-data    world/world
                      :store-opts    {:readers 1}
                      :ctx-overrides {:connectors-read-wait (Duration/ofMillis 50)}}
          (fn [{:keys [base store]}]
            (let [entered (CountDownLatch. 1)
                  release (CountDownLatch. 1)
                  holder (future
                           (store/read store
                                       (fn [_]
                                         (.countDown entered)
                                         (.await release 5 TimeUnit/SECONDS))))]
              (try
                (is (.await entered 5 TimeUnit/SECONDS))
                (let [resp (get-connectors base "casey@example.test")]
                  (is (= 503 (:status resp)))
                  (assert-json-no-store! resp)
                  (is (= {:version 1 :error "unavailable"} (parse-json resp)))
                  (is (not-any? #(str/includes? (str log) %) secrets)))
                (finally
                  (.countDown release)
                  @holder))))))))

  (testing "stopped store returns 503 unavailable"
    (with-captured-err
      (fn [_log]
        (with-broker {:world-data world/world}
          (fn [{:keys [base store]}]
            (store/stop! store)
            (let [resp (get-connectors base "casey@example.test")]
              (is (= 503 (:status resp)))
              (assert-json-no-store! resp)
              (is (= {:version 1 :error "unavailable"} (parse-json resp)))))))))

  (testing "missing store in handler fails closed with 503"
    (with-captured-err
      (fn [_log]
        (let [h (http/handler {:ctx     {:store nil :connectors (configured-handoff true)}
                               :members world-members
                               :pages   {}
                               :actions {}
                               :assets  {}})
              resp (h {:request-method :get
                       :uri            "/api/v1/connectors"
                       :headers        {"tailscale-user-login" "casey@example.test"}})]
          (is (= 503 (:status resp)))
          (is (= "application/json" (get-in resp [:headers "Content-Type"])))
          (is (= "no-store" (get-in resp [:headers "Cache-Control"])))
          (is (= "frame-ancestors 'none'" (get-in resp [:headers "Content-Security-Policy"])))
          (is (= "DENY" (get-in resp [:headers "X-Frame-Options"])))
          (is (= {:version 1 :error "unavailable"} (parse-json resp)))))))

  (testing "configured but failed Google handoff fails closed with 503"
    (with-captured-err
      (fn [log]
        (with-broker {:world-data    world/world
                      :ctx-overrides {:connectors {:enabled?           true
                                                   :google-configured? false
                                                   :consent-enabled?   false
                                                   :definitions        #{}
                                                   :coordinator        nil
                                                   :setup-registry     nil
                                                   :discovery          nil
                                                   :status             {:google {:state :failed :reason :invalid_json}}}}}
          (fn [{:keys [base]}]
            (let [resp (get-connectors base "casey@example.test")]
              (is (= 503 (:status resp)))
              (assert-json-no-store! resp)
              (is (= {:version 1 :error "unavailable"} (parse-json resp)))
              (is (str/includes? (str log) "invalid_json"))
              (is (not-any? #(str/includes? (str log) %) secrets))))))))

  (testing "google-state distinguishes disabled, running, and failed while google-configured? stays stable"
    (is (= :disabled (connectors/google-state {})))
    (is (false? (connectors/google-configured? {})))
    (let [disabled {:connectors (configured-handoff false)}
          enabled-without-google {:connectors (assoc (configured-handoff false) :enabled? true)}
          running {:connectors (configured-handoff true)}
          failed {:connectors {:enabled?           true
                               :google-configured? false
                               :status             {:google {:state :failed :reason :missing_file}}}}]
      (is (= :disabled (connectors/google-state disabled)))
      (is (false? (connectors/google-configured? disabled)))
      (is (= :disabled (connectors/google-state enabled-without-google)))
      (is (false? (connectors/google-configured? enabled-without-google)))
      (is (= :running (connectors/google-state running)))
      (is (true? (connectors/google-configured? running)))
      (is (= :failed (connectors/google-state failed)))
      (is (false? (connectors/google-configured? failed)))))

  (testing "malformed or inconsistent runtime handoff fails closed with 503"
    (doseq [[label overrides]
            [["non-map handoff" {:connectors "bad"}]
             ["configured without enabled" {:connectors {:enabled? false :google-configured? true}}]
             ["configured with failed google status"
              {:connectors {:enabled?           true
                            :google-configured? true
                            :status             {:google {:state :failed :reason :invalid_json}}}}]
             ["disabled runtime with failed google status"
              {:connectors {:enabled?           false
                            :google-configured? false
                            :status             {:google {:state :failed :reason :invalid_json}}}}]
             ["unconfigured with running google status"
              {:connectors {:enabled?           true
                            :google-configured? false
                            :status             {:google {:state :running}}}}]
             ["unknown google status state"
              {:connectors {:enabled?           true
                            :google-configured? false
                            :status             {:google {:state :mystery}}}}]]]
      (testing label
        (is (= :ts-broker.connectors/config
               (try
                 (connectors/google-state overrides)
                 nil
                 (catch clojure.lang.ExceptionInfo e
                   (:type (ex-data e))))))
        (with-captured-err
          (fn [_log]
            (with-broker {:ctx-overrides overrides}
              (fn [{:keys [base]}]
                (let [resp (get-connectors base "casey@example.test")]
                  (is (= 503 (:status resp)))
                  (assert-json-no-store! resp)
                  (is (= {:version 1 :error "unavailable"} (parse-json resp)))))))))))

  (testing "more than 32 links violates contract and fails closed with 503"
    (with-captured-err
      (fn [_log]
        (with-broker {}
          (fn [{:keys [base store]}]
            (dotimes [i 33]
              (store/write! store {:command       :google/consent
                                   :actor         "casey@example.test"
                                   :member        "casey"
                                   :intent        "add"
                                   :issuer        world/issuer
                                   :client-id     world/client
                                   :subject       (str "100000000000000000" (format "%03d" i))
                                   :scopes        ["openid" "email"
                                                   "https://www.googleapis.com/auth/calendar.calendarlist.readonly"
                                                   "https://www.googleapis.com/auth/calendar.events"]
                                   :refresh-token (str "rt-" i)}))
            (let [resp (get-connectors base "casey@example.test")]
              (is (= 503 (:status resp)))
              (assert-json-no-store! resp)
              (is (= {:version 1 :error "unavailable"} (parse-json resp)))))))))

  (testing "corrupt stored label violating contract fails closed with 503 instead of emitting invalid JSON"
    (with-captured-err
      (fn [log]
        (with-broker {:world-data world/world}
          (fn [{:keys [base db]}]
            (let [conn (sq/open db)]
              (try
                (sq/execute! conn ["update google_link set label = ? where account_id = ?"
                                   "Bad\u202eLabel" "acct_caseypersonalaaaaaaaaaaaaa"])
                (finally
                  (sq/close! conn))))
            (let [resp (get-connectors base "casey@example.test")]
              (is (= 503 (:status resp)))
              (assert-json-no-store! resp)
              (is (= {:version 1 :error "unavailable"} (parse-json resp)))
              (is (not (str/includes? (str log) "Bad\u202eLabel"))))))))))

(deftest runtime-handoff-serves-discovery-with-zero-provider-calls
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-connectors-rt"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        me (System/getProperty "user.name")
        members-file (str (fs/path dir "members.json"))
        google (fake-google/start!)
        swamp-hits (atom 0)
        swamp-srv (http-kit/run-server (fn [_]
                                         (swap! swamp-hits inc)
                                         {:status 500 :body "unexpected"})
                                       {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        swamp-port (http-kit/server-port swamp-srv)
        google-client-file (str (fs/path dir "google-client.json"))
        missing-client-file (str (fs/path dir "missing-client.json"))
        bad-client-file (str (fs/path dir "bad-client.json"))
        disc-token-file (str (fs/path dir "disc-token"))
        conn-sock (str (fs/path dir "connector.sock"))]
    (try
      (spit members-file (json/generate-string {"members"     (:logins world/world)
                                                "admins"      (:admins world/world)
                                                "definitions" (:definitions world/world)}))
      (spit google-client-file (json/generate-string
                                {"web" {"client_id"     world/client
                                        "client_secret" "GOCSPX-DISCOVERY-TEST-SECRET"
                                        "redirect_uris" [(str fake-google/origin "/oauth/google/callback")]}}))
      (spit bad-client-file "{\"web\":{\"client_secret\":\"GOCSPX-DISCOVERY-BAD-SENTINEL\",")
      (spit disc-token-file "swamp-discovery-token-sentinel")

      (let [init-store (store/start! db {:audit-out (fn [_])})]
        (store/stop! init-store))
      (world/seed! db world/world)

      (testing "absent Google config omits google_calendar even when DB has links"
        (doseq [[label extra-opts]
                [["default-off connectors runtime" {}]
                 ["connectors runtime without Google options" {:connector-socket conn-sock
                                                               :connector-peer-user me}]]]
          (testing label
            (let [sys (main/start! (merge {:db          db
                                           :socket      decide
                                           :ui-socket   ui
                                           :members     members-file
                                           :datastar-js ""
                                           :audit-out   (fn [_])}
                                          extra-opts))
                  bridge (tcp-bridge ui)]
              (try
                (is (= :disabled (get-in sys [:http :ctx :connectors :status :google :state])))
                (let [resp (get-connectors (:url bridge) "casey@example.test")]
                  (is (= 200 (:status resp)))
                  (assert-json-no-store! resp)
                  (is (= {:version 1 :member "casey" :connectors []} (parse-json resp))))
                (finally
                  ((:stop bridge))
                  (main/stop! sys)))))))

      (testing "missing Google credential file answers 503 unavailable while HTML UI stays up"
        (with-captured-err
          (fn [log]
            (let [sys (main/start! {:db                 db
                                    :socket             decide
                                    :ui-socket          ui
                                    :members            members-file
                                    :google-origin      fake-google/origin
                                    :google-client-file missing-client-file
                                    :datastar-js        ""
                                    :audit-out          (fn [_])})
                  bridge (tcp-bridge ui)]
              (try
                (is (= {:state :failed :reason :missing_file}
                       (get-in sys [:http :ctx :connectors :status :google])))
                (let [resp (get-connectors (:url bridge) "casey@example.test")]
                  (is (= 503 (:status resp)))
                  (assert-json-no-store! resp)
                  (is (= {:version 1 :error "unavailable"} (parse-json resp)))
                  (is (= 200 (:status (http-req (:url bridge) :get "/"
                                                :headers {"Tailscale-User-Login" "casey@example.test"}))))
                  (is (not (str/includes? (str log) "GOCSPX-DISCOVERY-TEST-SECRET"))))
                (finally
                  ((:stop bridge))
                  (main/stop! sys)))))))

      (testing "malformed Google credential file answers 503 unavailable without leaking secrets"
        (with-captured-err
          (fn [log]
            (let [sys (main/start! {:db                 db
                                    :socket             decide
                                    :ui-socket          ui
                                    :members            members-file
                                    :google-origin      fake-google/origin
                                    :google-client-file bad-client-file
                                    :datastar-js        ""
                                    :audit-out          (fn [_])})
                  bridge (tcp-bridge ui)]
              (try
                (is (= {:state :failed :reason :invalid_json}
                       (get-in sys [:http :ctx :connectors :status :google])))
                (let [resp (get-connectors (:url bridge) "casey@example.test")]
                  (is (= 503 (:status resp)))
                  (assert-json-no-store! resp)
                  (is (= {:version 1 :error "unavailable"} (parse-json resp)))
                  (is (= 200 (:status (http-req (:url bridge) :get "/"
                                                :headers {"Tailscale-User-Login" "casey@example.test"}))))
                  (is (not (str/includes? (str log) "GOCSPX-DISCOVERY-BAD-SENTINEL")))
                  (is (not (str/includes? (str log) "GOCSPX-DISCOVERY-TEST-SECRET"))))
                (finally
                  ((:stop bridge))
                  (main/stop! sys)))))))

      (testing "successful recovery after credential fix restores seeded links with zero provider calls"
        (with-redefs [oauth/google-endpoints (:endpoints google)]
          (let [sys (main/start! {:db                   db
                                  :socket               decide
                                  :ui-socket            ui
                                  :setup-socket         setup-sock
                                  :setup-peer-user      me
                                  :members              members-file
                                  :google-origin        fake-google/origin
                                  :google-client-file   google-client-file
                                  :google-consent       false
                                  :swamp-url            (str "http://127.0.0.1:" swamp-port)
                                  :discovery-token-file disc-token-file
                                  :datastar-js          ""
                                  :audit-out            (fn [_])})
                bridge (tcp-bridge ui)]
            (try
              (is (= :running (get-in sys [:http :ctx :connectors :status :google :state])))
              (is (= :running (get-in sys [:http :ctx :connectors :status :discovery :state])))
              (let [casey-resp (get-connectors (:url bridge) "casey@example.test")
                    viki-resp (get-connectors (:url bridge) "viki@example.test")
                    [casey-expect viki-expect] (map :expect (world/fixture "broker-discovery"))]
                (is (= 200 (:status casey-resp)))
                (is (= 200 (:status viki-resp)))
                (assert-json-no-store! casey-resp)
                (assert-json-no-store! viki-resp)
                (is (= casey-expect (parse-json casey-resp)))
                (is (= viki-expect (parse-json viki-resp)))
                (is (empty? (mapcat #(fake-google/calls google %) [:exchange :refresh :revoke :certs]))
                    "discovery never calls Google")
                (is (zero? @swamp-hits) "discovery never calls Swamp"))
              (finally
                ((:stop bridge))
                (main/stop! sys))))))
      (finally
        (some-> (http-kit/server-stop! swamp-srv {:timeout 1000}) deref)
        (fake-google/stop! google)
        (fs/delete-tree dir)))))
