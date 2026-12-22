(ns ts-broker.runtime-test
  (:require
   [babashka.classpath :as cp]
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [babashka.http-client :as http-client]
   [babashka.process :as process]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [org.httpkit.server :as http-kit]
   [ts-broker.authorize]
   [ts-broker.connections]
   [ts-broker.contract-world :as world]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.discovery :as discovery]
   [ts-broker.fake-connect :as fake-connect]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.listener :as listener]
   [ts-broker.main :as main]
   [ts-broker.oauth :as oauth]
   [ts-broker.runtime :as runtime]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io BufferedReader InputStreamReader StringWriter]
   [java.net InetSocketAddress StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels ServerSocketChannel SocketChannel]
   [java.nio.charset StandardCharsets]
   [java.nio.file Files Path]
   [java.time Instant]
   [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:private me (System/getProperty "user.name"))

(def ^:private overlay (world/fixture "transport-world"))

(def ^:private transport-world (assoc world/world :calendars (:calendars overlay)))

(def ^:private casey-def (first (:definitions world/world)))

(def ^:private base-sim (Instant/parse (:now overlay)))

(def ^:private google-client-id-sentinel "client-1.apps.googleusercontent.com")
(def ^:private google-client-secret-sentinel "fake-client-secret")
(def ^:private discovery-token-sentinel "swamp-setup-secret-sentinel-987654321")
(def ^:private evil-secret-sentinel "GOCSPX-DO-NOT-LOG-SENTINEL-777")
(def ^:private evil-discovery-sentinel "swamp-token-DO-NOT-LOG-SENTINEL-888")

(defn- write-members! [dir]
  (let [p (str (fs/path dir "members.json"))]
    (spit p (json/generate-string {"members"     (:logins world/world)
                                   "admins"      (:admins world/world)
                                   "definitions" (:definitions world/world)}))
    p))

(def ^:private casey-acct "acct_caseypersonalaaaaaaaaaaaaa")
(def ^:private casey-cal "cal_familyaaaaaaaaaaaaaaaaaaaa")
(def ^:private casey-sub "100000000000000000001")

(defn- write-google-client!
  ([dir] (write-google-client! dir {}))
  ([dir {:keys [filename client-id client-secret redirect-uris extra-web]
         :or   {filename      "google-client.json"
                client-id     google-client-id-sentinel
                client-secret google-client-secret-sentinel
                redirect-uris [(str fake-google/origin "/oauth/google/callback")]}}]
   (let [p (str (fs/path dir filename))]
     (spit p (json/generate-string
              {"web" (merge {"client_id"                   client-id
                             "project_id"                  "synthetic-ward-project"
                             "auth_uri"                    "http://127.0.0.1:1/ignored-auth"
                             "token_uri"                   "http://127.0.0.1:1/ignored-token"
                             "auth_provider_x509_cert_url" "http://127.0.0.1:1/ignored-certs"
                             "client_secret"               client-secret
                             "redirect_uris"               redirect-uris}
                            extra-web)}))
     p)))

(defn- write-file! [dir name content]
  (let [p (str (fs/path dir name))]
    (spit p content)
    p))

(defn- seed-google! [google]
  (doseq [[sub {:keys [credentialHandle scopes working]}] (:connections transport-world)
          :when working]
    (fake-google/grant! google (name sub) scopes credentialHandle))
  (fake-google/script! google :access #(get-in overlay [:tokens (keyword %) :bearer])))

(defn- uds-exchange
  "Sends one JSON line to unix socket `path` and returns the parsed JSON
  response line (with keyword keys) or nil."
  [path payload]
  (with-open [ch (doto (SocketChannel/open StandardProtocolFamily/UNIX)
                   (.connect (UnixDomainSocketAddress/of ^String path)))
              in (BufferedReader. (InputStreamReader. (Channels/newInputStream ch) StandardCharsets/UTF_8))]
    (let [line (str (if (string? payload) payload (json/generate-string payload)) "\n")]
      (.write ch (ByteBuffer/wrap (.getBytes line StandardCharsets/UTF_8)))
      (some-> (.readLine in) (json/parse-string true)))))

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

(defn- tcp-bridge [path]
  (let [srv (doto (ServerSocketChannel/open)
              (.bind (InetSocketAddress. "127.0.0.1" 0)))
        upstream (UnixDomainSocketAddress/of ^String path)]
    (future
      (loop []
        (when-let [tcp (try (.accept srv) (catch Exception _ nil))]
          (let [uds (SocketChannel/open StandardProtocolFamily/UNIX)]
            (.connect uds upstream)
            (let [up (pump tcp uds)
                  down (pump uds tcp)]
              (future @up @down (.close tcp) (.close uds))))
          (recur))))
    {:url  (str "http://127.0.0.1:" (.getPort ^InetSocketAddress (.getLocalAddress srv)))
     :stop #(.close srv)}))

(def ^:private http1 (http-client/client {:version :http1.1}))

(defn- ui-get [base path login]
  (http-client/request {:client  http1
                        :method  :get
                        :uri     (str base path)
                        :headers (cond-> {} login (assoc "Tailscale-User-Login" login))
                        :throw   false
                        :timeout 5000}))

(defn- start-fake-swamp!
  "Starts a loopback HTTP/1.1 fake Swamp MCP server that records calls,
  checks `expected-token`, and optionally delivers a setup report over
  `setup-socket`."
  [expected-token setup-socket]
  (let [calls (atom [])
        report-done (promise)
        handler (fn [{:keys [uri request-method headers body]}]
                  (let [raw (some-> body slurp)
                        parsed (try (json/parse-string raw) (catch Exception _ nil))
                        auth (get headers "authorization")
                        args (get-in parsed ["params" "arguments"])]
                    (swap! calls conj {:method request-method :uri uri :auth auth :args args})
                    (if (and (= :post request-method)
                             (= "/mcp" uri)
                             (= (str "Bearer " expected-token) auth))
                      (do
                        (when setup-socket
                          (future
                            (let [inputs (get args "inputs")
                                  reply (uds-exchange setup-socket
                                                      {"v"          1
                                                       "op"         "report"
                                                       "definition" {:id (:id casey-def) :name (:name casey-def)}
                                                       "member"     "casey"
                                                       "accountId"  (get inputs "accountId")
                                                       "setup"      (get inputs "setup")
                                                       "complete"   true
                                                       "calendars"  [{"providerId" "primary-casey@example.test"
                                                                      "summary"    "primary-casey@example.test"
                                                                      "accessRole" "owner"}
                                                                     {"providerId" "family-cal@group.calendar.example.test"
                                                                      "summary"    "Family"
                                                                      "accessRole" "writer"}]})]
                              (deliver report-done reply))))
                        {:status  200
                         :headers {"Content-Type" "application/json"}
                         :body    (json/generate-string
                                   {"jsonrpc" "2.0"
                                    "id"      1
                                    "result"  {"isError"           false
                                               "structuredContent" {"runId" "run-synthetic-1"}}})})
                      {:status 401 :headers {"Content-Type" "application/json"} :body "{\"error\":\"unauthorized\"}"})))
        srv (http-kit/run-server handler {:ip "127.0.0.1" :port 0 :legacy-return-value? false})]
    {:url         (str "http://127.0.0.1:" (http-kit/server-port srv))
     :calls       calls
     :report-done report-done
     :stop        #(some-> (http-kit/server-stop! srv {:timeout 1000}) deref)}))

(defn- with-captured-err [f]
  (let [log (StringWriter.)
        prev *err*]
    (alter-var-root #'*err* (constantly log))
    (try
      (binding [*err* log]
        (f log))
      (finally
        (alter-var-root #'*err* (constantly prev))))))

(defn- seed-static-credential! [st]
  (store/write! st {:command    :credential/create
                    :actor      "casey@example.test"
                    :credential {:name        "BRK_STATIC01"
                                 :vault       "vlt-1"
                                 :item        "itm-1"
                                 :field       "credential"
                                 :vault-title "Agents"
                                 :item-title  "Static API"
                                 :field-label "credential"
                                 :header      "Authorization"
                                 :hosts       ["api.example.com"]}})
  (store/write! st {:command     :assignment/assign
                    :credentials ["BRK_STATIC01"]
                    :subjects    ["group:agents"]
                    :mode        "inject"
                    :approval    "auto"
                    :actor       "casey@example.test"}))

(def ^:private static-decide-request
  {:op "decide" :identity "tag:t3-alice" :node "t3-alice" :groups ["agents"]
   :modes ["inject"] :credential "BRK_STATIC01" :host "api.example.com"
   :header "Authorization" :mode "inject"})

(defn- db-and-wal-bytes [db-path]
  (let [parts (for [suffix ["" "-wal" "-shm"]
                    :let [p (Path/of (str db-path suffix) (into-array String []))]
                    :when (Files/exists p (into-array java.nio.file.LinkOption []))]
                (String. (Files/readAllBytes p) StandardCharsets/ISO_8859_1))]
    (str/join "\n" parts)))

(deftest default-off-preserves-decide-ui-and-static-credentials
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-default"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        members (write-members! dir)
        fake-c (fake-connect/start!)
        token-file (write-file! dir "connect-token" fake-connect/token)]
    (try
      (let [sys (main/start! {:db                 db
                              :socket             decide
                              :ui-socket          ui
                              :members            members
                              :connect-url        (:url fake-c)
                              :connect-token-file token-file
                              :datastar-js        "// synthetic datastar"
                              :audit-out          (fn [_])})
            bridge (tcp-bridge ui)]
        (try
          (is (= {:enabled?           false
                  :google-configured? false
                  :consent-enabled?   false
                  :definitions        (set (map (juxt :id :name :member) (:definitions world/world)))
                  :coordinator        nil
                  :setup-registry     nil
                  :discovery          nil
                  :status             {:google    {:state :disabled}
                                       :connector {:state :disabled}
                                       :setup     {:state :disabled}
                                       :discovery {:state :disabled}
                                       :authorize {:state :disabled}}}
                 (get-in sys [:http :ctx :connectors])))
          (seed-static-credential! (:store sys))
          (is (= {:decision "allow"
                  :approval nil
                  :secret   {:vault "vlt-1" :item "itm-1" :field "credential"}
                  :inject   {:header "Authorization"}}
                 (uds-exchange decide static-decide-request)))
          (is (= [200 200 200 403 404 404]
                 (mapv #(:status (ui-get (:url bridge) %1 %2))
                       ["/" "/accounts/google" "/admin" "/admin" "/api/v1/connectors" "/oauth/google/callback"]
                       ["casey@example.test" "viki@example.test" "casey@example.test"
                        "viki@example.test" "casey@example.test" "casey@example.test"])))
          (finally
            ((:stop bridge))
            (is (nil? (main/stop! sys)))
            (is (nil? (main/stop! sys)) "second stop is an idempotent no-op")))
        (is (= [false false] [(fs/exists? decide) (fs/exists? ui)])))
      (finally
        ((:stop fake-c))
        (fs/delete-tree dir)))))

(deftest cli-spec-forbids-provider-overrides-and-inline-secrets
  (is (= {:connector-peer-user "household-swamp"
          :setup-peer-user     "household-swamp"
          :authorize-peer-user "ts-egress"
          :google-consent      false}
         (select-keys (cli/parse-opts [] {:spec main/spec :restrict (keys main/spec)})
                      [:connector-peer-user :setup-peer-user :authorize-peer-user :google-consent])))
  (doseq [flag ["--google-endpoints" "--google-token-url" "--google-revoke-url"
                "--google-certs-url" "--google-client-secret" "--discovery-token" "--swamp-token"]]
    (is (= :restrict
           (:cause (ex-data (try
                              (cli/parse-opts [flag "x"] {:spec main/spec :restrict (keys main/spec)})
                              nil
                              (catch clojure.lang.ExceptionInfo e e)))))
        flag))
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-no-override"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        client-file (write-google-client! dir)]
    (try
      (let [sys (main/start! {:db                 db
                              :socket             decide
                              :ui-socket          ui
                              :google-origin      fake-google/origin
                              :google-client-file client-file
                              :endpoints          {:token "http://127.0.0.1:1/t" :revoke "http://127.0.0.1:1/r" :certs "http://127.0.0.1:1/c"}
                              :oauth-endpoints    {:token "http://127.0.0.1:1/t" :revoke "http://127.0.0.1:1/r" :certs "http://127.0.0.1:1/c"}
                              :datastar-js        ""
                              :audit-out          (fn [_])})]
        (try
          (is (= oauth/google-endpoints (get-in sys [:connectors :oauth :endpoints]))
              "production startup ignores JSON endpoint URIs and any caller override key")
          (is (= false (get-in sys [:http :ctx :connectors :consent-enabled?])))
          (finally
            (main/stop! sys))))
      (let [sys (main/start! {:db                 db
                              :socket             decide
                              :ui-socket          ui
                              :google-origin      fake-google/origin
                              :google-client-file client-file
                              :google-consent     true
                              :datastar-js        ""
                              :audit-out          (fn [_])})]
        (try
          (let [handoff (get-in sys [:http :ctx :connectors])
                started (coordinator/start-consent! (:coordinator handoff)
                                                    {:member "casey" :intent "add"})]
            (is (= true (:consent-enabled? handoff)))
            (is (str/starts-with? (:location started) oauth/authorization-endpoint))
            (is (= 600 (:max-age started))))
          (finally
            (main/stop! sys))))
      (finally
        (fs/delete-tree dir)))))

(deftest canonical-google-web-json-validation-and-secret-hygiene
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-google-json"})
        valid-file (write-google-client! dir)
        installed-file (write-file! dir "installed.json"
                                    (json/generate-string {"installed" {"client_id"     "cid"
                                                                        "client_secret" evil-secret-sentinel
                                                                        "redirect_uris" [(str fake-google/origin "/oauth/google/callback")]}}))
        malformed-file (write-file! dir "malformed.json"
                                    (str "{\"web\":{\"client_secret\":\"" evil-secret-sentinel "\","))
        dup-key-file (write-file! dir "dup.json"
                                  (str "{\"web\":{\"client_id\":\"a\",\"client_id\":\"b\",\"client_secret\":\"" evil-secret-sentinel
                                       "\",\"redirect_uris\":[\"" fake-google/origin "/oauth/google/callback\"]}}"))
        wrong-redirect-file (write-google-client! dir {:filename      "wrong-redirect.json"
                                                       :client-secret evil-secret-sentinel
                                                       :redirect-uris [(str fake-google/origin "/oauth/google/callback/")]})
        blank-secret-file (write-google-client! dir {:filename      "blank-secret.json"
                                                     :client-secret "   "})
        oversized-file (write-file! dir "big.json" (apply str (repeat 70000 "a")))
        bad-utf8-path (fs/path dir "bad-utf8.json")
        _ (Files/write bad-utf8-path (byte-array (map unchecked-byte [0x7b 0xff 0xfe 0x7d])) (into-array java.nio.file.OpenOption []))]
    (try
      (let [{:keys [client error]} (runtime/load-google-client {:google-origin      fake-google/origin
                                                                :google-client-file valid-file})]
        (is (nil? error))
        (is (= {:client-id    google-client-id-sentinel
                :redirect-uri (str fake-google/origin "/oauth/google/callback")
                :endpoints    oauth/google-endpoints
                :secret-str   "#<secret>"}
               {:client-id    (:client-id client)
                :redirect-uri (:redirect-uri client)
                :endpoints    (:endpoints client)
                :secret-str   (str (:client-secret client))})))
      (doseq [[expected opts]
              [[:invalid_origin {:google-origin "http://moot-broker.example.ts.net" :google-client-file valid-file}]
               [:invalid_origin {:google-origin "https://moot-broker.example.ts.net:8443" :google-client-file valid-file}]
               [:invalid_origin {:google-origin "https://moot-broker..ts.net" :google-client-file valid-file}]
               [:missing_file {:google-origin fake-google/origin :google-client-file (str (fs/path dir "absent.json"))}]
               [:unreadable {:google-origin fake-google/origin :google-client-file (str dir)}]
               [:too_large {:google-origin fake-google/origin :google-client-file oversized-file}]
               [:invalid_utf8 {:google-origin fake-google/origin :google-client-file (str bad-utf8-path)}]
               [:invalid_json {:google-origin fake-google/origin :google-client-file malformed-file}]
               [:invalid_json {:google-origin fake-google/origin :google-client-file dup-key-file}]
               [:missing_web {:google-origin fake-google/origin :google-client-file installed-file}]
               [:invalid_credentials {:google-origin fake-google/origin :google-client-file blank-secret-file}]
               [:redirect_mismatch {:google-origin fake-google/origin :google-client-file wrong-redirect-file}]]]
        (let [res (runtime/load-google-client opts)]
          (is (= {:error expected} res) (pr-str expected opts))
          (is (not (str/includes? (pr-str res) evil-secret-sentinel)))))
      (finally
        (fs/delete-tree dir)))))

(deftest wires-all-connector-subsystems-through-main-start-with-synthetic-fixtures
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-wired"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        conn-sock (str (fs/path dir "connector.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        auth-sock (str (fs/path dir "authorize.sock"))
        members (write-members! dir)
        client-file (write-google-client! dir)
        disc-token-file (write-file! dir "swamp-setup-token" (str discovery-token-sentinel "\n"))
        clock #(-> base-sim (.plusSeconds 1))
        audits (atom [])
        google (fake-google/start! :clock clock)
        swamp (start-fake-swamp! discovery-token-sentinel setup-sock)]
    (try
      (let [init-st (store/start! db {:audit-out (fn [_]) :clock clock})]
        (store/stop! init-st))
      (world/seed! db transport-world)
      (seed-google! google)
      (with-captured-err
        (fn [log]
          (with-redefs [oauth/google-endpoints (:endpoints google)]
            (let [sys (main/start! {:db                   db
                                    :socket               decide
                                    :ui-socket            ui
                                    :members              members
                                    :connector-socket     conn-sock
                                    :connector-peer-user  me
                                    :setup-socket         setup-sock
                                    :setup-peer-user      me
                                    :authorize-socket     auth-sock
                                    :authorize-peer-user  me
                                    :google-origin        fake-google/origin
                                    :google-client-file   client-file
                                    :swamp-url            (:url swamp)
                                    :discovery-token-file disc-token-file
                                    :clock                clock
                                    :datastar-js          ""
                                    :audit-out            #(swap! audits conj %)})
                  handoff (get-in sys [:http :ctx :connectors])]
              (try
                (testing "handoff exposes live subsystems without raw sockets or secrets"
                  (is (= {:enabled?           true
                          :google-configured? true
                          :consent-enabled?   false
                          :coordinator?       true
                          :registry?          true
                          :discovery?         true
                          :status             {:google    {:state :running :consent? false}
                                               :connector {:state :running}
                                               :setup     {:state :running}
                                               :discovery {:state :running}
                                               :authorize {:state :running}}}
                         {:enabled?           (:enabled? handoff)
                          :google-configured? (:google-configured? handoff)
                          :consent-enabled?   (:consent-enabled? handoff)
                          :coordinator?       (some? (:coordinator handoff))
                          :registry?          (some? (:setup-registry handoff))
                          :discovery?         (some? (:discovery handoff))
                          :status             (:status handoff)}))
                  (is (= {:error "consent_disabled"}
                         (coordinator/start-consent! (:coordinator handoff)
                                                     {:member "casey" :intent "add"}))))

                (testing "socket file modes match contract"
                  (is (= ["rw-rw----" "rw-rw----" "rw-rw----" "rw-rw----" "rw-------"]
                         (mapv #(fs/posix->str (fs/posix-file-permissions %))
                               [decide conn-sock setup-sock auth-sock ui]))))

                (testing "read-only connector socket answers with reviewed definitions"
                  (is (= {:v 1 :ok true :configured true
                          :accounts {:connected 3 :reconnect_required 0 :disabled 0}}
                         (uds-exchange conn-sock {:v 1 :op "status" :member "casey"
                                                  :definition (select-keys casey-def [:id :name])})))
                  (is (= {:v 1 :ok false :error "definition"}
                         (uds-exchange conn-sock {:v 1 :op "status" :member "viki"
                                                  :definition (select-keys casey-def [:id :name])}))))

                (testing "discovery starter, authorize.sock setup check, and setup.sock share one live registry"
                  (let [open-session (setup/open! (:setup-registry handoff) "casey" casey-acct)
                        setup-allow (uds-exchange auth-sock
                                                  {:op         "connector-authorize"
                                                   :operation  "calendar.calendarList.list"
                                                   :access     "setup"
                                                   :definition (select-keys casey-def [:id :name])
                                                   :member     "casey"
                                                   :accountId  casey-acct
                                                   :calendarId nil
                                                   :setup      (:setup open-session)})]
                    (is (= {:decision "allow"
                            :bearer   (get-in overlay [:tokens (keyword casey-sub) :bearer])
                            :resource nil}
                           setup-allow))
                    (let [started (discovery/start! (:discovery handoff) "casey" casey-acct)
                          report-reply (deref (:report-done swamp) 5000 ::timeout)]
                      (is (string? (:setup started)))
                      (is (= {:v 1 :ok true :state "reported" :count 2} report-reply))
                      (let [picker (setup/picker-state (setup/session (:setup-registry handoff) "casey" (:setup started)))]
                        (is (= "reported" (get picker "state")))
                        (is (= ["Unnamed calendar" "Family"]
                               (mapv #(get % "name") (get picker "candidates")))))
                      (is (= {:decision "deny" :reason "setup"}
                             (uds-exchange auth-sock
                                           {:op         "connector-authorize"
                                            :operation  "calendar.calendarList.list"
                                            :access     "setup"
                                            :definition (select-keys casey-def [:id :name])
                                            :member     "casey"
                                            :accountId  casey-acct
                                            :calendarId nil
                                            :setup      (:setup started)}))
                          "consumed setup session is denied on authorize.sock")
                      (is (= (str "Bearer " discovery-token-sentinel)
                             (:auth (first @(:calls swamp))))))))

                (testing "authorization socket authorizes events with bearer and sanitized audit"
                  (let [expected-bearer (get-in overlay [:tokens (keyword casey-sub) :bearer])
                        expected-google-cal (get-in overlay [:calendars (keyword casey-cal)])
                        ans (uds-exchange auth-sock
                                          {:op         "connector-authorize"
                                           :operation  "calendar.events.list"
                                           :access     "read"
                                           :definition (select-keys casey-def [:id :name])
                                           :member     "casey"
                                           :accountId  casey-acct
                                           :calendarId casey-cal
                                           :setup      nil})]
                    (is (= {:decision "allow" :bearer expected-bearer :resource expected-google-cal} ans))
                    (seed-static-credential! (:store sys))
                    (is (= "allow" (:decision (uds-exchange decide static-decide-request))))
                    (let [auth-audits (filter #(= "authorization" (:kind %)) @audits)
                          stored-auth (first (store/read (:store sys) #(store/audit % {:kind "authorization"} 50)))]
                      (is (= 3 (count auth-audits)))
                      (is (= {:operation  "calendar.events.list"
                              :definition (:name casey-def)
                              :member     "casey"
                              :accountId  casey-acct
                              :calendarId casey-cal
                              :decision   "allow"
                              :reason     nil
                              :delivery   "frame_written"}
                             (:detail stored-auth))))
                    (testing "secret sentinels stay out of logs, handoff, audits, and SQLite DB/WAL"
                      (let [bearer-sentinel expected-bearer
                            all-audits (json/generate-string @audits)
                            log-text (str log)
                            handoff-text (pr-str (select-keys handoff [:enabled? :google-configured? :consent-enabled? :definitions :status]))
                            db-text (db-and-wal-bytes db)]
                        (doseq [s [google-client-secret-sentinel discovery-token-sentinel bearer-sentinel expected-google-cal]]
                          (is (not (str/includes? log-text s)) (str "log leaked " s))
                          (is (not (str/includes? handoff-text s)) (str "handoff leaked " s))
                          (is (not (str/includes? all-audits s)) (str "audit leaked " s)))
                        (doseq [s [google-client-secret-sentinel discovery-token-sentinel bearer-sentinel]]
                          (is (not (str/includes? db-text s)) (str "db/wal leaked " s)))))))
                (finally
                  (main/stop! sys)))))))
      (finally
        ((:stop swamp))
        (fake-google/stop! google)
        (fs/delete-tree dir)))))

(deftest default-exact-peers-reject-foreign-caller-on-all-three-sockets
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-peers"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        conn-sock (str (fs/path dir "connector.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        auth-sock (str (fs/path dir "authorize.sock"))
        members (write-members! dir)
        client-file (write-google-client! dir)
        audits (atom [])]
    (try
      (with-captured-err
        (fn [_log]
          (let [sys (main/start! {:db                 db
                                  :socket             decide
                                  :ui-socket          ui
                                  :members            members
                                  :connector-socket   conn-sock
                                  :setup-socket       setup-sock
                                  :authorize-socket   auth-sock
                                  :google-origin      fake-google/origin
                                  :google-client-file client-file
                                  :datastar-js        ""
                                  :audit-out          #(swap! audits conj %)})]
            (try
              (is (= {:v 1 :ok false :error "peer"}
                     (uds-exchange conn-sock {:v 1 :op "status" :member "casey"
                                              :definition (select-keys casey-def [:id :name])})))
              (is (= {:v 1 :ok false :error "peer"}
                     (uds-exchange setup-sock {:v 1 :op "report"})))
              (is (= {:decision "deny" :reason "peer"}
                     (uds-exchange auth-sock {:op "connector-authorize"})))
              (finally
                (main/stop! sys))))))
      (finally
        (fs/delete-tree dir)))))

(deftest optional-credential-and-socket-failures-fail-closed-and-preserve-core
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-fail-closed"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        conn-sock (str (fs/path dir "connector.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        auth-sock (str (fs/path dir "authorize.sock"))
        bad-sock (str (fs/path dir "no-such-dir" "broken.sock"))
        symlink-dir (fs/path dir "sym")
        _ (Files/createSymbolicLink symlink-dir dir (into-array java.nio.file.attribute.FileAttribute []))
        colliding-decide (str (fs/path symlink-dir "decide.sock"))
        members (write-members! dir)
        bad-google-file (write-file! dir "bad-google.json"
                                     (str "{\"web\":{\"client_secret\":\"" evil-secret-sentinel "\","))
        valid-google-file (write-google-client! dir)
        shared-token-link (fs/path dir "shared-link")
        _ (Files/createSymbolicLink shared-token-link (Path/of valid-google-file (into-array String []))
                                    (into-array java.nio.file.attribute.FileAttribute []))
        bad-disc-token (write-file! dir "bad-disc-token" (str "bad token " evil-discovery-sentinel "\n"))]
    (try
      (testing "bad Google credential fails closed on google+authorize while keeping decide, UI, and connector.sock"
        (with-captured-err
          (fn [log]
            (let [sys (main/start! {:db                   db
                                    :socket               decide
                                    :ui-socket            ui
                                    :members              members
                                    :connector-socket     conn-sock
                                    :connector-peer-user  me
                                    :authorize-socket     auth-sock
                                    :authorize-peer-user  me
                                    :google-origin        fake-google/origin
                                    :google-client-file   bad-google-file
                                    :google-consent       true
                                    :swamp-url            "http://127.0.0.1:19999"
                                    :discovery-token-file bad-disc-token
                                    :datastar-js          ""
                                    :audit-out            (fn [_])})
                  handoff (get-in sys [:http :ctx :connectors])
                  bridge (tcp-bridge ui)]
              (try
                (is (= {:google-configured? false
                        :consent-enabled?   false
                        :coordinator        nil
                        :discovery          nil
                        :status             {:google    {:state :failed :reason :invalid_json}
                                             :connector {:state :running}
                                             :setup     {:state :disabled}
                                             :discovery {:state :failed :reason :setup_socket_unavailable}
                                             :authorize {:state :failed :reason :google_unconfigured}}}
                       (select-keys handoff [:google-configured? :consent-enabled? :coordinator :discovery :status])))
                (is (not (fs/exists? auth-sock)) "authorize socket is not bound when Google client fails")
                (is (= {:v 1 :ok true :configured false
                        :accounts {:connected 0 :reconnect_required 0 :disabled 0}}
                       (uds-exchange conn-sock {:v 1 :op "status" :member "casey"
                                                :definition (select-keys casey-def [:id :name])})))
                (seed-static-credential! (:store sys))
                (is (= "allow" (:decision (uds-exchange decide static-decide-request))))
                (is (= 200 (:status (ui-get (:url bridge) "/" "casey@example.test"))))
                (let [log-text (str log)]
                  (is (not (str/includes? log-text evil-secret-sentinel)))
                  (is (not (str/includes? log-text evil-discovery-sentinel))))
                (finally
                  ((:stop bridge))
                  (main/stop! sys)))))))

      (testing "socket collision (via symlink), missing parent dir, and shared credential file fail closed without touching decide.sock"
        (with-captured-err
          (fn [log]
            (let [sys (main/start! {:db                   db
                                    :socket               decide
                                    :ui-socket            ui
                                    :members              members
                                    :connector-socket     colliding-decide
                                    :connector-peer-user  me
                                    :setup-socket         setup-sock
                                    :setup-peer-user      me
                                    :authorize-socket     bad-sock
                                    :authorize-peer-user  me
                                    :google-origin        fake-google/origin
                                    :google-client-file   valid-google-file
                                    :swamp-url            "http://127.0.0.1:19999"
                                    :discovery-token-file (str shared-token-link)
                                    :datastar-js          ""
                                    :audit-out            (fn [_])})
                  handoff (get-in sys [:http :ctx :connectors])]
              (try
                (is (= {:google    {:state :running :consent? false}
                        :connector {:state :failed :reason :socket_collision}
                        :setup     {:state :running}
                        :discovery {:state :failed :reason :shared_credential_file}
                        :authorize {:state :failed :reason :bind_failed}}
                       (:status handoff)))
                (is (= "allow" (:decision (uds-exchange decide static-decide-request)))
                    "decide.sock stays intact when connector socket collides with it")
                (is (not (str/includes? (str log) google-client-secret-sentinel)))
                (finally
                  (main/stop! sys)))))))
      (finally
        (fs/delete-tree dir)))))

(deftest partial-startup-failure-cleans-up-sockets-and-store
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-partial"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        bad-ui (str (fs/path dir "missing-parent" "ui.sock"))
        good-ui (str (fs/path dir "ui.sock"))
        conn-sock (str (fs/path dir "connector.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        auth-sock (str (fs/path dir "authorize.sock"))
        members (write-members! dir)
        client-file (write-google-client! dir)
        disc-token-file (write-file! dir "swamp-token" discovery-token-sentinel)]
    (try
      (is (thrown? Exception
                   (main/start! {:db                   db
                                 :socket               decide
                                 :ui-socket            bad-ui
                                 :members              members
                                 :connector-socket     conn-sock
                                 :connector-peer-user  me
                                 :setup-socket         setup-sock
                                 :setup-peer-user      me
                                 :authorize-socket     auth-sock
                                 :authorize-peer-user  me
                                 :google-origin        fake-google/origin
                                 :google-client-file   client-file
                                 :swamp-url            "http://127.0.0.1:19999"
                                 :discovery-token-file disc-token-file
                                 :datastar-js          ""
                                 :audit-out            (fn [_])})))
      (is (= [false false false false]
             (mapv fs/exists? [decide conn-sock setup-sock auth-sock]))
          "partial startup rollback removes every bound socket")
      (let [sys (main/start! {:db                 db
                              :socket             decide
                              :ui-socket          good-ui
                              :members            members
                              :connector-socket   conn-sock
                              :connector-peer-user me
                              :datastar-js        ""
                              :audit-out          (fn [_])})]
        (try
          (is (= {:v 1 :ok true :configured false
                  :accounts {:connected 0 :reconnect_required 0 :disabled 0}}
                 (uds-exchange conn-sock {:v 1 :op "status" :member "casey"
                                          :definition (select-keys casey-def [:id :name])})))
          (finally
            (main/stop! sys))))
      (finally
        (fs/delete-tree dir)))))

(defn- await-latch-uninterruptibly! [^CountDownLatch latch timeout-ms]
  (let [deadline-ns (+ (System/nanoTime) (* (long timeout-ms) 1000000))]
    (loop []
      (let [left-ns (- deadline-ns (System/nanoTime))]
        (if (not (pos? left-ns))
          false
          (let [done? (try
                        (.await latch left-ns TimeUnit/NANOSECONDS)
                        (catch InterruptedException _ :interrupted))]
            (if (= :interrupted done?)
              (recur)
              (boolean done?))))))))

(deftest incomplete-drain-fails-visibly-leaves-store-open-and-retries-cleanly
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-drain"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        conn-sock (str (fs/path dir "connector.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        auth-sock (str (fs/path dir "authorize.sock"))
        members (write-members! dir)
        client-file (write-google-client! dir)
        clock #(-> base-sim (.plusSeconds 1))
        google (fake-google/start! :clock clock)
        entered (CountDownLatch. 1)
        release (CountDownLatch. 1)]
    (try
      (let [init-st (store/start! db {:audit-out (fn [_]) :clock clock})]
        (store/stop! init-st))
      (world/seed! db transport-world)
      (seed-google! google)
      (with-redefs [oauth/google-endpoints (:endpoints google)]
        (testing "undrained authorize socket fails visibly, keeps registry and store open, and retries cleanly"
          (let [sys (main/start! {:db                  db
                                  :socket              decide
                                  :ui-socket           ui
                                  :members             members
                                  :connector-socket    conn-sock
                                  :connector-peer-user me
                                  :setup-socket        setup-sock
                                  :setup-peer-user     me
                                  :authorize-socket    auth-sock
                                  :authorize-peer-user me
                                  :google-origin       fake-google/origin
                                  :google-client-file  client-file
                                  :clock               clock
                                  :datastar-js         ""
                                  :audit-out           (fn [_])})]
            (try
              (with-redefs [ts-broker.authorize/authorize-request!
                            (fn [_owner _line]
                              (.countDown entered)
                              (await-latch-uninterruptibly! release 5000)
                              {:status :expired :answer nil})]
                (let [inflight (future
                                 (try
                                   (uds-exchange auth-sock
                                                 {:op         "connector-authorize"
                                                  :operation  "calendar.events.list"
                                                  :access     "read"
                                                  :definition (select-keys casey-def [:id :name])
                                                  :member     "casey"
                                                  :accountId  casey-acct
                                                  :calendarId casey-cal
                                                  :setup      nil})
                                   (catch Exception _ nil)))]
                  (is (.await entered 5 TimeUnit/SECONDS))
                  (let [ex (try
                             (main/stop! sys {:stop-timeout-ms 120})
                             nil
                             (catch clojure.lang.ExceptionInfo e e))]
                    (is (= ::listener/drain-timeout (:type (ex-data ex))))
                    (is (some #(= :authorize (:component %)) (:failures (ex-data ex))))
                    (is (= [false false false false]
                           (mapv fs/exists? [decide ui conn-sock setup-sock]))
                        "other listeners and UI still stopped while authorize remained undrained")
                    (is (not (.isShutdown ^java.util.concurrent.ScheduledExecutorService
                                          (get-in sys [:connectors :setup-registry :timer])))
                        "setup registry stays open while authorize work remains")
                    (is (vector? (store/read (:store sys) store/credentials))
                        "store stays open on incomplete drain"))
                  (.countDown release)
                  @inflight))
              (is (nil? (main/stop! sys {:stop-timeout-ms 5000}))
                  "retry completes drain and closes store")
              (is (not (fs/exists? auth-sock)))
              (is (.isTerminated ^java.util.concurrent.ScheduledExecutorService
                                 (get-in sys [:connectors :setup-registry :timer])))
              (is (nil? (main/stop! sys)) "subsequent stop is idempotent")
              (finally
                (.countDown release)
                (try (main/stop! sys {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

        (testing "single coordinator drain boundary failure also keeps setup registry and store open until retry"
          (let [sys (main/start! {:db                  db
                                  :socket              decide
                                  :ui-socket           ui
                                  :members             members
                                  :connector-socket    conn-sock
                                  :connector-peer-user me
                                  :setup-socket        setup-sock
                                  :setup-peer-user     me
                                  :authorize-socket    auth-sock
                                  :authorize-peer-user me
                                  :google-origin       fake-google/origin
                                  :google-client-file  client-file
                                  :clock               clock
                                  :datastar-js         ""
                                  :audit-out           (fn [_])})]
            (try
              (let [ex (with-redefs [ts-broker.runtime/drain-coordinator!
                                     (fn [_coord _opts failures]
                                       (swap! failures conj {:component :coordinator
                                                             :type      ::listener/drain-timeout}))]
                         (try
                           (main/stop! sys {:stop-timeout-ms 500})
                           nil
                           (catch clojure.lang.ExceptionInfo e e)))]
                (is (= ::listener/drain-timeout (:type (ex-data ex))))
                (is (= [{:component :coordinator :type ::listener/drain-timeout}]
                       (:failures (ex-data ex))))
                (is (not (.isShutdown ^java.util.concurrent.ScheduledExecutorService
                                      (get-in sys [:connectors :setup-registry :timer]))))
                (is (vector? (store/read (:store sys) store/credentials))))
              (is (nil? (main/stop! sys {:stop-timeout-ms 5000})))
              (is (.isTerminated ^java.util.concurrent.ScheduledExecutorService
                                 (get-in sys [:connectors :setup-registry :timer])))
              (finally
                (try (main/stop! sys {:stop-timeout-ms 2000}) (catch Exception _ nil)))))))
      (finally
        (fake-google/stop! google)
        (fs/delete-tree dir)))))

(deftest restart-replaces-stale-sockets-and-preserves-state
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-restart"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        conn-sock (str (fs/path dir "connector.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        auth-sock (str (fs/path dir "authorize.sock"))
        members (write-members! dir)
        client-file (write-google-client! dir)
        clock #(-> base-sim (.plusSeconds 1))
        google (fake-google/start! :clock clock)
        opts {:db                  db
              :socket              decide
              :ui-socket           ui
              :members             members
              :connector-socket    conn-sock
              :connector-peer-user me
              :setup-socket        setup-sock
              :setup-peer-user     me
              :authorize-socket    auth-sock
              :authorize-peer-user me
              :google-origin       fake-google/origin
              :google-client-file  client-file
              :clock               clock
              :datastar-js         ""
              :audit-out           (fn [_])}]
    (try
      (let [init-st (store/start! db {:audit-out (fn [_]) :clock clock})]
        (store/stop! init-st))
      (world/seed! db transport-world)
      (seed-google! google)
      (with-redefs [oauth/google-endpoints (:endpoints google)]
        (let [sys1 (main/start! opts)]
          (try
            (seed-static-credential! (:store sys1))
            (is (= "allow" (:decision (uds-exchange decide static-decide-request))))
            (is (= {:v 1 :ok true :configured true
                    :accounts {:connected 3 :reconnect_required 0 :disabled 0}}
                   (uds-exchange conn-sock {:v 1 :op "status" :member "casey"
                                            :definition (select-keys casey-def [:id :name])})))
            (finally
              (main/stop! sys1))))
        (is (every? #(not (fs/exists? %)) [decide ui conn-sock setup-sock auth-sock]))
        (doseq [p [decide ui conn-sock setup-sock auth-sock]]
          (spit p "stale"))
        (let [sys2 (main/start! opts)]
          (try
            (is (= "allow" (:decision (uds-exchange decide static-decide-request)))
                "persisted static credential and assignment survive restart")
            (is (= {:v 1 :ok true :configured true
                    :accounts {:connected 3 :reconnect_required 0 :disabled 0}}
                   (uds-exchange conn-sock {:v 1 :op "status" :member "casey"
                                            :definition (select-keys casey-def [:id :name])})))
            (is (= "allow"
                   (:decision (uds-exchange auth-sock
                                            {:op         "connector-authorize"
                                             :operation  "calendar.events.list"
                                             :access     "read"
                                             :definition (select-keys casey-def [:id :name])
                                             :member     "casey"
                                             :accountId  casey-acct
                                             :calendarId casey-cal
                                             :setup      nil}))))
            (finally
              (main/stop! sys2))))
        (is (every? #(not (fs/exists? %)) [decide ui conn-sock setup-sock auth-sock])))
      (finally
        (fake-google/stop! google)
        (fs/delete-tree dir)))))

(defn- wait-for-sockets [paths timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond
        (every? fs/exists? paths) true
        (>= (System/currentTimeMillis) deadline) false
        :else (do (Thread/sleep 25) (recur))))))

(deftest real-cli-subprocess-serve-and-sigterm-lifecycle
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-rt-cli"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        conn-sock (str (fs/path dir "connector.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        auth-sock (str (fs/path dir "authorize.sock"))
        datastar-file (write-file! dir "datastar.js" "// synthetic datastar")
        empty-bb-edn (write-file! dir "bb.edn" "{}\n")
        members (write-members! dir)
        client-file (write-google-client! dir)
        disc-token-file (write-file! dir "swamp-token" discovery-token-sentinel)
        bb-bin (.orElse (.command (.info (java.lang.ProcessHandle/current))) "bb")
        classpath (cp/get-classpath)
        bb-cmd (fn [args]
                 (into [bb-bin "--config" empty-bb-edn "--classpath" classpath "-m" "ts-broker.main"] args))
        env (assoc (into {} (System/getenv)) "TS_BROKER_DATASTAR" datastar-file)]
    (try
      (testing "CLI rejects provider override flag with exit code 2"
        (let [res @(process/process (bb-cmd ["serve" "--google-endpoints" "http://127.0.0.1:1"])
                                    {:out :string :err :string :extra-env env})]
          (is (= 2 (:exit res)))
          (is (str/includes? (:err res) "--google-endpoints"))))

      (testing "CLI serve starts all opted-in sockets, answers requests, and drains cleanly on SIGTERM"
        (let [proc (process/process (bb-cmd ["serve"
                                             "--db" db
                                             "--socket" decide
                                             "--ui-socket" ui
                                             "--members" members
                                             "--connector-socket" conn-sock
                                             "--connector-peer-user" me
                                             "--setup-socket" setup-sock
                                             "--setup-peer-user" me
                                             "--authorize-socket" auth-sock
                                             "--authorize-peer-user" me
                                             "--google-origin" fake-google/origin
                                             "--google-client-file" client-file
                                             "--swamp-url" "http://127.0.0.1:19999"
                                             "--discovery-token-file" disc-token-file])
                                    {:out :string :err :string :extra-env env})]
          (try
            (is (wait-for-sockets [decide ui conn-sock setup-sock auth-sock] 10000)
                "all sockets bound by real CLI subprocess")
            (is (= {:decision "deny" :reason "unknown"}
                   (uds-exchange decide static-decide-request)))
            (is (= {:v 1 :ok true :configured true
                    :accounts {:connected 0 :reconnect_required 0 :disabled 0}}
                   (uds-exchange conn-sock {:v 1 :op "status" :member "casey"
                                            :definition (select-keys casey-def [:id :name])})))
            (is (= {:v 1 :ok false :error "setup"}
                   (uds-exchange setup-sock {"v"          1
                                             "op"         "report"
                                             "definition" {:id (:id casey-def) :name (:name casey-def)}
                                             "member"     "casey"
                                             "accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                             "setup"      "stp_caseypersonalopenaaaaaaaa"
                                             "complete"   false
                                             "failure"    "provider"})))
            (is (= {:decision "deny" :reason "not_found"}
                   (uds-exchange auth-sock {:op         "connector-authorize"
                                            :operation  "calendar.events.list"
                                            :access     "read"
                                            :definition (select-keys casey-def [:id :name])
                                            :member     "casey"
                                            :accountId  "acct_caseypersonalaaaaaaaaaaaaa"
                                            :calendarId "cal_caseyfamilyaaaaaaaaaaaaaa"
                                            :setup      nil})))
            (finally
              (.destroy ^Process (:proc proc))))
          (let [res (deref proc 10000 ::timeout)]
            (is (not= ::timeout res) "process exited cleanly on SIGTERM")
            (is (every? #(not (fs/exists? %)) [decide ui conn-sock setup-sock auth-sock])
                "shutdown hook removed every socket file")
            (let [combined (str (:out res) "\n" (:err res))]
              (is (str/includes? combined "ts-broker: connectors google=running"))
              (is (not (str/includes? combined google-client-secret-sentinel)))
              (is (not (str/includes? combined discovery-token-sentinel)))))))
      (finally
        (fs/delete-tree dir)))))
