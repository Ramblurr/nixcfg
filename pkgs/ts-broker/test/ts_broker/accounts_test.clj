(ns ts-broker.accounts-test
  (:require
   [babashka.fs :as fs]
   [babashka.http-client :as http-client]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [ts-broker.accounts :as accounts]
   [ts-broker.actions]
   [ts-broker.connections :as connections]
   [ts-broker.contract-world :as world]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.discovery :as discovery]
   [ts-broker.domain :as domain]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.http :as http]
   [ts-broker.lib :as lib]
   [ts-broker.main :as main]
   [ts-broker.oauth :as oauth]
   [ts-broker.pages :as pages]
   [ts-broker.picker :as picker]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io BufferedReader ByteArrayOutputStream InputStream InputStreamReader StringWriter]
   [java.net InetAddress InetSocketAddress ServerSocket Socket StandardProtocolFamily URI URLDecoder URLEncoder UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels ServerSocketChannel SocketChannel]
   [java.nio.charset StandardCharsets]
   [java.time Duration Instant]
   [java.util.concurrent CountDownLatch Executors TimeUnit]))

(def ^:private client
  (http-client/client {:version :http1.1 :follow-redirects :never}))

(def ^:private world-members
  (http/parse-members
   (json/generate-string {"members"     (:logins world/world)
                          "admins"      (:admins world/world)
                          "definitions" (:definitions world/world)})))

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
      (binding [*err* w]
        (f w))
      (finally
        (alter-var-root #'*err* (constantly prev))))))

(defn- running-handoff
  ([coord consent?] (running-handoff coord consent? nil nil))
  ([coord consent? reg starter]
   {:enabled?           true
    :google-configured? true
    :consent-enabled?   (boolean consent?)
    :definitions        (:definitions world-members)
    :coordinator        coord
    :setup-registry     reg
    :discovery          starter
    :status             {:google    {:state :running :consent? (boolean consent?)}
                         :connector {:state :disabled}
                         :setup     {:state (if reg :running :disabled)}
                         :discovery {:state (if starter :running :disabled)}
                         :authorize {:state :disabled}}}))

(defn- failed-handoff []
  {:enabled?           true
   :google-configured? false
   :consent-enabled?   false
   :definitions        (:definitions world-members)
   :coordinator        nil
   :setup-registry     nil
   :discovery          nil
   :status             {:google {:state :failed :reason :invalid_json}}})

(defn- disabled-handoff []
  {:enabled?           false
   :google-configured? false
   :consent-enabled?   false
   :definitions        (:definitions world-members)
   :coordinator        nil
   :setup-registry     nil
   :discovery          nil
   :status             {:google {:state :disabled}}})

(defn- with-broker
  "Starts a broker UI server over a unix socket with fake Google, optional
  seeded `world-data`, `consent?`, `handoff-fn`, `coord-opts`, and `origin`.
  Passes `{:base :store :db :google :coord :audits :advance!}` to `f`."
  [{:keys [world-data consent? handoff-fn coord-opts origin store-opts]
    :or   {consent? true origin fake-google/origin}} f]
  (let [offset (atom Duration/ZERO)
        clock #(.plus (Instant/now) ^Duration @offset)
        dir (fs/create-temp-dir {:prefix "ts-broker-accounts-test"})
        db (str (fs/path dir "broker.db"))
        sock (str (fs/path dir "ui.sock"))
        audits (atom [])
        google (fake-google/start! :clock clock)
        st (store/start! db (merge {:audit-out #(swap! audits conj %) :clock clock} store-opts))]
    (when world-data
      (world/seed! db world-data))
    (let [coord (coordinator/coordinator st (fake-google/client google)
                                         (merge {:consent? consent? :clock clock} coord-opts))
          reg (when-not handoff-fn
                (setup/registry st (:definitions world-members) {:clock clock}))
          token-file (when reg
                       (let [p (str (fs/path dir "discovery-token"))]
                         (spit p "SYNTHETIC_WITH_BROKER_DISCOVERY_TOKEN\n")
                         p))
          starter (when reg
                    (discovery/starter reg {:swamp-url  "http://127.0.0.1:1"
                                            :token-file token-file}))
          handoff (if handoff-fn (handoff-fn coord) (running-handoff coord consent? reg starter))
          ctx (cond-> {:store      st
                       :clock      clock
                       :connectors handoff}
                origin (assoc :google-origin origin))
          srv (http/start! (merge (lib/routes 'ts-broker.accounts 'ts-broker.pages 'ts-broker.actions)
                                  {:socket      sock
                                   :ctx         ctx
                                   :css         (str pages/css "\n" picker/css)
                                   :datastar-js ""
                                   :members     world-members}))
          bridge (tcp-bridge sock)]
      (try
        (f {:base     (:url bridge)
            :store    st
            :db       db
            :google   google
            :coord    coord
            :audits   audits
            :clock    clock
            :advance! #(swap! offset (fn [^Duration d] (.plus d ^Duration %)))})
        (finally
          ((:stop bridge))
          (http/stop! srv)
          (when starter (try (discovery/stop! starter) (catch Exception _ nil)))
          (when reg (try (setup/stop! reg) (catch Exception _ nil)))
          (try (coordinator/stop! coord) (catch Exception _ nil))
          (try (store/stop! st) (catch Exception _ nil))
          (fake-google/stop! google)
          (fs/delete-tree dir))))))

(defn- login-headers [login]
  (cond-> {} login (assoc "Tailscale-User-Login" login)))

(defn- datastar-headers [login]
  (assoc (login-headers login)
         "Datastar-Request" "true"
         "Sec-Fetch-Site"   "same-origin"))

(defn- http-req [base method path & {:keys [headers body]}]
  (http-client/request {:client  client
                        :method  method
                        :uri     (str base path)
                        :headers (into {} (remove (comp nil? val)) headers)
                        :body    body
                        :throw   false
                        :timeout 5000}))

(defn- json-post [base login path payload & {:keys [headers]}]
  (http-req base :post path
            :headers (merge (datastar-headers login) {"Content-Type" "application/json"} headers)
            :body (json/generate-string payload)))

(defn- form-post [base login path form & {:keys [headers]}]
  (http-req base :post path
            :headers (merge (datastar-headers login) {"Content-Type" "application/x-www-form-urlencoded"} headers)
            :body (str/join "&" (for [[k v] form]
                                  (str (name k) "=" (URLEncoder/encode (str v) "UTF-8"))))))

(defn- render-page [base login path]
  (let [{:keys [status headers body]}
        (http-client/request {:client  client
                              :method  :post
                              :uri     (str base path)
                              :headers (datastar-headers login)
                              :body    "{}"
                              :as      :stream
                              :throw   false
                              :timeout 5000})]
    (if (not= 200 status)
      {:status status :headers headers :body (with-open [in body] (slurp in))}
      (with-open [r (BufferedReader. (InputStreamReader. body))]
        (loop [lines []]
          (let [line (.readLine r)]
            (if (or (nil? line) (and (str/blank? line) (seq lines)))
              {:status status :headers headers :body (str/join "\n" lines)}
              (recur (conj lines line)))))))))

(defn- open-stream [base login path]
  (let [{:keys [body]} (http-client/request {:client  client
                                             :method  :post
                                             :uri     (str base path)
                                             :headers (datastar-headers login)
                                             :body    "{}"
                                             :as      :stream
                                             :timeout 5000})
        r (BufferedReader. (InputStreamReader. body))]
    (fn
      ([] (loop [lines []]
            (let [line (.readLine r)]
              (if (or (nil? line) (and (str/blank? line) (seq lines)))
                (str/join "\n" lines)
                (recur (cond-> lines (not (str/blank? line)) (conj line)))))))
      ([_] (.close r)))))

(defn- assert-no-store-and-framed! [resp]
  (is (= "no-store" (get-in resp [:headers "cache-control"])))
  (is (= "frame-ancestors 'none'" (get-in resp [:headers "content-security-policy"])))
  (is (= "DENY" (get-in resp [:headers "x-frame-options"]))))

(defn- extract-redirect [sse-body]
  (second (re-find #"window\.location\.href =\"([^\"]+)\"" (str sse-body))))

(defn- extract-set-cookie [resp]
  (let [v (get-in resp [:headers "set-cookie"])]
    (if (sequential? v) (first v) v)))

(defn- extract-oauth-cookie-value [set-cookie]
  (second (re-find #"__Host-ward-oauth=([^;]+)" (str set-cookie))))

(defn- url-query-map [url]
  (let [uri (URI. url)]
    {:endpoint (str (.getScheme uri) "://" (.getHost uri) (.getPath uri))
     :params   (into {} (for [pair (str/split (or (.getRawQuery uri) "") #"&")
                              :when (seq pair)
                              :let [[k v] (str/split pair #"=" 2)]]
                          [(URLDecoder/decode k "UTF-8") (URLDecoder/decode (or v "") "UTF-8")]))}))

(defn- encode-query [m]
  (str/join "&" (for [[k v] m :when (some? v)]
                  (str (URLEncoder/encode (str k) "UTF-8") "=" (URLEncoder/encode (str v) "UTF-8")))))

(defn- callback-get [base login params cookie-header]
  (let [path (if (seq params)
               (str "/oauth/google/callback?" (encode-query params))
               "/oauth/google/callback")]
    (http-req base :get path
              :headers (cond-> (login-headers login)
                         cookie-header (assoc "Cookie" cookie-header)))))

(deftest frozen-return-link-cases
  (doseq [{:keys [case input expect]} (world/fixture "return-link")]
    (is (= (:link expect) (accounts/return-link (:origin input) (:query input))) case))

  (testing "account pages render exact return link and preserve allowlisted return across navigation"
    (with-broker {:world-data world/world}
      (fn [{:keys [base]}]
        (let [expected-live "intent://connectors#Intent;scheme=mycroft;package=com.outskirtslabs.mycroft;S.browser_fallback_url=https%3A%2F%2Fmoot-broker.example.ts.net%2Faccounts;end"
              expected-dev  "intent://connectors#Intent;scheme=mycroft;package=com.outskirtslabs.mycroft.dev;S.browser_fallback_url=https%3A%2F%2Fmoot-broker.example.ts.net%2Faccounts;end"
              home-live (render-page base "viki@example.test" "/?return=live")
              google-dev (render-page base "viki@example.test" "/accounts/google?return=dev")
              detail-dev (render-page base "viki@example.test" "/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa?return=dev")
              direct (render-page base "viki@example.test" "/accounts/google")
              injected (render-page base "viki@example.test" "/accounts/google?return=https%3A%2F%2Fevil.example")
              repeated (render-page base "viki@example.test" "/accounts/google?return=dev&return=live")]
          (is (str/includes? (:body home-live) (str "href=\"" expected-live "\"")))
          (is (str/includes? (:body home-live) "href=\"/accounts/google?return=live\""))
          (is (str/includes? (:body google-dev) (str "href=\"" expected-dev "\"")))
          (is (str/includes? (:body google-dev) "href=\"/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa?return=dev\""))
          (is (str/includes? (:body detail-dev) (str "href=\"" expected-dev "\"")))
          (is (str/includes? (:body detail-dev) "href=\"/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa/calendar?return=dev\""))
          (is (not (str/includes? (:body direct) "Return to Mycroft")))
          (is (not (str/includes? (:body injected) "Return to Mycroft")))
          (is (not (str/includes? (:body injected) "evil.example")))
          (is (not (str/includes? (:body repeated) "Return to Mycroft")))))))

  (testing "no return link is rendered when no broker origin is configured"
    (with-broker {:handoff-fn (constantly (disabled-handoff)) :origin nil}
      (fn [{:keys [base]}]
        (let [page (render-page base "viki@example.test" "/accounts/google?return=live")]
          (is (= 200 (:status page)))
          (is (not (str/includes? (:body page) "Return to Mycroft"))))))))

(deftest frozen-oauth-request-and-connect-flow-over-uds-http
  (testing "add and reconnect emit exact authorization URLs and __Host-ward-oauth cookie"
    (with-broker {:world-data world/world :consent? true}
      (fn [{:keys [base]}]
        (doseq [{:keys [case kind input]} (world/fixture "oauth-request")
                :when (= "accept" kind)
                :let [{:keys [intent url]} input
                      expected (url-query-map url)
                      payload (cond-> {:intent intent :return "live"}
                                (= "reconnect" intent) (assoc :accountId "acct_caseypersonalaaaaaaaaaaaaa"))
                      resp (json-post base "casey@example.test" "/accounts/action/google-connect" payload)
                      set-cookie (extract-set-cookie resp)
                      cookie-val (extract-oauth-cookie-value set-cookie)
                      redirect-url (extract-redirect (:body resp))
                      actual (url-query-map redirect-url)
                      random ["state" "nonce" "code_challenge"]]]
          (testing case
            (is (= 200 (:status resp)))
            (assert-no-store-and-framed! resp)
            (is (some? set-cookie))
            (is (str/includes? set-cookie "Path=/"))
            (is (str/includes? set-cookie "Secure"))
            (is (str/includes? set-cookie "HttpOnly"))
            (is (str/includes? set-cookie "SameSite=Lax"))
            (is (str/includes? set-cookie "Max-Age=600"))
            (is (not (str/includes? set-cookie "Domain=")))
            (is (oauth/random-token? cookie-val))
            (is (= (:endpoint expected) (:endpoint actual)))
            (is (= (apply dissoc (:params expected) random)
                   (apply dissoc (:params actual) random)))
            (is (every? oauth/random-token? (map (:params actual) random)))
            (is (= 4 (count (distinct (conj (map (:params actual) random) cookie-val))))))))))

  (testing "consent feature flag stays off by default and blocks start-consent over HTTP"
    (with-broker {:world-data world/world :consent? false}
      (fn [{:keys [base]}]
        (let [page (render-page base "casey@example.test" "/accounts/google")
              resp (json-post base "casey@example.test" "/accounts/action/google-connect" {:intent "add"})]
          (is (= 200 (:status page)))
          (is (str/includes? (:body page) "Connecting Google accounts is not available yet."))
          (is (not (str/includes? (:body page) "Add another Google account")))
          (is (= 200 (:status resp)))
          (is (nil? (extract-set-cookie resp)))
          (is (nil? (extract-redirect (:body resp))))
          (is (str/includes? (:body resp) "Connecting Google accounts is not available yet."))))))

  (testing "reconnect of foreign link returns 404 and invalid return variant is rejected"
    (with-broker {:world-data world/world :consent? true}
      (fn [{:keys [base]}]
        (let [foreign (json-post base "casey@example.test" "/accounts/action/google-connect"
                                 {:intent "reconnect" :accountId "acct_vikisharedaaaaaaaaaaaaaaaa"})
              bad-ret (json-post base "casey@example.test" "/accounts/action/google-connect"
                                 {:intent "add" :return "https://evil.example"})]
          (is (= 404 (:status foreign)))
          (is (nil? (extract-set-cookie foreign)))
          (is (= 200 (:status bad-ret)))
          (is (nil? (extract-set-cookie bad-ret)))
          (is (nil? (extract-redirect (:body bad-ret)))))))))

(defn- subject-row [store subject]
  (store/read store #(first (sq/query % ["select id, generation from google_connection where subject = ?" subject]))))

(defn- member-links-map [store member]
  (store/read store #(into {} (map (juxt :account_id :revision))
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

(defn- fixture-claims [clock {:keys [clientId flows exchange] fixture-now :now}]
  (when-let [{:keys [iss aud exp nonce sub]} (:idToken exchange)]
    (cond-> {:iss iss :sub sub}
      (not= aud clientId) (assoc :aud "client-2.apps.googleusercontent.com")
      (<= exp (.getEpochSecond (Instant/parse fixture-now))) (assoc :exp (- (.getEpochSecond ^Instant (clock)) 60))
      (not= nonce (:nonce (first flows))) (assoc :nonce "f0reign-f0reign-f0reign-f0reign-f0reign-f0r"))))

(defn- location-account-id [loc]
  (second (re-find #"/accounts/google/(acct_[a-z2-7]{20,32})" (str loc))))

(defn- location-outcome [loc]
  (or (second (re-find #"[?&]notice=([a-z_]+)" (str loc)))
      (when (re-matches #"/accounts/google/acct_[a-z2-7]{20,32}/calendar(?:\?.*)?" (str loc))
        "linked")
      (when (re-matches #"/accounts/google/acct_[a-z2-7]{20,32}(?:\?.*)?" (str loc))
        "reconnected")))

(deftest frozen-oauth-callback-cases-over-uds-http
  (doseq [{:keys [case input expect]} (world/fixture "oauth-callback")]
    (testing case
      (with-broker {:world-data (world/callback-world input) :consent? true}
        (fn [{:keys [base store google clock advance!]}]
          (let [flow (first (:flows input))
                owner-login (some (fn [[k v]] (when (= (:member flow) v) (name k))) (:logins world/world))
                caller-login (:login input)
                caller (world/member-of caller-login)
                start-payload (cond-> {:intent (:intent flow)}
                                (:accountId flow) (assoc :accountId (:accountId flow))
                                (:returnVariant flow) (assoc :return (:returnVariant flow)))
                start-resp (json-post base owner-login "/accounts/action/google-connect" start-payload)]
            (if (= 404 (:status start-resp))
              (is (= "not_found" (:outcome expect))
                  "a reconnect of another member's link stops at route ownership check")
              (let [_ (is (= 200 (:status start-resp)))
                    auth-url (extract-redirect (:body start-resp))
                    flow-cookie (extract-oauth-cookie-value (extract-set-cookie start-resp))
                    flow-state (get-in (url-query-map auth-url) [:params "state"])
                    exchange (:exchange input)
                    subject (get-in exchange [:idToken :sub])
                    consented (when (get-in input [:params :code])
                                (fake-google/consent! google auth-url subject
                                                      :scopes (:scopes exchange)
                                                      :refresh-token? (:refreshToken exchange)
                                                      :claims (fixture-claims clock input)
                                                      :error (:error exchange)))
                    state-param (if (= (get-in input [:params :state]) (:state flow))
                                  flow-state
                                  (get-in input [:params :state]))
                    cb-params (cond-> {}
                                state-param (assoc "state" state-param)
                                consented (assoc "code" (consented "code"))
                                (get-in input [:params :error]) (assoc "error" (get-in input [:params :error])))
                    presented-cookie (if (= (:cookie input) (:binding flow))
                                       flow-cookie
                                       (oauth/random-token))]
                (when (:used flow)
                  (is (= 303 (:status (callback-get base owner-login cb-params
                                                    (str accounts/oauth-cookie-name "=" flow-cookie))))))
                (when (.isBefore (Instant/parse (:expiresAt flow)) (.plusSeconds (Instant/parse (:now input)) 1))
                  (advance! (Duration/ofMinutes 11)))
                (let [conn-before (subject-row store subject)
                      links-before (member-links-map store caller)
                      resp (callback-get base caller-login cb-params
                                         (str accounts/oauth-cookie-name "=" presented-cookie))
                      loc (get-in resp [:headers "location"])
                      set-cookie (extract-set-cookie resp)
                      outcome (location-outcome loc)
                      acct-id (location-account-id loc)
                      conn-after (subject-row store subject)
                      links-after (member-links-map store caller)
                      ceiling-after (when acct-id
                                      (:ceiling (store/read store #(connections/account % caller acct-id))))
                      replay (callback-get base owner-login cb-params
                                           (str accounts/oauth-cookie-name "=" flow-cookie))
                      replay-loc (get-in replay [:headers "location"])
                      consumed? (= "flow_used" (location-outcome replay-loc))
                      actual {:outcome    outcome
                              :credential (credential-change conn-before conn-after outcome)
                              :link       (link-change links-before links-after)
                              :ceiling    ceiling-after
                              :redirect   loc
                              :consumed   consumed?}
                      expected (cond-> expect
                                 acct-id (update :redirect str/replace "{new}" acct-id))]
                  (is (= 303 (:status resp)))
                  (assert-no-store-and-framed! resp)
                  (if (#{"flow_unknown" "flow_foreign" "flow_used"} outcome)
                    (is (nil? set-cookie) "unconsumed callback does not clear an unrelated browser cookie")
                    (is (str/includes? (str set-cookie) "Max-Age=0") "consumed callback clears oauth cookie"))
                  (is (= (cond-> expected (:used flow) (dissoc :consumed))
                         (cond-> (select-keys actual (keys expected)) (:used flow) (dissoc :consumed)))))))))))))

(deftest callback-edge-cases-repeated-cookie-malformed-query-and-unconfirmed-write
  (with-broker {:world-data world/world :consent? true}
    (fn [{:keys [base google]}]
      (let [started (json-post base "casey@example.test" "/accounts/action/google-connect" {:intent "add"})
            auth-url (extract-redirect (:body started))
            cookie (extract-oauth-cookie-value (extract-set-cookie started))
            params (fake-google/consent! google auth-url "sub-new-edge")]
        (testing "repeated __Host-ward-oauth cookie fails closed as flow_foreign without consuming flow"
          (let [dup-cookie (str accounts/oauth-cookie-name "=" cookie "; " accounts/oauth-cookie-name "=" cookie)
                resp (callback-get base "casey@example.test" params dup-cookie)]
            (is (= 303 (:status resp)))
            (is (= "/accounts/google?notice=flow_foreign" (get-in resp [:headers "location"])))
            (is (empty? (fake-google/calls google :exchange)))))
        (testing "malformed URL encoding in callback query fails closed with 303 flow_unknown"
          (let [uri (URI. base)
                raw-req (str "GET /oauth/google/callback?state=%zz&code=abc HTTP/1.1\r\n"
                             "Host: 127.0.0.1\r\n"
                             "Tailscale-User-Login: casey@example.test\r\n"
                             "Cookie: " accounts/oauth-cookie-name "=" cookie "\r\n"
                             "Connection: close\r\n\r\n")
                resp-text (with-open [ch (SocketChannel/open (InetSocketAddress. "127.0.0.1" (.getPort uri)))]
                            (.write ch (ByteBuffer/wrap (.getBytes raw-req "US-ASCII")))
                            (slurp (java.nio.channels.Channels/newInputStream ch)))]
            (is (str/starts-with? resp-text "HTTP/1.1 303"))
            (is (re-find #"(?i)location: /accounts/google\?notice=flow_unknown\r\n" resp-text))
            (is (re-find #"(?i)cache-control: no-store\r\n" resp-text))))
        (testing "POST to callback is 404"
          (let [resp (json-post base "casey@example.test" "/oauth/google/callback" {})]
            (is (= 404 (:status resp))))))))

  (testing "unconfirmed store write redirects to consent_unconfirmed with exact safe notice text"
    (with-broker {:consent? true :coord-opts {:write-wait (Duration/ofMillis 50)}}
      (fn [{:keys [base store google]}]
        (let [entered (CountDownLatch. 1)
              release (CountDownLatch. 1)
              _ (defmethod store/command ::hold-test [_ {:keys [^CountDownLatch e ^CountDownLatch r]}]
                  (.countDown e)
                  (.await r 5 TimeUnit/SECONDS)
                  {:outcome "ok"})
              started (json-post base "casey@example.test" "/accounts/action/google-connect" {:intent "add" :return "dev"})
              auth-url (extract-redirect (:body started))
              cookie (extract-oauth-cookie-value (extract-set-cookie started))
              params (fake-google/consent! google auth-url "sub-unconfirmed")
              held (store/submit! store {:command ::hold-test :e entered :r release})]
          (try
            (is (.await entered 5 TimeUnit/SECONDS))
            (let [resp (callback-get base "casey@example.test" params (str accounts/oauth-cookie-name "=" cookie))
                  loc (get-in resp [:headers "location"])]
              (is (= 303 (:status resp)))
              (is (= "/accounts/google?notice=consent_unconfirmed&return=dev" loc)))
            (finally
              (.countDown release)
              @held))
          (let [notice-page (render-page base "casey@example.test" "/accounts/google?notice=consent_unconfirmed&return=dev")]
            (is (= 200 (:status notice-page)))
            (is (str/includes? (:body notice-page)
                               "We couldn&apos;t confirm the connection. Check your accounts before trying again."))))))))

(deftest safe-fixed-notices-and-xss-resistance
  (with-broker {:world-data world/world}
    (fn [{:keys [base]}]
      (doseq [[code {:keys [text]}] accounts/notices]
        (let [page (render-page base "casey@example.test" (str "/accounts/google?notice=" code))
              escaped (str/replace text "'" "&apos;")]
          (is (= 200 (:status page)) code)
          (is (str/includes? (:body page) escaped) code)))
      (let [xss (render-page base "casey@example.test" "/accounts/google?notice=%3Cscript%3Ealert(1)%3C%2Fscript%3E")]
        (is (= 200 (:status xss)))
        (is (not (str/includes? (:body xss) "alert(1)")))
        (is (not (str/includes? (:body xss) "<script>")))))))

(deftest account-pages-render-owner-isolated-links-labels-and-disable-guidance
  (with-broker {:world-data world/world :consent? true}
    (fn [{:keys [base]}]
      (testing "home and /accounts show derived state and admin link only for admins"
        (let [casey-home (render-page base "casey@example.test" "/")
              viki-home (render-page base "viki@example.test" "/accounts")]
          (is (str/includes? (:body casey-home) "href=\"/admin\""))
          (is (str/includes? (:body casey-home) "Connected"))
          (is (str/includes? (:body casey-home) "1 pending revocation"))
          (is (not (str/includes? (:body viki-home) "href=\"/admin\"")))
          (is (str/includes? (:body viki-home) "Connected"))))

      (testing "/accounts/google isolates links and pending revocations by member"
        (let [casey-list (render-page base "casey@example.test" "/accounts/google")
              viki-list (render-page base "viki@example.test" "/accounts/google")]
          (is (str/includes? (:body casey-list) "acct_caseypersonalaaaaaaaaaaaaa"))
          (is (str/includes? (:body casey-list) "rvk_caseyoldaaaaaaaaaaaaaaaaaaaa"))
          (is (str/includes? (:body casey-list) "Retry revocation"))
          (is (not (str/includes? (:body casey-list) "acct_vikisharedaaaaaaaaaaaaaaaa")))
          (is (str/includes? (:body viki-list) "acct_vikisharedaaaaaaaaaaaaaaaa"))
          (is (str/includes? (:body viki-list) "acct_vikiworkaaaaaaaaaaaaaaaaaa"))
          (is (str/includes? (:body viki-list) "Unnamed Google account"))
          (is (str/includes? (:body viki-list) "Reconnect"))
          (is (not (str/includes? (:body viki-list) "acct_caseypersonalaaaaaaaaaaaaa")))
          (is (not (str/includes? (:body viki-list) "rvk_caseyoldaaaaaaaaaaaaaaaaaaaa")))))

      (testing "/accounts/google/<accountId> renders label form, effective calendars, disable guidance, and native confirmation dialog"
        (let [detail (render-page base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa")
              body (:body detail)]
          (is (= 200 (:status detail)))
          (is (str/includes? body "<h1>Personal</h1>"))
          (is (str/includes? body "id=\"label-form\""))
          (is (str/includes? body "href=\"/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar\""))
          (is (str/includes? body "Choose calendars"))
          (is (str/includes? body "save with no calendars selected"))
          (is (str/includes? body "cal_familyaaaaaaaaaaaaaaaaaaaa"))
          (is (str/includes? body "cal_birthdaysaaaaaaaaaaaaaaaaa"))
          (is (re-find #"<td>Birthdays</td><td><code>cal_birthdaysaaaaaaaaaaaaaaaaa</code></td><td>Read only</td>" body)
              "calendar access reflects effective access capped by Google reader role")
          (is (re-find #"<dialog [^>]*aria-labelledby=\"disconnect-dialog-title\"[^>]*id=\"disconnect-dialog\"" body)
              "uses native modal dialog for disconnect confirmation")
          (is (str/includes? body "<h2 id=\"disconnect-dialog-title\">Disconnect Google account?</h2>")
              "uses h2 for disconnect dialog title so the page keeps a single h1")
          (is (= 1 (count (re-seq #"<h1\b" body))))
          (is (str/includes? pages/css "dialog{box-sizing:border-box;")
              "modal dialog uses border-box sizing so mobile viewports do not clip")
          (is (str/includes? pages/css "dialog h2{"))
          (is (str/includes? body "name=\"confirm\" type=\"hidden\" value=\"acct_caseypersonalaaaaaaaaaaaaa\""))
          (is (str/includes? body "autofocus"))
          (is (not (str/includes? body "role=\"dialog\""))
              "native dialog omits redundant role=dialog")
          (is (not (str/includes? body "aria-modal"))
              "native dialog omits redundant aria-modal")))

      (testing "working=0 reconnect_required link detail hides Choose calendars and shows unavailable"
        (let [detail (render-page base "viki@example.test" "/accounts/google/acct_vikiworkaaaaaaaaaaaaaaaaaa")
              body (:body detail)]
          (is (= 200 (:status detail)))
          (is (str/includes? body "Reconnect required"))
          (is (re-find #"<dt>Google grant</dt><dd>Unavailable until reconnected</dd>" body))
          (is (re-find #"<td>Work</td><td><code>cal_workaaaaaaaaaaaaaaaaaaaaaa</code></td><td>Unavailable until reconnected</td>" body))
          (is (not (str/includes? body "Choose calendars")))))

      (testing "admin role cannot open another member's link page or picker"
        (doseq [path ["/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa"
                      "/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa/calendar"]]
          (is (= 404 (:status (http-req base :get path :headers (login-headers "casey@example.test")))))
          (is (= 404 (:status (render-page base "casey@example.test" path)))))))))

(deftest label-mutations-over-uds-http
  (with-broker {:world-data world/world}
    (fn [{:keys [base store]}]
      (testing "valid label saves and updates page"
        (let [resp (form-post base "casey@example.test" "/accounts/action/google-label"
                              {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label "  Work Calendar  "})]
          (is (= 200 (:status resp)))
          (is (str/includes? (:body resp) "Label saved."))
          (is (= "Work Calendar" (:label (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa")))))
          (is (str/includes? (:body (render-page base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa"))
                             "<h1>Work Calendar</h1>"))))

      (testing "blank label clears stored label to nil"
        (let [resp (form-post base "casey@example.test" "/accounts/action/google-label"
                              {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label "   "})]
          (is (= 200 (:status resp)))
          (is (str/includes? (:body resp) "Label cleared."))
          (is (nil? (:label (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa")))))))

      (testing "invalid labels are refused without modifying store"
        (doseq [bad-label [(apply str (repeat 129 "a"))
                           "Bad\u202eLabel"
                           "Line\nBreak"]]
          (let [resp (json-post base "casey@example.test" "/accounts/action/google-label"
                                {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label bad-label})]
            (is (= 200 (:status resp)))
            (is (str/includes? (:body resp) "id=\"label-feedback\""))
            (is (nil? (:label (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa")))))))
        (let [non-str (json-post base "casey@example.test" "/accounts/action/google-label"
                                 {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label 42})]
          (is (= 200 (:status non-str)))
          (is (str/includes? (:body non-str) "id=\"label-feedback\""))))

      (testing "foreign accountId is 404 and missing accountId is 400"
        (is (= 404 (:status (json-post base "casey@example.test" "/accounts/action/google-label"
                                       {:accountId "acct_vikisharedaaaaaaaaaaaaaaaa" :label "Hijack"}))))
        (is (= "Family" (:label (store/read store #(connections/account % "viki" "acct_vikisharedaaaaaaaaaaaaaaaa")))))
        (is (= 400 (:status (json-post base "casey@example.test" "/accounts/action/google-label"
                                       {:label "Orphan"}))))))))

(deftest disconnect-dialog-preserves-open-state-and-updates-label-on-live-rerender
  (with-broker {:world-data world/world}
    (fn [{:keys [base]}]
      (let [next-event (open-stream base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa")
            dialog-tag #(re-find #"<dialog [^>]*id=\"disconnect-dialog\"[^>]*>" %)]
        (try
          (let [initial (next-event)
                tag (dialog-tag initial)]
            (is (some? tag))
            (is (not (str/includes? tag "data-ignore-morph"))
                "disconnect dialog must not ignore morphs or its label freezes after rename")
            (is (str/includes? tag "data-preserve-attr=\"open\"")
                "disconnect dialog preserves native modal open attribute across morphs")
            (is (str/includes? initial
                               "You are disconnecting <strong>Personal</strong> (<code>acct_caseypersonalaaaaaaaaaaaaa</code>)."))
            (is (re-find #"<div class=\"feedback\"[^>]*data-ignore-morph[^>]*id=\"disconnect-feedback\"" initial)
                "inline disconnect feedback remains morph-ignored"))

          (let [rename-resp (form-post base "casey@example.test" "/accounts/action/google-label"
                                       {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label "Household Primary"})
                rerender (next-event)
                tag (dialog-tag rerender)]
            (is (= 200 (:status rename-resp)))
            (is (str/includes? tag "data-preserve-attr=\"open\""))
            (is (not (str/includes? tag "data-ignore-morph")))
            (is (str/includes? rerender
                               "You are disconnecting <strong>Household Primary</strong> (<code>acct_caseypersonalaaaaaaaaaaaaa</code>).")))

          (let [clear-resp (form-post base "casey@example.test" "/accounts/action/google-label"
                                      {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label "   "})
                rerender (next-event)]
            (is (= 200 (:status clear-resp)))
            (is (str/includes? rerender
                               "You are disconnecting <strong>Unnamed Google account</strong> (<code>acct_caseypersonalaaaaaaaaaaaaa</code>).")))
          (finally
            (next-event :close)))))))

(deftest reconnect-required-shared-subject-stays-unavailable-after-other-member-reconnects
  (with-broker {:consent? true}
    (fn [{:keys [base store google]}]
      (let [link-member! (fn [login]
                           (let [started (json-post base login "/accounts/action/google-connect" {:intent "add"})
                                 auth-url (extract-redirect (:body started))
                                 cookie (extract-oauth-cookie-value (extract-set-cookie started))
                                 cb-params (fake-google/consent! google auth-url "sub-shared-reconnect")
                                 cb-resp (callback-get base login cb-params (str accounts/oauth-cookie-name "=" cookie))]
                             (is (= 303 (:status cb-resp)))
                             (location-account-id (get-in cb-resp [:headers "location"]))))
            select-family! (fn [actor member account-id]
                             (let [{:keys [calendar-ids]}
                                   (store/write! store {:command    :google/calendar-ids
                                                        :member     member
                                                        :account-id account-id
                                                        :google-ids ["gcal-shared-family"]})
                                   cal-id (get calendar-ids "gcal-shared-family")
                                   rev (:revision (store/read store #(connections/account % member account-id)))]
                               (is (= "saved"
                                      (:outcome (store/write! store {:command    :google/select
                                                                     :actor      actor
                                                                     :member     member
                                                                     :account-id account-id
                                                                     :revision   rev
                                                                     :discovered [{:calendar-id cal-id
                                                                                   :name        "Family"
                                                                                   :access-role "writer"}]
                                                                     :selections [{:calendar-id cal-id
                                                                                   :access      "edit"}]}))))
                               cal-id))
            reconnect-member! (fn [login account-id]
                                (let [started (json-post base login "/accounts/action/google-connect"
                                                         {:intent "reconnect" :accountId account-id})
                                      auth-url (extract-redirect (:body started))
                                      cookie (extract-oauth-cookie-value (extract-set-cookie started))
                                      cb-params (fake-google/consent! google auth-url "sub-shared-reconnect")
                                      cb-resp (callback-get base login cb-params (str accounts/oauth-cookie-name "=" cookie))]
                                  (is (= 303 (:status cb-resp)))
                                  (is (= (str "/accounts/google/" account-id)
                                         (get-in cb-resp [:headers "location"])))))
            casey-acct (link-member! "casey@example.test")
            viki-acct (link-member! "viki@example.test")
            casey-cal (select-family! "casey@example.test" "casey" casey-acct)
            viki-cal (select-family! "viki@example.test" "viki" viki-acct)
            {:keys [id generation]} (subject-row store "sub-shared-reconnect")]
        (is (= "invalidated"
               (:outcome (store/write! store {:command    :google/credential-invalid
                                              :connection id
                                              :generation generation}))))
        (reconnect-member! "casey@example.test" casey-acct)

        (let [viki-stored (store/read store #(connections/account % "viki" viki-acct))
              viki-detail (render-page base "viki@example.test" (str "/accounts/google/" viki-acct))
              viki-body (:body viki-detail)
              casey-detail (render-page base "casey@example.test" (str "/accounts/google/" casey-acct))
              casey-body (:body casey-detail)]
          (is (= "reconnect_required" (:state viki-stored)))
          (is (= "edit" (:credential-ceiling viki-stored))
              "shared connection now holds Casey's working edit credential")
          (is (= {:error "reconnect_required"}
                 (store/read store #(connections/calendars % "viki" viki-acct))))

          (is (= 200 (:status viki-detail)))
          (is (str/includes? viki-body "Reconnect required"))
          (is (re-find #"<dt>Google grant</dt><dd>Unavailable until reconnected</dd>" viki-body)
              "never implies another member's reconnected credential is usable for this link")
          (is (re-find (re-pattern (str "<td>Family</td><td><code>" viki-cal "</code></td><td>Unavailable until reconnected</td>"))
                       viki-body)
              "saved selection renders unavailable until reconnected, never Edit")
          (is (not (re-find (re-pattern (str "<td><code>" viki-cal "</code></td><td>(?:Edit|Read only)</td>"))
                            viki-body)))
          (is (not (str/includes? viki-body "Choose calendars"))
              "does not offer calendar picker while link requires reconnect")
          (is (str/includes? viki-body "Reconnect Google account"))

          (is (= 200 (:status casey-detail)))
          (is (re-find (re-pattern (str "<td>Family</td><td><code>" casey-cal "</code></td><td>Edit</td>"))
                       casey-body))
          (is (str/includes? casey-body "Choose calendars")))

        (reconnect-member! "viki@example.test" viki-acct)
        (let [viki-after (render-page base "viki@example.test" (str "/accounts/google/" viki-acct))
              after-body (:body viki-after)]
          (is (= 200 (:status viki-after)))
          (is (re-find #"<dt>Google grant</dt><dd>Edit</dd>" after-body))
          (is (re-find (re-pattern (str "<td>Family</td><td><code>" viki-cal "</code></td><td>Edit</td>"))
                       after-body))
          (is (str/includes? after-body "Choose calendars")))))))

(defn- seed-fake-google-world! [google]
  (doseq [[sub {:keys [credentialHandle scopes working]}] (:connections world/world)]
    (fake-google/grant! google (name sub) scopes credentialHandle)
    (when-not working
      (swap! (:state google) assoc-in [:grants credentialHandle :revoked] true)))
  (doseq [[_ {:keys [sub credentialHandle]}] (:pendingRevocations world/world)]
    (fake-google/grant! google sub oauth/scopes credentialHandle)))

(defn- script-revoke-check! [google expected-handle scripted]
  (let [mismatch (atom nil)]
    (fake-google/script! google :revoke
                         (fn [token]
                           (if (and expected-handle (= token expected-handle))
                             (case scripted
                               "ok" :ok
                               "invalid_grant" :invalid-grant
                               "transient" :transient
                               :transient)
                             (do (reset! mismatch {:expected expected-handle :got token})
                                 :transient))))
    mismatch))

(defn- stored-credential-state [store sub]
  (let [conn (store/read store #(first (sq/query % ["select 1 from google_connection where subject = ?" sub])))
        pend (store/read store #(first (sq/query % ["select 1 from google_revocation where subject = ?" sub])))]
    (cond
      conn "retained"
      pend "pending"
      :else "deleted")))

(deftest frozen-disconnect-and-pending-revocation-lifecycle-over-uds-http
  (doseq [{:keys [input expect] case-name :case} (world/fixture "disconnect")]
    (testing case-name
      (with-broker {:world-data world/world :consent? true}
        (fn [{:keys [base store google]}]
          (seed-fake-google-world! google)
          (let [ref-map (atom {})]
            (doseq [[step-spec expected] (map vector (:steps input) expect)]
              (let [step-type (:step step-spec)
                    login (:login step-spec)
                    member (world/member-of login)]
                (case step-type
                  "disconnect"
                  (let [{:keys [accountId confirm revoke expectedHandle mint]} step-spec
                        sub (get-in world/world [:links (keyword accountId) :sub])
                        before-calls (count (fake-google/calls google :revoke))
                        before-refs (set (map :retry-ref (store/read store #(connections/pending-revocations % member))))
                        mismatch (script-revoke-check! google expectedHandle revoke)
                        resp (json-post base login "/accounts/action/google-disconnect"
                                        (cond-> {:accountId accountId}
                                          (some? confirm) (assoc :confirm confirm)))
                        after-calls (count (fake-google/calls google :revoke))
                        revoke-called? (> after-calls before-calls)
                        cred-state (stored-credential-state store sub)
                        after-refs (set (map :retry-ref (store/read store #(connections/pending-revocations % member))))
                        minted (first (remove before-refs after-refs))
                        result (cond
                                 (= 404 (:status resp)) "not_found"
                                 (extract-redirect (:body resp)) (location-outcome (extract-redirect (:body resp)))
                                 (str/includes? (:body resp) "Confirmation is required") "confirmation_required"
                                 :else "unavailable")]
                    (is (nil? @mismatch) "fake Google received exact expected credential handle")
                    (when (and mint minted)
                      (swap! ref-map assoc mint minted))
                    (is (= (:result expected) result))
                    (is (= (:revokeCalled expected) revoke-called?))
                    (is (= (:credential expected) cred-state))
                    (when (= "kept_for_others" result)
                      (let [notice-page (render-page base login "/accounts/google?notice=kept_for_others")]
                        (is (not (str/includes? (str/lower-case (:body notice-page)) "viki"))
                            "kept_for_others message never names other members"))))

                  "retry"
                  (let [{:keys [retryRef revoke expectedHandle]} step-spec
                        actual-ref (get @ref-map retryRef retryRef)
                        before-calls (count (fake-google/calls google :revoke))
                        mismatch (script-revoke-check! google expectedHandle revoke)
                        resp (json-post base login "/accounts/action/google-revocation-retry"
                                        {:retryRef actual-ref})
                        after-calls (count (fake-google/calls google :revoke))
                        revoke-called? (> after-calls before-calls)
                        result (cond
                                 (= 404 (:status resp)) "not_found"
                                 (str/includes? (:body resp) "Google access revoked.") "revoked"
                                 :else "revocation_pending")]
                    (is (nil? @mismatch) "fake Google received exact expected credential handle on retry")
                    (is (= (:result expected) result))
                    (is (= (:revokeCalled expected) revoke-called?)))

                  "discovery"
                  (let [resp (http-req base :get "/api/v1/connectors" :headers (login-headers login))
                        doc (json/parse-string (:body resp) true)]
                    (is (= 200 (:status resp)))
                    (is (= (:accounts expected)
                           (mapv :accountId (get-in doc [:connectors 0 :accounts])))))

                  "route"
                  (let [{:keys [method path datastar retryRef]} step-spec
                        actual-ref (when retryRef (get @ref-map retryRef retryRef))
                        _ (when retryRef
                            (fake-google/script! google :revoke (constantly :transient)))
                        resp (http-req base (keyword (str/lower-case method)) path
                                       :headers (if datastar
                                                  (assoc (datastar-headers login) "Content-Type" "application/json")
                                                  (login-headers login))
                                       :body (when datastar
                                               (json/generate-string (cond-> {} actual-ref (assoc :retryRef actual-ref)))))]
                    (is (= (:status expected) (:status resp)))
                    (when-let [r (:reason expected)]
                      (is (str/includes? (:body resp) (str "(" r ")")))))

                  "socket"
                  (is (= expected
                         (world/read-step (fn [f & args] (store/read store #(apply f % args)))
                                          nil
                                          step-spec)))

                  "consent"
                  (let [started (json-post base login "/accounts/action/google-connect" {:intent "add"})
                        auth-url (extract-redirect (:body started))
                        cookie (extract-oauth-cookie-value (extract-set-cookie started))
                        params (fake-google/consent! google auth-url (:sub step-spec))
                        cb (callback-get base login params (str accounts/oauth-cookie-name "=" cookie))
                        outcome (location-outcome (get-in cb [:headers "location"]))]
                    (is (= 303 (:status cb)))
                    (is (= (:outcome expected) outcome)))))))))))

  (testing "unconfirmed local disconnect write redirects to accounts list with fixed notice and preserved return variant"
    (with-broker {:world-data world/world :consent? true :coord-opts {:write-wait (Duration/ofMillis 50)}}
      (fn [{:keys [base store]}]
        (let [entered (CountDownLatch. 1)
              release (CountDownLatch. 1)
              _ (defmethod store/command ::hold-disconnect [_ {:keys [^CountDownLatch e ^CountDownLatch r]}]
                  (.countDown e)
                  (.await r 5 TimeUnit/SECONDS)
                  {:outcome "ok"})
              held (store/submit! store {:command ::hold-disconnect :e entered :r release})]
          (try
            (is (.await entered 5 TimeUnit/SECONDS))
            (let [resp (json-post base "casey@example.test" "/accounts/action/google-disconnect"
                                  {:accountId "acct_caseysharedaaaaaaaaaaaaaaa"
                                   :confirm   "acct_caseysharedaaaaaaaaaaaaaaa"
                                   :return    "dev"})]
              (is (= 200 (:status resp)))
              (is (= "/accounts/google?notice=disconnect_unconfirmed&return=dev"
                     (extract-redirect (:body resp))))
              (is (not (str/includes? (:body resp) "id=\"disconnect-feedback\""))
                  "redirects away from the dialog instead of re-enabling destructive submit in place")
              (is (not (str/includes? (:body resp) "revoked"))))
            (finally
              (.countDown release)
              @held))
          (store/write! store {:command ::hold-disconnect :e (CountDownLatch. 1) :r (CountDownLatch. 0)})
          (let [reloaded (render-page base "casey@example.test" "/accounts/google?notice=disconnect_unconfirmed&return=dev")
                body (:body reloaded)]
            (is (= 200 (:status reloaded)))
            (is (str/includes? body
                               "We couldn&apos;t confirm disconnecting that account. Check your linked accounts and pending revocations below before trying again."))
            (is (not (str/includes? body "Account disconnected")))
            (is (str/includes? body "package=com.outskirtslabs.mycroft.dev"))
            (is (not (str/includes? body "acct_caseysharedaaaaaaaaaaaaaaa"))
                "reloaded accounts list reflects the committed removal")
            (is (str/includes? body "acct_caseypersonalaaaaaaaaaaaaa"))
            (is (str/includes? body "rvk_caseyoldaaaaaaaaaaaaaaaaaaaa")
                "reloaded accounts list shows current pending revocations"))))))

  (testing "unavailable disconnect without removal still redirects with fixed notice, keeps link on reload, and drops invalid return"
    (with-broker {:world-data world/world :consent? true}
      (fn [{:keys [base coord]}]
        (coordinator/begin-stop! coord)
        (let [resp-live (form-post base "casey@example.test" "/accounts/action/google-disconnect"
                                   {:accountId "acct_caseysharedaaaaaaaaaaaaaaa"
                                    :confirm   "acct_caseysharedaaaaaaaaaaaaaaa"
                                    :return    "live"})
              resp-bad-ret (json-post base "casey@example.test" "/accounts/action/google-disconnect"
                                      {:accountId "acct_caseysharedaaaaaaaaaaaaaaa"
                                       :confirm   "acct_caseysharedaaaaaaaaaaaaaaa"
                                       :return    "https://evil.example"})]
          (is (= 200 (:status resp-live)))
          (is (= "/accounts/google?notice=disconnect_unconfirmed&return=live"
                 (extract-redirect (:body resp-live))))
          (is (= 200 (:status resp-bad-ret)))
          (is (= "/accounts/google?notice=disconnect_unconfirmed"
                 (extract-redirect (:body resp-bad-ret))))
          (let [reloaded (render-page base "casey@example.test" "/accounts/google?notice=disconnect_unconfirmed&return=live")
                body (:body reloaded)]
            (is (= 200 (:status reloaded)))
            (is (str/includes? body
                               "We couldn&apos;t confirm disconnecting that account. Check your linked accounts and pending revocations below before trying again."))
            (is (str/includes? body "package=com.outskirtslabs.mycroft;"))
            (is (str/includes? body "acct_caseysharedaaaaaaaaaaaaaaa")
                "reloaded accounts list keeps the link when disconnect did not commit")
            (is (str/includes? body "rvk_caseyoldaaaaaaaaaaaaaaaaaaaa"))))))))

(deftest google-outage-vs-disabled-preserves-admin-and-ordinary-ui
  (testing "runtime [:status :google :state] :failed renders outage alert instead of empty/disconnected"
    (with-broker {:world-data world/world :handoff-fn (constantly (failed-handoff))}
      (fn [{:keys [base store]}]
        (let [home (render-page base "casey@example.test" "/")
              list-page (render-page base "casey@example.test" "/accounts/google")
              detail (render-page base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa")
              admin-page (render-page base "casey@example.test" "/admin")
              connect-resp (json-post base "casey@example.test" "/accounts/action/google-connect" {:intent "add"})
              disc-resp (json-post base "casey@example.test" "/accounts/action/google-disconnect"
                                   {:accountId "acct_caseypersonalaaaaaaaaaaaaa"
                                    :confirm   "acct_caseypersonalaaaaaaaaaaaaa"})
              retry-resp (json-post base "casey@example.test" "/accounts/action/google-revocation-retry"
                                    {:retryRef "rvk_caseyoldaaaaaaaaaaaaaaaaaaaa"})]
          (is (= 200 (:status home)))
          (is (str/includes? (:body home) "Google Calendar is temporarily unavailable."))
          (is (str/includes? (:body home) "Try again"))
          (is (str/includes? (:body home) "href=\"/admin\""))
          (is (= 200 (:status list-page)))
          (is (str/includes? (:body list-page) "Google Calendar is temporarily unavailable."))
          (is (not (str/includes? (:body list-page) "No Google account is linked.")))
          (is (= 200 (:status detail)))
          (is (str/includes? (:body detail) "Google Calendar is temporarily unavailable."))
          (is (not (str/includes? (:body detail) "Choose calendars"))
              "failed Google startup never offers Choose calendars when picker returns 404")
          (is (not (str/includes? (:body detail) "/calendar"))
              "failed Google startup never links to the 404 calendar picker route")
          (is (not (str/includes? (:body detail) "save with no calendars selected"))
              "failed Google startup omits picker-based disable guidance")
          (is (= 1 (count (re-seq #"<div class=\"message error\" role=\"alert\">" (:body detail))))
              "account detail emits a single outage alert region during Google outage")
          (is (= 200 (:status admin-page)))
          (is (str/includes? (:body admin-page) "<h1>Approvals</h1>"))
          (is (str/includes? (:body connect-resp) "Google Calendar is temporarily unavailable."))
          (is (nil? (extract-set-cookie connect-resp)))
          (is (str/includes? (:body disc-resp) "Google Calendar is temporarily unavailable."))
          (is (some? (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa")))
              "failed outage disconnect never removes the link")
          (is (str/includes? (:body retry-resp) "Google Calendar is temporarily unavailable."))
          (is (= 1 (count (store/read store #(connections/pending-revocations % "casey")))))
          (is (= [404 404 404]
                 (mapv :status [(http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                          :headers (login-headers "casey@example.test"))
                                (json-post base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar" {})
                                (json-post base "casey@example.test" picker/action-path
                                           {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :revision "r0" :selections []})])))))))

  (testing "malformed connectors handoff fails closed as outage through connectors/google-state"
    (with-broker {:world-data world/world
                  :handoff-fn (constantly {:enabled? false :google-configured? true})}
      (fn [{:keys [base]}]
        (let [home (render-page base "casey@example.test" "/")
              list-page (render-page base "casey@example.test" "/accounts/google")
              detail (render-page base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=dev")
              picker-get (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                   :headers (login-headers "casey@example.test"))
              disc (http-req base :get "/api/v1/connectors" :headers (login-headers "casey@example.test"))]
          (is (= 200 (:status home)))
          (is (str/includes? (:body home) "Google Calendar is temporarily unavailable."))
          (is (= 200 (:status list-page)))
          (is (str/includes? (:body list-page) "Google Calendar is temporarily unavailable."))
          (is (= 200 (:status detail)))
          (is (str/includes? (:body detail) "Google Calendar is temporarily unavailable."))
          (is (not (str/includes? (:body detail) "Choose calendars")))
          (is (not (str/includes? (:body detail) "save with no calendars selected")))
          (is (str/includes? (:body detail) "href=\"/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=dev\""))
          (is (str/includes? (:body detail) "package=com.outskirtslabs.mycroft.dev"))
          (is (= 503 (:status picker-get)))
          (is (= 503 (:status disc)))))))

  (testing "disabled runtime cleanly distinguishes not-configured from outage and hides picker links on existing accounts"
    (with-broker {:world-data world/world :handoff-fn (constantly (disabled-handoff))}
      (fn [{:keys [base]}]
        (let [home (render-page base "viki@example.test" "/")
              list-page (render-page base "viki@example.test" "/accounts/google?return=live")
              detail (render-page base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=live")
              picker-get (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                   :headers (login-headers "casey@example.test"))]
          (is (= 200 (:status home)))
          (is (str/includes? (:body home) "Not configured"))
          (is (not (str/includes? (:body home) "temporarily unavailable")))
          (is (= 200 (:status list-page)))
          (is (str/includes? (:body list-page) "acct_vikisharedaaaaaaaaaaaaaaaa"))
          (is (str/includes? (:body list-page) "href=\"/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa?return=live\""))
          (is (not (str/includes? (:body list-page) "Choose calendars")))
          (is (not (str/includes? (:body list-page) "/calendar")))
          (is (str/includes? (:body list-page) "Connecting Google accounts is not available yet."))
          (is (= 200 (:status detail)))
          (is (str/includes? (:body detail) "id=\"label-form\""))
          (is (str/includes? (:body detail) "Calendar selection is not available yet."))
          (is (not (str/includes? (:body detail) "Choose calendars")))
          (is (not (str/includes? (:body detail) "save with no calendars selected")))
          (is (not (str/includes? (:body detail) "<div class=\"message error\" role=\"alert\">")))
          (is (str/includes? (:body detail) "package=com.outskirtslabs.mycroft;"))
          (is (= 404 (:status picker-get)))))))

  (testing "disabled runtime with no links shows empty state without outage"
    (with-broker {:handoff-fn (constantly (disabled-handoff))}
      (fn [{:keys [base]}]
        (let [list-page (render-page base "viki@example.test" "/accounts/google")]
          (is (= 200 (:status list-page)))
          (is (str/includes? (:body list-page) "No Google account is linked."))
          (is (str/includes? (:body list-page) "Connecting Google accounts is not available yet.")))))))

(defn- read-until-crlf-crlf [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop [state 0]
      (let [b (.read in)]
        (when-not (neg? b)
          (.write out b)
          (let [next-state (case [state b]
                             [0 13] 1 [1 10] 2 [2 13] 3 [3 10] 4
                             (if (= 13 b) 1 0))]
            (if (= 4 next-state)
              (.toString out "ISO-8859-1")
              (recur next-state))))))))

(defn- read-exact [^InputStream in n]
  (let [buf (byte-array n)]
    (loop [off 0]
      (if (= off n)
        buf
        (let [r (.read in buf off (- n off))]
          (when-not (neg? r)
            (recur (+ off r))))))))

(defn- send-uds-line! [socket-path obj]
  (with-open [ch (SocketChannel/open StandardProtocolFamily/UNIX)]
    (.connect ch (UnixDomainSocketAddress/of ^String socket-path))
    (let [bs (.getBytes (str (json/generate-string obj) "\n") StandardCharsets/UTF_8)]
      (.write ch (ByteBuffer/wrap bs))
      (.shutdownOutput ch))
    (let [in (Channels/newInputStream ch)
          out (ByteArrayOutputStream.)]
      (.transferTo in out)
      (json/parse-string (str/trim (.toString out "UTF-8")) true))))

(defn- start-swamp-mcp!
  "Starts a loopback HTTP/1.1 Swamp MCP fixture server and passes each
  `discover` call to `on-discover`."
  [run-id-sentinel on-discover]
  (let [ss (ServerSocket. 0 64 (InetAddress/getByName "127.0.0.1"))
        port (.getLocalPort ss)
        pool (Executors/newCachedThreadPool)
        stopped (atom false)
        calls (atom [])
        sockets (atom #{})]
    (doto (Thread.
           (fn []
             (while (not @stopped)
               (when-let [^Socket sock (try (.accept ss) (catch Exception _ nil))]
                 (swap! sockets conj sock)
                 (.execute pool
                           ^Runnable
                           (fn []
                             (try
                               (with-open [sock sock]
                                 (let [in (.getInputStream sock)]
                                   (when-let [head (read-until-crlf-crlf in)]
                                     (let [[_ & header-lines] (remove empty? (str/split head #"\r\n"))
                                           headers (into {}
                                                         (map #(let [[k v] (str/split % #":\s*" 2)]
                                                                 [(str/lower-case k) (or v "")]))
                                                         header-lines)
                                           len (or (some-> (headers "content-length") parse-long) 0)
                                           raw (if (pos? len) (read-exact in len) (byte-array 0))
                                           parsed (json/parse-string (String. ^bytes raw StandardCharsets/UTF_8))
                                           args (get-in parsed ["params" "arguments"])
                                           entry {:behavior   (args "behavior")
                                                  :method     (args "method")
                                                  :account-id (get-in args ["inputs" "accountId"])
                                                  :setup      (get-in args ["inputs" "setup"])
                                                  :auth       (headers "authorization")}
                                           body (json/generate-string
                                                 {"jsonrpc" "2.0"
                                                  "id"      1
                                                  "result"  {"structuredContent" {"runId" run-id-sentinel}}})
                                           bs (.getBytes body StandardCharsets/UTF_8)
                                           resp (str "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
                                                     (alength bs) "\r\nConnection: close\r\n\r\n")
                                           out (.getOutputStream sock)]
                                       (swap! calls conj entry)
                                       (.write out (.getBytes resp StandardCharsets/ISO_8859_1))
                                       (.write out bs)
                                       (.flush out)
                                       (on-discover entry)))))
                               (catch Exception _ nil)
                               (finally
                                 (swap! sockets disj sock))))))))
           "accounts-test-swamp")
      (.setDaemon true)
      (.start))
    {:url   (str "http://127.0.0.1:" port)
     :calls calls
     :stop! (fn []
              (reset! stopped true)
              (try (.close ss) (catch Exception _ nil))
              (doseq [^Socket s @sockets] (try (.close s) (catch Exception _ nil)))
              (.shutdownNow pool)
              nil)}))

(defn- parse-sse-events [text]
  (let [normalized (str/replace (str text) "\r\n" "\n")
        blocks (remove str/blank? (str/split normalized #"\n\n"))]
    (mapv (fn [block]
            (reduce (fn [acc line]
                      (cond
                        (str/starts-with? line "event: ") (assoc acc :event (subs line 7))
                        (str/starts-with? line "data: ") (update acc :data conj (subs line 6))
                        :else acc))
                    {:event "message" :data []}
                    (str/split-lines block)))
          blocks)))

(defn- sse-signals [events]
  (->> events
       (filter #(= "datastar-patch-signals" (:event %)))
       (mapv (fn [{:keys [data]}]
               (let [line (first (filter #(str/starts-with? % "signals ") data))]
                 (json/parse-string (subs line 8)))))))

(defn- sse-elements [events]
  (->> events
       (filter #(= "datastar-patch-elements" (:event %)))
       (mapv (fn [{:keys [data]}]
               (str/join "\n" (keep #(when (str/starts-with? % "elements ") (subs % 9)) data))))))

(defn- hidden-inputs [html]
  (into {}
        (for [[_ attrs] (re-seq #"<input ([^>]*type=\"hidden\"[^>]*)>" (str html))
              :let [[_ n] (re-find #"name=\"([^\"]+)\"" attrs)
                    [_ v] (re-find #"value=\"([^\"]*)\"" attrs)]
              :when n]
          [n v])))

(defn- checked-radios [html]
  (into {}
        (for [[_ attrs] (re-seq #"<input ([^>]*type=\"radio\"[^>]*checked=\"checked\"[^>]*|[^>]*checked[^>]*type=\"radio\"[^>]*)>" (str html))
              :let [[_ cid] (re-find #"name=\"access\[([^\]]+)\]\"" attrs)
                    [_ lvl] (re-find #"value=\"([^\"]+)\"" attrs)]
              :when (and cid lvl)]
          [cid lvl])))

(defn- picker-outcome [sse-body]
  (let [[_ a b] (re-find #"id=\"picker-feedback\"[^>]*data-outcome=\"([^\"]+)\"|data-outcome=\"([^\"]+)\"[^>]*id=\"picker-feedback\""
                         (str sse-body))]
    (or a b)))

(defn- read-sse-event [^BufferedReader r]
  (loop [lines []]
    (let [line (.readLine r)]
      (cond
        (nil? line) (when (seq lines) (str/join "\n" lines))
        (str/blank? line) (if (seq lines) (str/join "\n" lines) (recur lines))
        :else (recur (conj lines line))))))

(defn- read-remaining-sse [^BufferedReader r]
  (let [sb (StringBuilder.)]
    (loop []
      (when-let [line (.readLine r)]
        (.append sb line)
        (.append sb "\n")
        (recur)))
    (.toString sb)))

(defn- with-timeout [timeout-ms f]
  (let [fut (future (f))
        res (deref fut timeout-ms ::timeout)]
    (when (= ::timeout res)
      (future-cancel fut))
    res))

(defn- html-unescape [s]
  (when s
    (-> s
        (str/replace "&apos;" "'")
        (str/replace "&quot;" "\"")
        (str/replace "&amp;" "&"))))

(defn- form-encode-pairs [pairs]
  (str/join "&" (for [[k v] pairs]
                  (str (URLEncoder/encode (str k) "UTF-8") "=" (URLEncoder/encode (str v) "UTF-8")))))

(def ^:private report-gate-timeout-ms 5000)

(defn- await-report-gate! [gate result-p send-report!]
  (let [signal (deref gate report-gate-timeout-ms :timeout)]
    (if (= :release signal)
      (try
        (send-report!)
        (deliver result-p :sent)
        (catch Throwable _
          (deliver result-p :error)))
      (deliver result-p signal))))

(deftest main-start-picker-flow-sse-resume-save-disable-and-return
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-integrated-main"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        members-file (str (fs/path dir "members.json"))
        client-file (str (fs/path dir "google-client.json"))
        token-file (str (fs/path dir "swamp-token"))
        me (System/getProperty "user.name")
        swamp-token "SYNTHETIC_INTEGRATED_SWAMP_TOKEN_4421"
        run-id "run_INTEGRATED_SENTINEL_8832"
        client-secret "GOCSPX-INTEGRATED-MAIN-SECRET-1190"
        google-id-primary "viki.primary.secret@example.test"
        google-id-school "c_viki-school-secret@group.calendar.example.test"
        viki-def (first (filter #(= "viki" (:member %)) (:definitions world/world)))
        audits (atom [])
        round (atom 0)
        first-discover-started (CountDownLatch. 1)
        allow-first-report (promise)
        first-report-result (promise)
        google (fake-google/start!)
        swamp (start-swamp-mcp!
               run-id
               (fn [{:keys [account-id setup]}]
                 (let [n (swap! round inc)
                       send-report! #(send-uds-line!
                                      setup-sock
                                      {"v"          1
                                       "op"         "report"
                                       "definition" {"id" (:id viki-def) "name" (:name viki-def)}
                                       "member"     "viki"
                                       "accountId"  account-id
                                       "setup"      setup
                                       "complete"   true
                                       "calendars"  [{"providerId" google-id-primary
                                                      "summary"    google-id-primary
                                                      "accessRole" "owner"}
                                                     {"providerId" google-id-school
                                                      "summary"    "School"
                                                      "accessRole" "owner"}]})]
                   (when (= 1 n)
                     (.countDown first-discover-started))
                   (future
                     (if (= 1 n)
                       (await-report-gate! allow-first-report first-report-result send-report!)
                       (send-report!))))))]
    (try
      (spit members-file (json/generate-string {"members"     (:logins world/world)
                                                "admins"      (:admins world/world)
                                                "definitions" (:definitions world/world)}))
      (spit client-file (json/generate-string
                         {"web" {"client_id"     world/client
                                 "client_secret" client-secret
                                 "redirect_uris" [(str fake-google/origin "/oauth/google/callback")]}}))
      (spit token-file (str swamp-token "\n"))
      (let [st (store/start! db {:audit-out (fn [_])})]
        (store/stop! st))
      (world/seed! db (assoc world/world :calendars (:calendars (world/fixture "transport-world"))))
      (with-captured-err
        (fn [err-log]
          (with-redefs [oauth/google-endpoints (:endpoints google)]
            (let [sys (main/start! {:db                   db
                                    :socket               decide
                                    :ui-socket            ui
                                    :setup-socket         setup-sock
                                    :setup-peer-user      me
                                    :members              members-file
                                    :google-origin        fake-google/origin
                                    :google-client-file   client-file
                                    :google-consent       true
                                    :swamp-url            (:url swamp)
                                    :discovery-token-file token-file
                                    :datastar-js          "/* synthetic datastar */"
                                    :audit-out            #(swap! audits conj %)})
                  bridge (tcp-bridge ui)
                  base (:url bridge)
                  expected-live (accounts/return-link fake-google/origin "return=live")
                  expected-dev (accounts/return-link fake-google/origin "return=dev")
                  acct-new "acct_vikinewaaaaaaaaaaaaaaaaaaa"
                  acct-reconn "acct_vikiworkaaaaaaaaaaaaaaaaaa"
                  picker-path (str "/accounts/google/" acct-new "/calendar")]
              (try
                (store/write! (:store sys)
                              {:command    :credential/create
                               :actor      "casey@example.test"
                               :credential {:name        "BRK_ORDINARY"
                                            :vault       "v"
                                            :item        "i"
                                            :field       "f"
                                            :vault-title "V"
                                            :item-title  "I"
                                            :field-label "f"
                                            :header      "Authorization"
                                            :hosts       ["api.example.com"]}})
                (store/write! (:store sys)
                              {:command     :assignment/assign
                               :credentials ["BRK_ORDINARY"]
                               :subjects    ["group:agents"]
                               :mode        "inject"
                               :approval    "auto"
                               :actor       "casey@example.test"})

                (testing "shared two-asset contract combines pages/css and picker/css in one stylesheet"
                  (let [accts-get (http-req base :get "/accounts?return=live"
                                            :headers (login-headers "viki@example.test"))
                        pick-get (http-req base :get (str picker-path "?notice=linked&return=live")
                                           :headers (login-headers "viki@example.test"))
                        accts-assets (mapv second (re-seq #"(?:href|src)=\"(/[A-Za-z0-9_-]{16})\"" (:body accts-get)))
                        pick-assets (mapv second (re-seq #"(?:href|src)=\"(/[A-Za-z0-9_-]{16})\"" (:body pick-get)))
                        css-resp (http-req base :get (first pick-assets)
                                           :headers (login-headers "viki@example.test"))
                        pick-body (or (:body pick-get) "")
                        pick-empty-payload? (str/includes? (or (html-unescape pick-body) "")
                                                           "payload: {}, retryMaxCount: 0")
                        pick-retry-button? (str/includes? pick-body "Retry discovery")
                        pick-fetch-listener? (str/includes? pick-body "data-on:datastar-fetch__document")
                        pick-no-infinite-retry? (not (str/includes? pick-body "retryMaxCount: Infinity"))
                        pick-return-link? (str/includes? pick-body expected-live)]
                    (is (= [200 200 200] (mapv :status [accts-get pick-get css-resp])))
                    (assert-no-store-and-framed! pick-get)
                    (is (= 2 (count pick-assets)))
                    (is (= accts-assets pick-assets))
                    (is (= "max-age=31536000, immutable" (get-in css-resp [:headers "cache-control"])))
                    (is (str/includes? (:body css-resp) ".account-card"))
                    (is (str/includes? (:body css-resp) ".picker-calendar"))
                    (is (str/includes? (:body css-resp) "dialog{box-sizing:border-box;"))
                    (is pick-empty-payload? "picker page initializes discovery with explicit empty payload")
                    (is pick-retry-button? "picker page renders Retry discovery control")
                    (is pick-fetch-listener? "picker page wires document fetch error handler")
                    (is pick-no-infinite-retry? "picker page disables infinite SSE retry")
                    (is pick-return-link? "picker page preserves return link")
                    (is (zero? (count @(:calls swamp))) "GET never starts discovery")))

                (testing "return links follow allowlist and foreign member access fails closed"
                  (let [dev-get (http-req base :get (str picker-path "?return=dev")
                                          :headers (login-headers "viki@example.test"))
                        direct-get (http-req base :get picker-path
                                             :headers (login-headers "viki@example.test"))
                        bad-ret (http-req base :get (str picker-path "?return=https%3A%2F%2Fevil.example")
                                          :headers (login-headers "viki@example.test"))
                        casey-get (http-req base :get picker-path
                                            :headers (login-headers "casey@example.test"))
                        casey-post (json-post base "casey@example.test" picker-path {})
                        casey-save (json-post base "casey@example.test" picker/action-path
                                              {:accountId acct-new :revision "r0" :selections []})
                        missing-id (json-post base "viki@example.test" picker/action-path
                                              {:revision "r0" :selections []})
                        dev-return-link? (str/includes? (or (:body dev-get) "") expected-dev)
                        direct-no-intent? (not (str/includes? (or (:body direct-get) "") "intent://"))
                        bad-ret-no-intent? (not (str/includes? (or (:body bad-ret) "") "intent://"))]
                    (is (= 200 (:status dev-get)))
                    (is dev-return-link? "dev return query renders allowlisted return link")
                    (is direct-no-intent? "direct picker page omits app intent link")
                    (is bad-ret-no-intent? "rejected return query omits app intent link")
                    (is (= [404 404 404 400] (mapv :status [casey-get casey-post casey-save missing-id])))))

                (testing "initial POST {}, mid-open SSE resume on delivered setup ref, report, save, disable, and return"
                  (let [initial-resp (http-client/request {:client  client
                                                           :method  :post
                                                           :uri     (str base picker-path "?return=live")
                                                           :headers (assoc (datastar-headers "viki@example.test")
                                                                           "Content-Type" "application/json")
                                                           :body    "{}"
                                                           :as      :stream
                                                           :throw   false
                                                           :timeout 5000})
                        initial-event (with-open [r (BufferedReader.
                                                     (InputStreamReader. ^InputStream (:body initial-resp) StandardCharsets/UTF_8))]
                                        (with-timeout 5000 #(read-sse-event r)))
                        initial-event-received? (string? initial-event)
                        initial-events (when initial-event-received? (parse-sse-events initial-event))
                        no-initial-signals? (empty? (sse-signals initial-events))
                        initial-loading-html (first (sse-elements initial-events))
                        delivered-stp (second (re-find #"data-setup=\"(stp_[a-z2-7]{20,32})\"" (or initial-loading-html "")))
                        delivered-stp-valid? (boolean (and delivered-stp (re-matches #"stp_[a-z2-7]{20,32}" delivered-stp)))
                        decoded-initial-loading (or (html-unescape initial-loading-html) "")
                        initial-resume-wired? (boolean
                                               (and delivered-stp
                                                    (str/includes?
                                                     decoded-initial-loading
                                                     (str "{payload: {setup: '" delivered-stp "'}, retryMaxCount: 0}"))))
                        initial-resume-label? (str/includes? (or initial-loading-html "") "Resume loading")]
                    (is (= 200 (:status initial-resp)))
                    (assert-no-store-and-framed! initial-resp)
                    (is initial-event-received? "initial SSE delivers loading patch before Swamp reports")
                    (is no-initial-signals? "initial SSE emits no terminal signals before report")
                    (is delivered-stp-valid? "initial SSE loading panel delivers valid setup ref before report")
                    (is initial-resume-wired?
                        "initial loading panel wires explicit authenticated resume on the delivered setup ref without polling")
                    (is initial-resume-label? "initial loading panel renders Resume loading action")
                    (is (.await first-discover-started 5 TimeUnit/SECONDS)
                        "async Swamp discovery call started once")
                    (when delivered-stp
                      (let [resumed-resp (http-client/request {:client  client
                                                               :method  :post
                                                               :uri     (str base picker-path "?return=live")
                                                               :headers (assoc (datastar-headers "viki@example.test")
                                                                               "Content-Type" "application/json")
                                                               :body    (json/generate-string {:setup delivered-stp})
                                                               :as      :stream
                                                               :throw   false
                                                               :timeout 5000})]
                        (with-open [r (BufferedReader.
                                       (InputStreamReader. ^InputStream (:body resumed-resp) StandardCharsets/UTF_8))]
                          (let [resumed-loading-event (with-timeout 5000 #(read-sse-event r))
                                resumed-loading-received? (string? resumed-loading-event)
                                resumed-loading-events (when resumed-loading-received?
                                                         (parse-sse-events resumed-loading-event))
                                no-resumed-signals? (empty? (sse-signals resumed-loading-events))
                                resumed-loading-html (first (sse-elements resumed-loading-events))
                                resumed-stp (second (re-find #"data-setup=\"(stp_[a-z2-7]{20,32})\""
                                                             (or resumed-loading-html "")))
                                decoded-resumed-loading (or (html-unescape resumed-loading-html) "")
                                resumed-stp-matches? (boolean (and delivered-stp (= delivered-stp resumed-stp)))
                                resumed-wiring-present? (str/includes?
                                                         decoded-resumed-loading
                                                         (str "{payload: {setup: '" delivered-stp "'}, retryMaxCount: 0}"))
                                resumed-label-present? (str/includes? (or resumed-loading-html "") "Resume loading")]
                            (is (= 200 (:status resumed-resp)))
                            (assert-no-store-and-framed! resumed-resp)
                            (is resumed-loading-received?
                                "resumed open SSE delivers loading patch before Swamp report is released")
                            (is no-resumed-signals?
                                "resumed open SSE emits no terminal signals before report")
                            (is resumed-stp-matches?
                                "resumed loading patch carries the same browser-delivered setup ref")
                            (is resumed-wiring-present?
                                "resumed loading patch wires explicit authenticated resume on the delivered setup ref without polling")
                            (is resumed-label-present?
                                "resumed loading patch renders Resume loading action")
                            (is (= 1 (count @(:calls swamp)))
                                "open-session resume never redispatches Swamp before report")
                            (when (and resumed-loading-received? resumed-stp-matches?)
                              (deliver allow-first-report :release)
                              (let [report-status (deref first-report-result report-gate-timeout-ms :timeout)]
                                (is (= :sent report-status)
                                    "held Swamp report sent after explicit release before gate timeout")
                                (when (= :sent report-status)
                                  (let [tail-body (with-timeout 5000 #(read-remaining-sse r))
                                        tail-received? (string? tail-body)
                                        start-events (when tail-received? (parse-sse-events tail-body))
                                        start-sigs (sse-signals start-events)
                                        form-html (last (sse-elements start-events))
                                        hiddens (hidden-inputs form-html)
                                        checked (checked-radios form-html)
                                        browser-setup (get hiddens "setup")
                                        candidates (get (first start-sigs) "candidates")
                                        school-id (get (first (filter #(= "School" (get % "name")) candidates)) "calendarId")
                                        primary-id (get (first (filter #(= "Unnamed calendar" (get % "name")) candidates)) "calendarId")
                                        form-setup-matches? (boolean (and delivered-stp (= delivered-stp browser-setup)))
                                        form-has-return-link? (str/includes? (or form-html "") expected-live)
                                        form-refresh-empty-payload? (str/includes?
                                                                     (or (html-unescape form-html) "")
                                                                     "payload: {}, retryMaxCount: 0")]
                                    (is tail-received?
                                        "resumed SSE delivers terminal report and closes after release")
                                    (is (= 1 (count @(:calls swamp))))
                                    (is (= 1 (count start-sigs)))
                                    (is (= "reported" (get (first start-sigs) "state")))
                                    (is (= {primary-id "off" school-id "off"} checked)
                                        "fresh link never preselects primary or owned calendars")
                                    (is form-setup-matches?
                                        "reported picker form carries the same browser-delivered setup ref")
                                    (is (= acct-new (get hiddens "accountId") (get hiddens "formAccountId")))
                                    (is (= "live" (get hiddens "return")))
                                    (is form-has-return-link? "reported picker form preserves return link")
                                    (is form-refresh-empty-payload?
                                        "reported picker form refresh uses explicit empty payload")

                                    (testing "post-report resume uses browser-received setup ref via query and JSON body without re-running discovery"
                                      (let [calls-before (count @(:calls swamp))
                                            res-query (json-post base "viki@example.test"
                                                                 (str picker-path "?setup=" browser-setup "&return=live")
                                                                 {})
                                            res-body (json-post base "viki@example.test"
                                                                (str picker-path "?return=live")
                                                                {:setup browser-setup})
                                            foreign-res (json-post base "casey@example.test"
                                                                   (str "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?setup=" browser-setup)
                                                                   {})]
                                        (is (= [200 200 404] (mapv :status [res-query res-body foreign-res])))
                                        (assert-no-store-and-framed! res-query)
                                        (assert-no-store-and-framed! res-body)
                                        (is (= start-sigs (sse-signals (parse-sse-events (:body res-query)))))
                                        (is (= start-sigs (sse-signals (parse-sse-events (:body res-body)))))
                                        (is (= calls-before (count @(:calls swamp)))
                                            "explicit resume never starts a new Swamp discovery run")))

                                    (testing "saving selected calendar updates SQLite, /api/v1/connectors, and detail page"
                                      (let [save-resp (http-req base :post picker/action-path
                                                                :headers (assoc (datastar-headers "viki@example.test")
                                                                                "Content-Type" "application/x-www-form-urlencoded")
                                                                :body (form-encode-pairs [["accountId" (get hiddens "accountId")]
                                                                                          ["formAccountId" (get hiddens "formAccountId")]
                                                                                          ["setup" browser-setup]
                                                                                          ["revision" (get hiddens "revision")]
                                                                                          ["return" "live"]
                                                                                          [(str "access[" school-id "]") "edit"]
                                                                                          [(str "access[" primary-id "]") "off"]]))
                                            replay-resp (http-req base :post picker/action-path
                                                                  :headers (assoc (datastar-headers "viki@example.test")
                                                                                  "Content-Type" "application/x-www-form-urlencoded")
                                                                  :body (form-encode-pairs [["accountId" (get hiddens "accountId")]
                                                                                            ["formAccountId" (get hiddens "formAccountId")]
                                                                                            ["setup" browser-setup]
                                                                                            ["revision" (get hiddens "revision")]
                                                                                            [(str "access[" school-id "]") "read"]]))
                                            disc-resp (http-req base :get "/api/v1/connectors"
                                                                :headers (login-headers "viki@example.test"))
                                            disc-doc (json/parse-string (:body disc-resp) true)
                                            disc-acct (first (filter #(= acct-new (:accountId %))
                                                                     (get-in disc-doc [:connectors 0 :accounts])))
                                            detail-page (render-page base "viki@example.test"
                                                                     (str "/accounts/google/" acct-new "?return=live"))
                                            list-page (render-page base "viki@example.test" "/accounts/google?return=live")
                                            saved-count-text? (str/includes? (or (:body save-resp) "") "Saved 1 calendar.")
                                            saved-empty-payload? (str/includes?
                                                                  (or (html-unescape (:body save-resp)) "")
                                                                  "payload: {}, retryMaxCount: 0")
                                            saved-return-link? (str/includes? (or (:body save-resp) "") expected-live)
                                            picker-href (str "href=\"" picker-path "?return=live\"")
                                            list-body (or (:body list-page) "")
                                            list-has-picker-link? (str/includes? list-body picker-href)
                                            list-has-choose-calendars? (str/includes? list-body "Choose calendars")
                                            detail-body (or (:body detail-page) "")
                                            detail-has-school? (str/includes? detail-body "School")
                                            detail-has-picker-link? (str/includes? detail-body picker-href)
                                            detail-has-choose-calendars? (str/includes? detail-body "Choose calendars")
                                            detail-has-disable-guidance? (str/includes? detail-body "save with no calendars selected")
                                            detail-return-link? (str/includes? detail-body expected-live)]
                                        (is (= 200 (:status save-resp)))
                                        (assert-no-store-and-framed! save-resp)
                                        (is (= "saved" (picker-outcome (:body save-resp))))
                                        (is saved-count-text? "saved panel confirms saved calendar count")
                                        (is saved-empty-payload? "saved panel refresh uses explicit empty payload")
                                        (is saved-return-link? "saved panel preserves return link")
                                        (is (= "stale_form" (picker-outcome (:body replay-resp))))
                                        (is (= 200 (:status disc-resp)))
                                        (is (= "connected" (:state disc-acct)))
                                        (is (= 200 (:status list-page)))
                                        (is list-has-picker-link? "account list page links to calendar picker with return query")
                                        (is list-has-choose-calendars? "account list page offers Choose calendars")
                                        (is (= 200 (:status detail-page)))
                                        (is detail-has-school? "account detail page lists saved calendar")
                                        (is detail-has-picker-link? "account detail page links to calendar picker with return query")
                                        (is detail-has-choose-calendars? "account detail page offers Choose calendars")
                                        (is detail-has-disable-guidance? "account detail page renders disable guidance")
                                        (is detail-return-link? "account detail page preserves return link")))

                                    (testing "saving all calendars off disables Calendar without revoking Google"
                                      (let [refresh-sse (json-post base "viki@example.test" (str picker-path "?return=live") {})
                                            refresh-html (last (sse-elements (parse-sse-events (:body refresh-sse))))
                                            h2 (hidden-inputs refresh-html)
                                            checked2 (checked-radios refresh-html)
                                            disable-resp (http-req base :post picker/action-path
                                                                   :headers (assoc (datastar-headers "viki@example.test")
                                                                                   "Content-Type" "application/x-www-form-urlencoded")
                                                                   :body (form-encode-pairs [["accountId" (get h2 "accountId")]
                                                                                             ["formAccountId" (get h2 "formAccountId")]
                                                                                             ["setup" (get h2 "setup")]
                                                                                             ["revision" (get h2 "revision")]
                                                                                             ["return" "live"]
                                                                                             [(str "access[" school-id "]") "off"]
                                                                                             [(str "access[" primary-id "]") "off"]]))
                                            disc-resp (http-req base :get "/api/v1/connectors"
                                                                :headers (login-headers "viki@example.test"))
                                            disc-acct (first (filter #(= acct-new (:accountId %))
                                                                     (get-in (json/parse-string (:body disc-resp) true)
                                                                             [:connectors 0 :accounts])))
                                            reopen-sse (json-post base "viki@example.test" picker-path {})
                                            reopen-checked (checked-radios (last (sse-elements (parse-sse-events (:body reopen-sse)))))
                                            disable-body (or (:body disable-resp) "")
                                            disable-turned-off? (str/includes? disable-body "Calendar turned off")
                                            disable-return-link? (str/includes? disable-body expected-live)
                                            link-credential-present? (some? (store/read (:store sys)
                                                                                        #(connections/link-credential % "viki" acct-new)))
                                            no-revoke-calls? (empty? (fake-google/calls google :revoke))]
                                        (is (= {primary-id "off" school-id "edit"} checked2))
                                        (is (= 200 (:status disable-resp)))
                                        (is (= "saved" (picker-outcome (:body disable-resp))))
                                        (is disable-turned-off? "disable save panel confirms Calendar turned off")
                                        (is disable-return-link? "disable save panel preserves return link")
                                        (is (= "disabled" (:state disc-acct)))
                                        (is link-credential-present? "disabling Calendar preserves stored Google credential")
                                        (is no-revoke-calls? "disabling Calendar makes no Google revocation calls")
                                        (is (= {primary-id "off" school-id "off"} reopen-checked)
                                            "re-opening picker after disable has no default selections")))

                                    (testing "reconnect_required link hides Choose calendars on detail and renders reconnect guidance on picker without calling Swamp"
                                      (let [calls-before (count @(:calls swamp))
                                            reconn-detail (render-page base "viki@example.test"
                                                                       (str "/accounts/google/" acct-reconn "?return=live"))
                                            reconn-get (http-req base :get (str "/accounts/google/" acct-reconn "/calendar?return=live")
                                                                 :headers (login-headers "viki@example.test"))
                                            reconn-post (json-post base "viki@example.test"
                                                                   (str "/accounts/google/" acct-reconn "/calendar?return=live")
                                                                   {})
                                            reconn-save (json-post base "viki@example.test" picker/action-path
                                                                   {:accountId acct-reconn :revision "r0" :selections []})
                                            reconn-detail-body (or (:body reconn-detail) "")
                                            reconn-get-body (or (:body reconn-get) "")
                                            reconn-detail-unavailable? (str/includes? reconn-detail-body "Unavailable until reconnected")
                                            reconn-detail-hides-choose? (not (str/includes? reconn-detail-body "Choose calendars"))
                                            reconn-detail-return-link? (str/includes? reconn-detail-body expected-live)
                                            reconn-get-reconnect? (str/includes? reconn-get-body "Reconnect account")
                                            reconn-get-no-init? (not (str/includes? reconn-get-body "data-init"))
                                            reconn-get-return-link? (str/includes? reconn-get-body expected-live)]
                                        (is (= [200 200 200 200] (mapv :status [reconn-detail reconn-get reconn-post reconn-save])))
                                        (is reconn-detail-unavailable? "reconnect-required detail page shows unavailable notice")
                                        (is reconn-detail-hides-choose? "reconnect-required detail page hides Choose calendars")
                                        (is reconn-detail-return-link? "reconnect-required detail page preserves return link")
                                        (is reconn-get-reconnect? "reconnect-required picker page renders reconnect guidance")
                                        (is reconn-get-no-init? "reconnect-required picker page omits discovery init")
                                        (is reconn-get-return-link? "reconnect-required picker page preserves return link")
                                        (is (= [{"state" "failed" "reason" "reconnect_required"}]
                                               (sse-signals (parse-sse-events (:body reconn-post)))))
                                        (is (= "reconnect_required" (picker-outcome (:body reconn-save))))
                                        (is (= calls-before (count @(:calls swamp))))))

                                    (testing "ordinary decide socket stays working and no secrets leak"
                                      (let [dec-ans (send-uds-line! decide
                                                                    {:op         "decide"
                                                                     :identity   "tag:t3-alice"
                                                                     :node       "t3-alice"
                                                                     :groups     ["agents"]
                                                                     :modes      ["inject"]
                                                                     :credential "BRK_ORDINARY"
                                                                     :host       "api.example.com"
                                                                     :header     "Authorization"
                                                                     :mode       "inject"})
                                            named-sentinels [["swamp-token" swamp-token]
                                                             ["run-id" run-id]
                                                             ["client-secret" client-secret]
                                                             ["google-id-primary" google-id-primary]
                                                             ["google-id-school" google-id-school]]
                                            surfaces (str initial-event "\n" resumed-loading-event "\n" tail-body
                                                          "\n" (pr-str @audits) "\n" err-log)
                                            positive-detected? (boolean
                                                                (some (fn [[_ s]]
                                                                        (str/includes? (str "positive:" google-id-school) s))
                                                                      named-sentinels))]
                                        (is (= "allow" (:decision dec-ans)))
                                        (is positive-detected? "positive control detects sentinel string")
                                        (doseq [[label s] named-sentinels]
                                          (let [leaked? (str/includes? surfaces s)]
                                            (is (false? leaked?) (str "unexpected secret leak for " label))))))))))))))))
                (finally
                  (deliver allow-first-report :abort)
                  ((:stop bridge))
                  (main/stop! sys)))))))
      (finally
        ((:stop! swamp))
        (fake-google/stop! google)
        (fs/delete-tree dir)))))

(deftest secret-hygiene-across-pages-redirects-audits-and-logs
  (with-captured-err
    (fn [err-log]
      (with-broker {:consent? true}
        (fn [{:keys [base store google audits]}]
          (let [subject "100000000000000999999"
                email (str subject "@example.test")
                start-resp (json-post base "casey@example.test" "/accounts/action/google-connect" {:intent "add" :return "live"})
                auth-url (extract-redirect (:body start-resp))
                cookie (extract-oauth-cookie-value (extract-set-cookie start-resp))
                cb-params (fake-google/consent! google auth-url subject)
                cb-resp (callback-get base "casey@example.test" cb-params (str accounts/oauth-cookie-name "=" cookie))
                acct-id (location-account-id (get-in cb-resp [:headers "location"]))
                list-page (render-page base "casey@example.test" "/accounts/google")
                detail-page (render-page base "casey@example.test" (str "/accounts/google/" acct-id))
                label-resp (form-post base "casey@example.test" "/accounts/action/google-label"
                                      {:accountId acct-id :label "My Calendar"})
                disc-resp (json-post base "casey@example.test" "/accounts/action/google-disconnect"
                                     {:accountId acct-id :confirm acct-id :return "live"})
                sentinels (vec (distinct (concat [fake-google/client-secret subject email cookie (cb-params "code") (cb-params "state")]
                                                 (fake-google/tokens google))))
                surfaces {:callback-loc (get-in cb-resp [:headers "location"])
                          :callback-body (:body cb-resp)
                          :list-page    (:body list-page)
                          :detail-page  (:body detail-page)
                          :label-resp   (:body label-resp)
                          :disc-resp    (:body disc-resp)
                          :audits       (json/generate-string @audits)
                          :db-audits    (json/generate-string (store/read store #(store/audit % {} 200)))
                          :err-log      (str err-log)}]
            (is (= 303 (:status cb-resp)))
            (is (some? acct-id))
            (is (some #(str/includes? (str auth-url " " cookie " " (pr-str cb-params)) %) sentinels)
                "positive control: sentinel scanner detects live OAuth values")
            (doseq [[surface text] surfaces
                    sentinel sentinels]
              (is (not (str/includes? (str text) sentinel))
                  (str (name surface) " leaked sentinel " sentinel)))))))))

(deftest main-start-keeps-consent-off-and-preserves-ordinary-decisions
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-accounts-main"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        members-file (str (fs/path dir "members.json"))
        client-file (str (fs/path dir "google-client.json"))]
    (try
      (spit members-file (json/generate-string {"members"     (:logins world/world)
                                                "admins"      (:admins world/world)
                                                "definitions" (:definitions world/world)}))
      (spit client-file (json/generate-string
                         {"web" {"client_id"     fake-google/client-id
                                 "client_secret" "GOCSPX-MAIN-TEST-SECRET"
                                 "redirect_uris" [(str fake-google/origin "/oauth/google/callback")]}}))
      (let [sys (main/start! {:db                 db
                              :socket             decide
                              :ui-socket          ui
                              :members            members-file
                              :google-origin      fake-google/origin
                              :google-client-file client-file
                              :datastar-js        ""
                              :audit-out          (fn [_])})
            bridge (tcp-bridge ui)]
        (try
          (store/write! (:store sys)
                        {:command    :credential/create
                         :actor      "casey@example.test"
                         :credential {:name        "BRK_ORDINARY"
                                      :vault       "v"
                                      :item        "i"
                                      :field       "f"
                                      :vault-title "V"
                                      :item-title  "I"
                                      :field-label "f"
                                      :header      "Authorization"
                                      :hosts       ["api.example.com"]}})
          (store/write! (:store sys)
                        {:command     :assignment/assign
                         :credentials ["BRK_ORDINARY"]
                         :subjects    ["group:agents"]
                         :mode        "inject"
                         :approval    "auto"
                         :actor       "casey@example.test"})
          (is (= false (get-in sys [:http :ctx :connectors :consent-enabled?])))
          (let [page (render-page (:url bridge) "viki@example.test" "/accounts/google?return=live")
                connect-resp (json-post (:url bridge) "viki@example.test" "/accounts/action/google-connect" {:intent "add"})
                decide-res (store/write! (:store sys)
                                         {:command :decide
                                          :request (domain/parse-request
                                                    {:op "decide" :identity "tag:t3-alice" :node "t3-alice"
                                                     :groups ["agents"] :modes ["inject"] :credential "BRK_ORDINARY"
                                                     :host "api.example.com" :header "Authorization" :mode "inject"})})]
            (is (= 200 (:status page)))
            (is (str/includes? (:body page) "Return to Mycroft"))
            (is (str/includes? (:body page) "Connecting Google accounts is not available yet."))
            (is (nil? (extract-set-cookie connect-resp)))
            (is (= "allow" (:decision decide-res))))
          (finally
            ((:stop bridge))
            (main/stop! sys))))
      (finally
        (fs/delete-tree dir)))))

(defn- with-main-seeded
  "Starts `main/start!` against a seeded world DB with `opts-fn` receiving
  `{:dir :db :decide :ui :members-file :client-file :token-file :me}` and
  returning the `main/start!` options map. Passes `{:sys :base :google}`."
  [opts-fn f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-picker-avail"})
        db (str (fs/path dir "broker.db"))
        decide (str (fs/path dir "decide.sock"))
        ui (str (fs/path dir "ui.sock"))
        members-file (str (fs/path dir "members.json"))
        client-file (str (fs/path dir "google-client.json"))
        token-file (str (fs/path dir "swamp-token"))
        me (System/getProperty "user.name")
        google (fake-google/start!)]
    (try
      (spit members-file (json/generate-string {"members"     (:logins world/world)
                                                "admins"      (:admins world/world)
                                                "definitions" (:definitions world/world)}))
      (spit client-file (json/generate-string
                         {"web" {"client_id"     world/client
                                 "client_secret" "GOCSPX-PICKER-AVAIL-TEST-SECRET"
                                 "redirect_uris" [(str fake-google/origin "/oauth/google/callback")]}}))
      (spit token-file "SYNTHETIC_PICKER_AVAIL_SWAMP_TOKEN\n")
      (let [st (store/start! db {:audit-out (fn [_])})]
        (store/stop! st))
      (world/seed! db (assoc world/world :calendars (:calendars (world/fixture "transport-world"))))
      (seed-fake-google-world! google)
      (with-captured-err
        (fn [_]
          (with-redefs [oauth/google-endpoints (:endpoints google)]
            (let [sys (main/start! (merge {:db          db
                                           :socket      decide
                                           :ui-socket   ui
                                           :members     members-file
                                           :datastar-js ""
                                           :audit-out   (fn [_])}
                                          (opts-fn {:dir          dir
                                                    :db           db
                                                    :decide       decide
                                                    :ui           ui
                                                    :members-file members-file
                                                    :client-file  client-file
                                                    :token-file   token-file
                                                    :me           me})))
                  bridge (tcp-bridge ui)]
              (try
                (f {:sys sys :base (:url bridge) :google google})
                (finally
                  ((:stop bridge))
                  (main/stop! sys)))))))
      (finally
        (fake-google/stop! google)
        (fs/delete-tree dir)))))

(deftest picker-availability-gates-account-pages-across-google-and-dependency-failures
  (let [expected-live (accounts/return-link fake-google/origin "return=live")
        expected-dev (accounts/return-link fake-google/origin "return=dev")]

    (testing "failed Google OAuth startup hides Choose calendars and disable guidance even when setup and discovery run"
      (with-main-seeded
        (fn [{:keys [dir token-file me]}]
          (let [bad-client (str (fs/path dir "bad-google-client.json"))]
            (spit bad-client "{invalid-json")
            {:google-origin        fake-google/origin
             :google-client-file   bad-client
             :google-consent       true
             :setup-socket         (str (fs/path dir "setup.sock"))
             :setup-peer-user      me
             :swamp-url            "http://127.0.0.1:1"
             :discovery-token-file token-file}))
        (fn [{:keys [sys base]}]
          (is (= {:google :failed :setup :running :discovery :running}
                 (update-vals (select-keys (get-in sys [:http :ctx :connectors :status])
                                           [:google :setup :discovery])
                              :state)))
          (is (= [404 404 404]
                 (mapv :status [(http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                          :headers (login-headers "casey@example.test"))
                                (json-post base "casey@example.test" "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar" {})
                                (json-post base "casey@example.test" picker/action-path
                                           {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :revision "r0" :selections []})])))
          (let [connected (render-page base "casey@example.test"
                                       "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=live")
                disabled (render-page base "viki@example.test"
                                      "/accounts/google/acct_vikinewaaaaaaaaaaaaaaaaaaa?return=dev")
                reconnect (render-page base "viki@example.test"
                                       "/accounts/google/acct_vikiworkaaaaaaaaaaaaaaaaaa?return=live")
                label-resp (form-post base "casey@example.test" "/accounts/action/google-label"
                                      {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label "Renamed During Outage"})]
            (doseq [[label page expected-ret path]
                    [["connected" connected expected-live "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=live"]
                     ["disabled" disabled expected-dev "/accounts/google/acct_vikinewaaaaaaaaaaaaaaaaaaa?return=dev"]
                     ["reconnect" reconnect expected-live "/accounts/google/acct_vikiworkaaaaaaaaaaaaaaaaaa?return=live"]]]
              (testing label
                (is (= 200 (:status page)))
                (is (str/includes? (:body page) "Google Calendar is temporarily unavailable."))
                (is (str/includes? (:body page) (str "href=\"" path "\"")))
                (is (str/includes? (:body page) expected-ret))
                (is (str/includes? (:body page) "id=\"label-form\""))
                (is (not (str/includes? (:body page) "Choose calendars")))
                (is (not (str/includes? (:body page) "/calendar")))
                (is (not (str/includes? (:body page) "save with no calendars selected")))
                (is (= 1 (count (re-seq #"<div class=\"message error\" role=\"alert\">" (:body page)))))
                (is (str/includes? (:body page) "Reconnecting is unavailable while Google OAuth is down."))
                (is (str/includes? (:body page) "Disconnecting is unavailable while Google OAuth is not running."))))
            (is (str/includes? (:body connected) "Calendar selection is temporarily unavailable while Google OAuth is down."))
            (is (str/includes? (:body disabled) "No calendars are selected. Calendar access is disabled for this account."))
            (is (str/includes? (:body disabled) "Calendar selection is temporarily unavailable while Google OAuth is down."))
            (is (str/includes? (:body reconnect) "Reconnect required"))
            (is (str/includes? (:body reconnect) "Calendar access and selection are unavailable until you reconnect this Google account."))
            (is (= 200 (:status label-resp)))
            (is (str/includes? (:body label-resp) "Label saved."))))))

    (doseq [[dep-label opts-builder expected-status]
            [["setup socket failed"
              (fn [{:keys [dir client-file token-file me]}]
                (let [bad-sock (str (fs/path dir "not-a-socket"))]
                  (spit bad-sock "regular file")
                  {:google-origin        fake-google/origin
                   :google-client-file   client-file
                   :google-consent       true
                   :setup-socket         bad-sock
                   :setup-peer-user      me
                   :swamp-url            "http://127.0.0.1:1"
                   :discovery-token-file token-file}))
              {:google :running :setup :failed :discovery :failed :authorize :disabled}]

             ["discovery token failed"
              (fn [{:keys [dir client-file me]}]
                {:google-origin        fake-google/origin
                 :google-client-file   client-file
                 :google-consent       true
                 :setup-socket         (str (fs/path dir "setup.sock"))
                 :setup-peer-user      me
                 :swamp-url            "http://127.0.0.1:1"
                 :discovery-token-file (str (fs/path dir "missing-token"))})
              {:google :running :setup :running :discovery :failed :authorize :disabled}]

             ["authorize socket failed"
              (fn [{:keys [dir client-file token-file me]}]
                (let [bad-auth (str (fs/path dir "bad-auth-socket"))]
                  (spit bad-auth "regular file")
                  {:google-origin        fake-google/origin
                   :google-client-file   client-file
                   :google-consent       true
                   :setup-socket         (str (fs/path dir "setup.sock"))
                   :setup-peer-user      me
                   :swamp-url            "http://127.0.0.1:1"
                   :discovery-token-file token-file
                   :authorize-socket     bad-auth
                   :authorize-peer-user  me}))
              {:google :running :setup :running :discovery :running :authorize :failed}]]]
      (testing (str "picker dependency failure (" dep-label ") gates picker, shows retry alert, and keeps management and disconnect working")
        (with-main-seeded
          opts-builder
          (fn [{:keys [sys base]}]
            (is (= expected-status
                   (update-vals (select-keys (get-in sys [:http :ctx :connectors :status])
                                             [:google :setup :discovery :authorize])
                                :state)))
            (when (not= :running (:discovery expected-status))
              (let [picker-get (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                         :headers (login-headers "casey@example.test"))
                    picker-post (json-post base "casey@example.test"
                                           "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar" {})]
                (is (= [200 200] (mapv :status [picker-get picker-post])))
                (is (not (str/includes? (:body picker-get) "data-init")))
                (is (str/includes? (:body picker-get) "Could not reach the calendar service."))
                (is (= [{"state" "failed" "reason" "swamp_unavailable"}]
                       (sse-signals (parse-sse-events (:body picker-post)))))))
            (let [casey-list (render-page base "casey@example.test" "/accounts/google?return=live")
                  viki-list (render-page base "viki@example.test" "/accounts/google?return=live")
                  connected (render-page base "casey@example.test"
                                         "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=dev")
                  disabled (render-page base "viki@example.test"
                                        "/accounts/google/acct_vikinewaaaaaaaaaaaaaaaaaaa?return=live")
                  reconnect (render-page base "viki@example.test"
                                         "/accounts/google/acct_vikiworkaaaaaaaaaaaaaaaaaa?return=live")
                  label-resp (form-post base "casey@example.test" "/accounts/action/google-label"
                                        {:accountId "acct_caseypersonalaaaaaaaaaaaaa" :label "Updated Label"})
                  disc-resp (json-post base "casey@example.test" "/accounts/action/google-disconnect"
                                       {:accountId "acct_caseysharedaaaaaaaaaaaaaaa"
                                        :confirm   "acct_caseysharedaaaaaaaaaaaaaaa"
                                        :return    "dev"})]
              (is (= 200 (:status casey-list)))
              (is (str/includes? (:body casey-list) "Calendar selection is temporarily unavailable."))
              (is (str/includes? (:body casey-list) "role=\"alert\""))
              (is (str/includes? (:body casey-list) "href=\"/accounts/google?return=live\""))
              (is (str/includes? (:body casey-list) "href=\"/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=live\""))
              (is (str/includes? (:body casey-list) "Add another Google account"))
              (is (str/includes? (:body casey-list) "Retry revocation"))
              (is (str/includes? (:body casey-list) expected-live))
              (is (not (str/includes? (:body casey-list) "Choose calendars")))
              (is (not (str/includes? (:body casey-list) "/calendar")))

              (is (= 200 (:status viki-list)))
              (is (str/includes? (:body viki-list) "Reconnect"))
              (is (not (str/includes? (:body viki-list) "Choose calendars")))

              (is (= 200 (:status connected)))
              (is (not (str/includes? (:body connected) "Google OAuth configuration could not be loaded")))
              (is (str/includes? (:body connected) "Calendar selection is temporarily unavailable."))
              (is (= 1 (count (re-seq #"<div class=\"message error\" role=\"alert\">" (:body connected)))))
              (is (str/includes? (:body connected) "href=\"/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=dev\""))
              (is (str/includes? (:body connected) "Try again"))
              (is (str/includes? (:body connected) "href=\"/accounts/google?return=dev\""))
              (is (str/includes? (:body connected) expected-dev))
              (is (not (str/includes? (:body connected) "Choose calendars")))
              (is (not (str/includes? (:body connected) "/calendar")))
              (is (not (str/includes? (:body connected) "save with no calendars selected")))
              (is (str/includes? (:body connected) "id=\"label-form\""))
              (is (str/includes? (:body connected) "Reconnect Google account"))
              (is (str/includes? (:body connected) "Disconnect Google account"))
              (is (str/includes? (:body connected) "id=\"disconnect-dialog\""))

              (is (= 200 (:status disabled)))
              (is (str/includes? (:body disabled) "No calendars are selected. Calendar access is disabled for this account."))
              (is (str/includes? (:body disabled) "Calendar selection is temporarily unavailable."))
              (is (str/includes? (:body disabled) "href=\"/accounts/google/acct_vikinewaaaaaaaaaaaaaaaaaaa?return=live\""))
              (is (str/includes? (:body disabled) "Disconnect Google account"))
              (is (str/includes? (:body disabled) expected-live))
              (is (not (str/includes? (:body disabled) "Choose calendars")))
              (is (not (str/includes? (:body disabled) "save with no calendars selected")))

              (is (= 200 (:status reconnect)))
              (is (str/includes? (:body reconnect) "Reconnect required"))
              (is (str/includes? (:body reconnect) "Unavailable until reconnected"))
              (is (str/includes? (:body reconnect) "Calendar access and selection are unavailable until you reconnect this Google account."))
              (is (str/includes? (:body reconnect) "Reconnect Google account"))
              (is (str/includes? (:body reconnect) "Disconnect Google account"))
              (is (str/includes? (:body reconnect) expected-live))
              (is (not (str/includes? (:body reconnect) "Choose calendars")))
              (is (not (str/includes? (:body reconnect) "save with no calendars selected")))

              (is (= 200 (:status label-resp)))
              (is (str/includes? (:body label-resp) "Label saved."))
              (is (= 200 (:status disc-resp)))
              (is (= "/accounts/google?notice=kept_for_others&return=dev"
                     (extract-redirect (:body disc-resp)))))))))

    (testing "running Google OAuth without picker setup/discovery configured hides Choose calendars without error outage"
      (with-main-seeded
        (fn [{:keys [client-file]}]
          {:google-origin      fake-google/origin
           :google-client-file client-file
           :google-consent     true})
        (fn [{:keys [sys base]}]
          (is (= {:google :running :setup :disabled :discovery :disabled :authorize :disabled}
                 (update-vals (select-keys (get-in sys [:http :ctx :connectors :status])
                                           [:google :setup :discovery :authorize])
                              :state)))
          (let [list-page (render-page base "casey@example.test" "/accounts/google?return=live")
                connected (render-page base "casey@example.test"
                                       "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=live")
                disabled (render-page base "viki@example.test"
                                      "/accounts/google/acct_vikinewaaaaaaaaaaaaaaaaaaa?return=live")
                reconnect (render-page base "viki@example.test"
                                       "/accounts/google/acct_vikiworkaaaaaaaaaaaaaaaaaa?return=live")]
            (is (= 200 (:status list-page)))
            (is (str/includes? (:body list-page) "href=\"/accounts/google/acct_caseypersonalaaaaaaaaaaaaa?return=live\""))
            (is (not (str/includes? (:body list-page) "Choose calendars")))
            (is (not (str/includes? (:body list-page) "<div class=\"message error\" role=\"alert\">")))
            (is (str/includes? (:body list-page) expected-live))

            (is (= 200 (:status connected)))
            (is (str/includes? (:body connected) "Calendar selection is not available yet."))
            (is (not (str/includes? (:body connected) "Choose calendars")))
            (is (not (str/includes? (:body connected) "save with no calendars selected")))
            (is (not (str/includes? (:body connected) "<div class=\"message error\" role=\"alert\">")))
            (is (str/includes? (:body connected) "id=\"label-form\""))
            (is (str/includes? (:body connected) "Reconnect Google account"))
            (is (str/includes? (:body connected) "Disconnect Google account"))
            (is (str/includes? (:body connected) expected-live))

            (is (= 200 (:status disabled)))
            (is (str/includes? (:body disabled) "No calendars are selected. Calendar access is disabled for this account."))
            (is (str/includes? (:body disabled) "Calendar selection is not available yet."))
            (is (not (str/includes? (:body disabled) "Choose calendars")))
            (is (str/includes? (:body disabled) "Disconnect Google account"))

            (is (= 200 (:status reconnect)))
            (is (str/includes? (:body reconnect) "Reconnect required"))
            (is (str/includes? (:body reconnect) "Calendar access and selection are unavailable until you reconnect this Google account."))
            (is (str/includes? (:body reconnect) "Reconnect Google account"))))))))
