(ns ts-broker.fake-google
  "A Google OAuth server for tests, on 127.0.0.1. It serves the token,
  revocation and signing certificate endpoints with Google's shapes,
  signs ID tokens with a key made at start, and checks PKCE, the client
  and every credential it is shown. Its tokens are synthetic.

  Tests stand in for the browser with [[consent!]], which reads an
  authorization URL as Google would and returns the callback's
  parameters. [[script!]] sets how refresh and revocation answer."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [org.httpkit.server :as server]
   [ts-broker.oauth :as oauth])
  (:import
   [java.io ByteArrayOutputStream]
   [java.net URI URLDecoder]
   [java.nio.charset StandardCharsets]
   [java.security KeyPairGenerator Signature]
   [java.time Instant ZoneOffset]
   [java.time.format DateTimeFormatter]
   [java.util Base64]))

(def client-id "client-1.apps.googleusercontent.com")
(def client-secret "fake-client-secret")
(def origin "https://moot-broker.example.ts.net")

;; A self-signed X.509 certificate in DER, enough for CertificateFactory

(defn- der-length [n]
  (cond
    (< n 128) [n]
    (< n 256) [0x81 n]
    :else [0x82 (bit-shift-right n 8) (bit-and n 0xff)]))

(defn- der [tag & parts]
  (let [out (ByteArrayOutputStream.)
        body (ByteArrayOutputStream.)]
    (doseq [^bytes p parts] (.write body p 0 (alength p)))
    (.write out (int tag))
    (doseq [b (der-length (.size body))] (.write out (int b)))
    (.write out (.toByteArray body) 0 (.size body))
    (.toByteArray out)))

(defn- raw [& bs] (byte-array (map unchecked-byte bs)))

(def ^:private sha256-rsa (der 0x30 (raw 0x06 0x09 0x2a 0x86 0x48 0x86 0xf7 0x0d 0x01 0x01 0x0b) (raw 0x05 0x00)))

(defn- cn-name [^String cn]
  (der 0x30 (der 0x31 (der 0x30 (raw 0x06 0x03 0x55 0x04 0x03) (der 0x0c (.getBytes cn StandardCharsets/UTF_8))))))

(defn- utc-time [^Instant t]
  (der 0x17 (.getBytes (.format (.withZone (DateTimeFormatter/ofPattern "yyMMddHHmmss'Z'") ZoneOffset/UTC) t)
                       StandardCharsets/US_ASCII)))

(defn- sign ^bytes [private-key ^bytes data]
  (.sign (doto (Signature/getInstance "SHA256withRSA") (.initSign private-key) (.update data))))

(defn- certificate-pem
  "Returns a self-signed PEM certificate for `key-pair`."
  [key-pair]
  (let [now (Instant/now)
        tbs (der 0x30
                 (der 0x02 (raw 0x01))
                 sha256-rsa
                 (cn-name "fake-google")
                 (der 0x30 (utc-time (.minusSeconds now 86400)) (utc-time (.plusSeconds now 86400)))
                 (cn-name "fake-google")
                 (.getEncoded (.getPublic key-pair)))
        cert (der 0x30 tbs sha256-rsa (der 0x03 (raw 0x00) (sign (.getPrivate key-pair) tbs)))]
    (str "-----BEGIN CERTIFICATE-----\n"
         (.encodeToString (Base64/getMimeEncoder 64 (.getBytes "\n" StandardCharsets/US_ASCII)) cert)
         "\n-----END CERTIFICATE-----\n")))

(defn- key-pair []
  (.generateKeyPair (doto (KeyPairGenerator/getInstance "RSA") (.initialize 2048))))

;; ID tokens

(defn- b64 [^bytes b]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) b))

(defn- b64-json [m]
  (b64 (.getBytes ^String (json/generate-string m) StandardCharsets/UTF_8)))

(defn id-token
  "Returns an ID token with `claims`, signed by `key-pair` under `kid`."
  [key-pair kid claims]
  (let [signed (str (b64-json {:alg "RS256" :kid kid :typ "JWT"}) "." (b64-json claims))]
    (str signed "." (b64 (sign (.getPrivate key-pair) (.getBytes signed StandardCharsets/US_ASCII))))))

;; Server

(defn- form [body]
  (into {} (for [pair (str/split (or body "") #"&")
                 :let [[k v] (str/split pair #"=" 2)]
                 :when (seq k)]
             [(URLDecoder/decode k "UTF-8") (URLDecoder/decode (or v "") "UTF-8")])))

(defn- answer [status body & {:as headers}]
  {:status status :headers (merge {"Content-Type" "application/json"} headers) :body (json/generate-string body)})

(defn- mint! [state prefix]
  (str prefix "-" (:n (swap! state update :n inc))))

(defn- call! [state kind m]
  (swap! state update :calls conj (assoc m :kind kind)))

(defn- client-ok? [params]
  (and (= client-id (params "client_id")) (= client-secret (params "client_secret"))))

(defn- token-response [state {:keys [subject scopes]} extra]
  (let [access (or ((get-in @state [:script :access] (constantly nil)) subject)
                   (mint! state "fake-access"))]
    (swap! state assoc-in [:access access] subject)
    (merge {:access_token access :expires_in 3599 :token_type "Bearer" :scope (str/join " " scopes)} extra)))

(defn- exchange [state params]
  (let [code (params "code")
        grant (get-in @state [:codes code])]
    (swap! state assoc-in [:codes code :used] true)
    (call! state :exchange {:code code})
    ((get-in @state [:script :exchange] identity) code)
    (cond
      (not (client-ok? params)) (answer 401 {:error "invalid_client"})
      (or (nil? grant) (:used grant)
          (not= (str origin "/oauth/google/callback") (params "redirect_uri"))
          (not= (:challenge grant) (oauth/digest (or (params "code_verifier") ""))))
      (answer 400 {:error "invalid_grant"})
      (:error grant) (answer 400 {:error (:error grant)})
      :else
      (let [{:keys [refresh-token? claims sign-with]} grant
            refresh (when refresh-token? (mint! state "fake-refresh"))
            {:keys [key-pair kid]} @state]
        (when refresh
          (swap! state assoc-in [:grants refresh] (select-keys grant [:subject :scopes])))
        (answer 200 (token-response state grant
                                    (cond-> {:id_token (id-token (or sign-with key-pair) kid claims)}
                                      refresh (assoc :refresh_token refresh))))))))

(defn- refresh [state params]
  (let [token (params "refresh_token")
        grant (get-in @state [:grants token])
        _ (call! state :refresh {:token token})
        script (get-in @state [:script :refresh] (constantly :ok))]
    (cond
      (not (client-ok? params)) (answer 401 {:error "invalid_client"})
      (or (nil? grant) (:revoked grant)) (answer 400 {:error "invalid_grant"})
      :else
      (case (script token)
        :ok (answer 200 (token-response state grant {}))
        :rotate (let [rotated (mint! state "fake-refresh")]
                  (swap! state assoc-in [:grants rotated] grant)
                  (answer 200 (token-response state grant {:refresh_token rotated})))
        :replace (let [rotated (mint! state "fake-refresh")]
                   (swap! state #(-> %
                                     (assoc-in [:grants rotated] grant)
                                     (assoc-in [:grants token :revoked] true)))
                   (answer 200 (token-response state grant {:refresh_token rotated})))
        :invalid-grant (answer 400 {:error "invalid_grant" :error_description "Token has been expired or revoked."})
        :error (answer 500 {:error "internal_failure"})))))

(defn- revoke [state params]
  (let [token (params "token")
        grant (get-in @state [:grants token])
        script (get-in @state [:script :revoke])]
    (call! state :revoke {:token token})
    (case (if script (script token) (if (and grant (not (:revoked grant))) :ok :invalid-grant))
      :ok (do (swap! state update :grants
                     (fn [gs] (update-vals gs #(cond-> % (= (:subject %) (:subject grant)) (assoc :revoked true)))))
              (answer 200 {}))
      :invalid-grant (answer 400 {:error "invalid_token" :error_description "Token expired or revoked"})
      :transient (answer 503 {:error "backend_error"}))))

(defn- handler [state {:keys [uri request-method body]}]
  (let [params (form (some-> body slurp))]
    (case [request-method uri]
      [:post "/token"] (if (= "refresh_token" (params "grant_type")) (refresh state params) (exchange state params))
      [:post "/revoke"] (revoke state params)
      [:get "/certs"] (do (call! state :certs {})
                          (answer 200 {(:kid @state) (:pem @state)} "Cache-Control" "public, max-age=3600"))
      (answer 404 {:error "not_found"}))))

(defn start!
  "Starts the fake server and returns it. `:clock` is a function that
  returns the `Instant` ID tokens are issued at (default `Instant/now`).
  Stop it with [[stop!]]."
  [& {:keys [clock] :or {clock #(Instant/now)}}]
  (let [pair (key-pair)
        state (atom {:n 0 :calls [] :codes {} :grants {} :access {} :script {}
                     :key-pair pair :kid "fake-kid-1" :pem (certificate-pem pair) :clock clock})
        s (server/run-server #(handler state %) {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        url (str "http://127.0.0.1:" (server/server-port s))]
    {:state     state
     :server    s
     :endpoints {:token (str url "/token") :revoke (str url "/revoke") :certs (str url "/certs")}}))

(defn stop! [{:keys [server]}]
  (server/server-stop! server))

(defn client
  "Returns an OAuth client of `fake`."
  [fake]
  (oauth/client {:client-id     client-id
                 :client-secret (oauth/secret client-secret)
                 :origin        origin
                 :endpoints     (:endpoints fake)}))

(defn- query [url]
  (form (.getRawQuery (URI. url))))

(defn register-code!
  "Makes `code` exchangeable once with the PKCE `challenge`. `grant` holds
  `:subject`, `:scopes`, `:refresh-token?`, the ID token's `:claims`,
  optionally `:sign-with` another key pair, or `:error` to answer the
  exchange with."
  [{:keys [state]} code grant]
  (swap! state assoc-in [:codes code] grant))

(defn consent!
  "Acts as Google for a member who consents at authorization `url` as
  `subject`, granting `scopes`. Returns the callback's query parameters.
  `:refresh-token?` (default true) says whether Google returns a refresh
  token; `:claims` overrides ID token claims; `:error` makes the exchange
  answer that OAuth error."
  [{:keys [state] :as fake} url subject & {:keys [scopes refresh-token? claims error]
                                            :or   {scopes oauth/scopes refresh-token? true}}]
  (let [q (query url)
        code (mint! state "fake-code")
        now (.getEpochSecond ^Instant ((:clock @state)))]
    (assert (str/starts-with? url oauth/authorization-endpoint))
    (assert (= client-id (q "client_id")))
    (register-code! fake code {:error          error
                               :challenge      (q "code_challenge")
                               :subject        subject
                               :scopes         scopes
                               :refresh-token? refresh-token?
                               :claims         (merge {:iss   "https://accounts.google.com" :aud client-id :azp client-id
                                                       :sub   subject :email (str subject "@example.test")
                                                       :iat   now :exp (+ now 3600) :nonce (q "nonce")}
                                                      claims)})
    {"state" (q "state") "code" code}))

(defn grant!
  "Issues a refresh token for `subject` with `scopes` and returns it, as
  a consent would. With `token`, issues that refresh token."
  ([fake subject scopes]
   (grant! fake subject scopes (mint! (:state fake) "fake-refresh")))
  ([{:keys [state]} subject scopes token]
   (swap! state assoc-in [:grants token] {:subject subject :scopes scopes})
   token))

(defn script!
  "Sets how the `kind` endpoint answers, `:refresh` or `:revoke`: `f` gets
  the presented token and returns `:ok`, `:rotate` or `:replace`
  (refresh only; `:replace` also retires the presented token),
  `:invalid-grant`, `:error` (refresh) or `:transient` (revoke). It may
  block to delay the answer. For `:exchange`, `f` gets the code before the
  exchange answers, to delay it. For `:access`, `f` gets the subject and
  returns the access token to issue, or nil for a new one."
  [{:keys [state]} kind f]
  (swap! state assoc-in [:script kind] f))

(defn revoked?
  "Returns true when refresh token `token` no longer works."
  [{:keys [state]} token]
  (boolean (get-in @state [:grants token :revoked])))

(defn calls
  "Returns the calls to the `kind` endpoint, `:exchange`, `:refresh`,
  `:revoke` or `:certs`, oldest first."
  [{:keys [state]} kind]
  (filterv #(= kind (:kind %)) (:calls @state)))

(defn tokens
  "Returns every token the server minted or was shown."
  [{:keys [state]}]
  (let [{:keys [grants access codes]} @state]
    (concat (keys grants) (keys access) (keys codes))))
