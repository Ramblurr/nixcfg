(ns ts-broker.oauth
  "Google OAuth 2.0 and OpenID Connect client: the authorization URL, PKCE,
  the code exchange with ID token verification, refresh and revocation.

  The endpoints are Google's and fixed. Only tests replace the token,
  revocation and key endpoints, and only with loopback URLs. Each call
  runs on the caller's thread and answers a fixed outcome; no answer,
  error or exception carries a token, code, ID token or response body.
  Tokens cross this namespace's boundary wrapped in [[Secret]].

  ID tokens are verified with the JDK: `CertificateFactory` reads Google's
  X.509 signing certificates and `Signature` checks the RS256 signature.
  JOSE libraries such as buddy-sign or Nimbus do not load in Babashka, and
  Babashka lacks `RSAPublicKeySpec`, so the PEM certificates replace the
  JWK set."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [ts-broker.google :as google])
  (:import
   [java.io ByteArrayInputStream ByteArrayOutputStream InputStream]
   [java.net URI URLEncoder]
   [java.net.http HttpClient HttpClient$Redirect HttpClient$Version HttpHeaders HttpRequest HttpRequest$BodyPublishers HttpResponse HttpResponse$BodyHandlers]
   [java.nio.charset StandardCharsets]
   [java.security MessageDigest SecureRandom Signature]
   [java.security.cert CertificateFactory]
   [java.time Duration Instant]
   [java.util Base64]
   [java.util.concurrent CompletableFuture ScheduledFuture ScheduledThreadPoolExecutor ThreadFactory TimeUnit TimeoutException]
   [java.util.function BiConsumer]))

(deftype Secret [value]
  Object
  (toString [_] "#<secret>"))

(defn secret
  "Returns `s` wrapped so that it prints as `#<secret>`, or nil for nil."
  [s]
  (some-> s ->Secret))

(defn secret?
  "Returns true when `x` is a [[Secret]]."
  [x]
  (instance? Secret x))

(defn reveal
  "Returns the value in [[Secret]] `s`."
  [^Secret s]
  (.-value s))

(def authorization-endpoint "https://accounts.google.com/o/oauth2/v2/auth")

(def google-endpoints
  "Google's token, revocation and signing certificate endpoints."
  {:token  "https://oauth2.googleapis.com/token"
   :revoke "https://oauth2.googleapis.com/revoke"
   :certs  "https://www.googleapis.com/oauth2/v1/certs"})

(def issuer
  "The issuer that connections are stored under."
  "https://accounts.google.com")

(def ^:private issuers
  "Issuer values that Google ID tokens carry."
  #{"https://accounts.google.com" "accounts.google.com"})

(def scopes
  "Scopes that consent asks for."
  ["openid" "email" google/scope-list google/scope-events])

(def ^:private default-request-timeout (Duration/ofSeconds 10))
(def ^:private max-connect-timeout (Duration/ofSeconds 5))
(def ^:private max-response-bytes 65536)
(def ^:private max-certs-bytes 262144)

(def ^:private timeout-scheduler
  (delay
    (doto (ScheduledThreadPoolExecutor.
           1
           (reify ThreadFactory
             (newThread [_ r]
               (doto (Thread. r "ts-broker-oauth-timeout")
                 (.setDaemon true)))))
      (.setRemoveOnCancelPolicy true))))

;; Random values and PKCE

(defn- base64url [^bytes b]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) b))

(defn random-token
  "Returns 32 random bytes as 43 characters of unpadded base64url."
  []
  (let [b (byte-array 32)]
    (.nextBytes (SecureRandom.) b)
    (base64url b)))

(defn random-token?
  "Returns true when `s` has the shape of a [[random-token]]."
  [s]
  (boolean (and (string? s) (re-matches #"[A-Za-z0-9_-]{43}" s))))

(defn- sha256 ^bytes [^String s]
  (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s StandardCharsets/UTF_8)))

(defn digest
  "Returns the unpadded base64url SHA-256 of `s`."
  [s]
  (base64url (sha256 s)))

(defn same-digest?
  "Returns true when the SHA-256 of `s` equals `expected` from [[digest]],
  in constant time."
  [s expected]
  (and (string? s) (string? expected)
       (MessageDigest/isEqual (.getBytes ^String (digest s) StandardCharsets/US_ASCII)
                              (.getBytes ^String expected StandardCharsets/US_ASCII))))

;; Client

(defn- loopback? [url]
  (let [uri (URI. url)]
    (and (= "http" (.getScheme uri)) (= "127.0.0.1" (.getHost uri)))))

(defn- origin-error [origin]
  (when-not (and (string? origin) (re-matches #"https://[a-z0-9.-]+" origin))
    "origin"))

(defn client
  "Returns a Google OAuth client. Throws when an option is invalid.

  | key                | description |
  |--------------------|-------------|
  | `:client-id`       | OAuth client ID |
  | `:client-secret`   | OAuth client secret, a [[Secret]] |
  | `:origin`          | `https://` and the broker's host; the callback is `/oauth/google/callback` on it |
  | `:endpoints`       | Tests only: loopback replacements for [[google-endpoints]] |
  | `:request-timeout` | Total `Duration` per HTTP call covering connect, headers and body (default 10 s) |"
  [{:keys [client-id client-secret origin endpoints request-timeout]
    :or   {request-timeout default-request-timeout}}]
  (let [endpoints (or endpoints google-endpoints)]
    (when-not (and (string? client-id) (not (str/blank? client-id))
                   (instance? Secret client-secret)
                   (nil? (origin-error origin))
                   (= (set (keys google-endpoints)) (set (keys endpoints)))
                   (or (= google-endpoints endpoints) (every? loopback? (vals endpoints)))
                   (instance? Duration request-timeout)
                   (pos? (.toNanos ^Duration request-timeout)))
      (throw (ex-info "Invalid Google OAuth client options." {:type ::client})))
    (let [connect-timeout (if (neg? (.compareTo ^Duration request-timeout max-connect-timeout))
                            request-timeout
                            max-connect-timeout)]
      {:client-id       client-id
       :client-secret   client-secret
       :redirect-uri    (str origin "/oauth/google/callback")
       :endpoints       endpoints
       :request-timeout request-timeout
       :http            (-> (HttpClient/newBuilder)
                            (.followRedirects HttpClient$Redirect/NEVER)
                            (.connectTimeout connect-timeout)
                            (.build))
       :certs           (atom nil)})))

(defn- encode [s]
  (str/replace (URLEncoder/encode (str s) "UTF-8") "+" "%20"))

(defn authorization-url
  "Returns the URL that sends the browser to Google's consent page for
  `intent` (`add` or `reconnect`), with the flow's `state`, `nonce` and
  PKCE `verifier`. `add` forces the account chooser."
  [{:keys [client-id redirect-uri]} {:keys [intent state nonce verifier]}]
  (str authorization-endpoint "?"
       (str/join "&" (for [[k v] [["client_id" client-id]
                                  ["redirect_uri" redirect-uri]
                                  ["response_type" "code"]
                                  ["scope" (str/join " " scopes)]
                                  ["access_type" "offline"]
                                  ["prompt" (if (= "add" intent) "select_account consent" "consent")]
                                  ["state" state]
                                  ["nonce" nonce]
                                  ["code_challenge" (digest verifier)]
                                  ["code_challenge_method" "S256"]]]
                           (str k "=" (encode v))))))

;; Transport

(defn- close-quietly! [^InputStream in]
  (when in
    (try (.close in) (catch Exception _ nil))))

(defn- completed-response [^CompletableFuture cf]
  (when (and (.isDone cf) (not (.isCancelled cf)) (not (.isCompletedExceptionally cf)))
    (try
      (.getNow cf nil)
      (catch Exception _ nil))))

(defn- interrupted-exception? [^Throwable e]
  (loop [^Throwable t e]
    (cond
      (nil? t) false
      (instance? InterruptedException t) true
      (identical? t (.getCause t)) false
      :else (recur (.getCause t)))))

(defn- abort! [handle]
  (let [[_ after] (swap-vals! handle assoc :aborted? true)
        ^CompletableFuture cf (:cf after)]
    (when cf
      (try (.cancel cf true) (catch Exception _ nil))
      (when-let [^HttpResponse resp (completed-response cf)]
        (close-quietly! (.body resp))))
    (close-quietly! (:stream after))))

(defn- track-exchange! [handle ^CompletableFuture cf]
  (.whenComplete cf (reify BiConsumer
                      (accept [_ resp _]
                        (when resp
                          (let [^InputStream in (.body ^HttpResponse resp)
                                [_ after] (swap-vals! handle assoc :stream in)]
                            (when (:aborted? after)
                              (close-quietly! in)))))))
  (let [[_ after] (swap-vals! handle assoc :cf cf)]
    (when (:aborted? after)
      (abort! handle)))
  cf)

(defn- read-bounded-body
  [^InputStream in ^long max-bytes ^long deadline-ns handle]
  (let [out (ByteArrayOutputStream.)
        buf (byte-array 4096)]
    (loop []
      (when (.isInterrupted (Thread/currentThread))
        (throw (InterruptedException.)))
      (when (or (:aborted? @handle) (not (pos? (- deadline-ns (System/nanoTime)))))
        (throw (TimeoutException.)))
      (let [n (.read in buf)]
        (when (.isInterrupted (Thread/currentThread))
          (throw (InterruptedException.)))
        (when (or (:aborted? @handle) (not (pos? (- deadline-ns (System/nanoTime)))))
          (throw (TimeoutException.)))
        (cond
          (neg? n) (.toByteArray out)
          (> (+ (.size out) n) max-bytes) ::too-large
          :else (do (.write out buf 0 n)
                    (recur)))))))

(defn- form-body [params]
  (str/join "&" (for [[k v] params]
                  (str (URLEncoder/encode (str k) "UTF-8")
                       "="
                       (URLEncoder/encode (str v) "UTF-8")))))

(defn- send-bounded
  "Sends `req` through `c`'s HTTP client with a strict total deadline
  covering connect, response headers, and reading up to `max-bytes` of the
  response body. Returns `{:status s :headers h :body str}` or nil."
  [{:keys [^HttpClient http ^Duration request-timeout]} ^HttpRequest req ^long max-bytes]
  (when-not (.isInterrupted (Thread/currentThread))
    (let [abort (atom {:aborted? false :cf nil :stream nil})
          timeout-ns (.toNanos request-timeout)
          deadline-ns (+ (System/nanoTime) timeout-ns)
          task-ref (volatile! nil)
          completed? (volatile! false)]
      (try
        (vreset! task-ref (.schedule ^ScheduledThreadPoolExecutor @timeout-scheduler
                                     ^Runnable #(abort! abort)
                                     timeout-ns
                                     TimeUnit/NANOSECONDS))
        (let [cf (track-exchange! abort (.sendAsync http req (HttpResponse$BodyHandlers/ofInputStream)))]
          (when (:aborted? @abort)
            (throw (TimeoutException.)))
          (let [rem-ns (- deadline-ns (System/nanoTime))
                _ (when-not (pos? rem-ns) (throw (TimeoutException.)))
                ^HttpResponse resp (.get cf rem-ns TimeUnit/NANOSECONDS)
                ^InputStream in (.body resp)]
            (let [[_ after] (swap-vals! abort assoc :stream in)]
              (when (:aborted? after)
                (close-quietly! in)
                (throw (TimeoutException.))))
            (when-let [result (with-open [in in]
                                (let [body-bytes (read-bounded-body in max-bytes deadline-ns abort)]
                                  (when (bytes? body-bytes)
                                    {:status  (.statusCode resp)
                                     :headers (.headers resp)
                                     :body    (String. ^bytes body-bytes StandardCharsets/UTF_8)})))]
              (vreset! completed? true)
              result)))
        (catch Exception e
          (when (interrupted-exception? e)
            (.interrupt (Thread/currentThread)))
          nil)
        (finally
          (when-let [^ScheduledFuture task @task-ref]
            (.cancel task false))
          (when-not @completed?
            (abort! abort)))))))

(defn- request-builder [url ^Duration timeout]
  (cond-> (-> (HttpRequest/newBuilder (URI. url))
              (.timeout timeout))
    (loopback? url) (.version HttpClient$Version/HTTP_1_1)))

(defn- post-form
  "Posts `params` to endpoint `k` and returns `{:status s :body m}` with
  the body parsed when it is a JSON object, or nil when the request
  fails."
  [{:keys [endpoints ^Duration request-timeout] :as c} k params]
  (let [req (-> (request-builder (endpoints k) request-timeout)
                (.header "Content-Type" "application/x-www-form-urlencoded")
                (.header "Accept" "application/json")
                (.POST (HttpRequest$BodyPublishers/ofString (form-body params) StandardCharsets/UTF_8))
                (.build))]
    (when-let [{:keys [status body]} (send-bounded c req max-response-bytes)]
      (let [parsed (try (json/parse-string body) (catch Exception _ nil))]
        {:status status :body (when (map? parsed) parsed)}))))

(defn- error-code [{:keys [status body]}]
  (when (= 400 status)
    (get body "error")))

(defn- token-answer
  "Returns the fields of a successful token endpoint answer, or nil."
  [{:keys [status body]}]
  (let [{:strs [access_token token_type expires_in scope refresh_token id_token]} body]
    (when (and (= 200 status)
               (string? access_token)
               (string? token_type) (= "bearer" (str/lower-case token_type))
               (int? expires_in) (< 0 expires_in 86401)
               (or (nil? refresh_token) (string? refresh_token)))
      {:access-token  access_token
       :expires-in    expires_in
       :scopes        (if (string? scope) (vec (remove str/blank? (str/split scope #" "))) [])
       :refresh-token refresh_token
       :id-token      id_token})))

;; ID token

(defn- decode-part [^String s]
  (try
    (json/parse-string (String. (.decode (Base64/getUrlDecoder) s) StandardCharsets/UTF_8))
    (catch Exception _ nil)))

(defn- max-age [^HttpHeaders headers]
  (or (some->> (.orElse (.firstValue headers "cache-control") nil) (re-find #"max-age=(\d+)") second parse-long)
      3600))

(defn- fetch-certs
  "Returns Google's signing certificates by key ID, or nil."
  [{:keys [endpoints ^Duration request-timeout] :as c} ^Instant now]
  (try
    (let [req (-> (request-builder (:certs endpoints) request-timeout)
                  (.GET)
                  (.build))]
      (when-let [{:keys [status body headers]} (send-bounded c req max-certs-bytes)]
        (let [pems (when (= 200 status) (json/parse-string body))
              factory (CertificateFactory/getInstance "X.509")]
          (when (and (map? pems) (seq pems))
            {:fetched-at now
             :expires-at (.plusSeconds now (min 86400 (max-age headers)))
             :certs      (into {} (for [[kid pem] pems]
                                    [kid (.generateCertificate factory (ByteArrayInputStream. (.getBytes ^String pem StandardCharsets/US_ASCII)))]))}))))
    (catch Exception _ nil)))

(defn- signing-cert
  "Returns the signing certificate with `kid`. Fetches the set when the
  cached one has expired or lacks `kid`, at most once a minute."
  [{:keys [certs] :as c} kid ^Instant now]
  (let [{:keys [fetched-at expires-at] :as cached} @certs]
    (or (when (and cached (.isBefore now expires-at))
          (get-in cached [:certs kid]))
        (when-not (and cached (.isBefore now (.plusSeconds ^Instant fetched-at 60)))
          (when-let [fetched (fetch-certs c now)]
            (reset! certs fetched)
            (get-in fetched [:certs kid]))))))

(defn- signature-valid? [cert ^String signed ^String sig]
  (try
    (let [verifier (doto (Signature/getInstance "SHA256withRSA")
                     (.initVerify cert)
                     (.update (.getBytes signed StandardCharsets/US_ASCII)))]
      (.verify verifier (.decode (Base64/getUrlDecoder) sig)))
    (catch Exception _ false)))

(defn- constant-equal? [^String a ^String b]
  (and (string? a) (string? b)
       (MessageDigest/isEqual (.getBytes a StandardCharsets/UTF_8) (.getBytes b StandardCharsets/UTF_8))))

(defn- claims-valid? [{:strs [iss aud azp exp iat sub nonce]} client-id expected-nonce ^Instant now]
  (let [epoch (.getEpochSecond now)]
    (and (issuers iss)
         (= client-id aud)
         (or (nil? azp) (= client-id azp))
         (int? exp) (< epoch exp)
         (int? iat) (<= iat (+ epoch 300))
         (string? sub) (re-matches #"[\x{21}-\x{7e}]{1,255}" sub)
         (constant-equal? nonce expected-nonce))))

(defn verify-id-token
  "Returns the verified subject of `id-token` as `{:issuer :subject}`, or
  nil. Checks the RS256 signature against Google's certificates, the
  issuer, the audience, expiry, issue time and `nonce`."
  [c id-token {:keys [nonce now]}]
  (when-let [[_ h p s] (and (string? id-token)
                            (re-matches #"([A-Za-z0-9_-]+)\.([A-Za-z0-9_-]+)\.([A-Za-z0-9_-]+)" id-token))]
    (let [header (decode-part h)
          claims (decode-part p)]
      (when (and (map? header) (map? claims)
                 (= "RS256" (get header "alg"))
                 (string? (get header "kid"))
                 (claims-valid? claims (:client-id c) nonce now))
        (when-let [cert (signing-cert c (get header "kid") now)]
          (when (signature-valid? cert (str h "." p) s)
            {:issuer issuer :subject (get claims "sub")}))))))

;; Calls

(defn exchange
  "Exchanges authorization `code` with PKCE `verifier` and verifies the ID
  token against the flow's `nonce` at `now`. Returns `{:outcome
  \"exchanged\" :issuer :subject :scopes :refresh-token}`, with a
  [[Secret]] refresh token or nil, or `{:outcome o}` with
  `exchange_failed` or `identity_invalid`."
  [c {:keys [code verifier nonce now]}]
  (let [answer (token-answer (post-form c :token {"grant_type"    "authorization_code"
                                                  "code"          code
                                                  "code_verifier" verifier
                                                  "client_id"     (:client-id c)
                                                  "client_secret" (reveal (:client-secret c))
                                                  "redirect_uri"  (:redirect-uri c)}))]
    (if-not answer
      {:outcome "exchange_failed"}
      (if-let [verified (verify-id-token c (:id-token answer) {:nonce nonce :now now})]
        (merge {:outcome       "exchanged"
                :scopes        (:scopes answer)
                :refresh-token (secret (:refresh-token answer))}
               verified)
        {:outcome "identity_invalid"}))))

(defn refresh
  "Gets an access token with `refresh-token`, a [[Secret]], at `now`.
  Returns `{:outcome \"ok\" :access-token :expires-at :refresh-token}` with
  [[Secret]] tokens, the refresh token only when Google rotated it, or
  `{:outcome o}` with `invalid_grant` or `unavailable`."
  [c refresh-token ^Instant now]
  (let [response (post-form c :token {"grant_type"    "refresh_token"
                                      "refresh_token" (reveal refresh-token)
                                      "client_id"     (:client-id c)
                                      "client_secret" (reveal (:client-secret c))})]
    (if-let [{:keys [access-token expires-in] rotated :refresh-token} (token-answer response)]
      {:outcome       "ok"
       :access-token  (secret access-token)
       :expires-at    (.plusSeconds now expires-in)
       :refresh-token (secret rotated)}
      {:outcome (if (= "invalid_grant" (error-code response)) "invalid_grant" "unavailable")})))

(defn revoke
  "Revokes the grant behind `token`, a [[Secret]]. Returns `ok`,
  `invalid_grant` when Google no longer knows the token, or `transient`."
  [c token]
  (let [{:keys [status] :as response} (post-form c :revoke {"token" (reveal token)})]
    (cond
      (= 200 status) "ok"
      (#{"invalid_token" "invalid_grant"} (error-code response)) "invalid_grant"
      :else "transient")))
