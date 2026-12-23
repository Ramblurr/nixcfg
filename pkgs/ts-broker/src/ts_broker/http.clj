(ns ts-broker.http
  "Datastar HTTP server for the broker UI.

  Pages and actions come from [[ts-broker.lib/routes]], plus the member
  account routes of `broker-accounts-ui/1`. GET on a page path serves a
  shell page; its `data-init` opens one long-lived SSE stream by POST on
  the same path. The stream renders the page when it opens and again after
  each committed store write. Pages read their parameters from the query
  string. An action is a POST that runs a command and answers with the
  `#flash` element, empty on success unless `:flash` is returned. When the
  action returns a map with `:replace`, that element also replaces the
  element with its id, which morphing would skip. With `:redirect`, the
  browser then loads that path. With `:headers`, those headers (such as
  `Set-Cookie`) are sent on the SSE response before events stream. Actions
  read their parameters from the body only, a form or a JSON object.

  The server listens on a unix socket that only ts-plug reaches. Every
  request needs the `Tailscale-User-Login` header, which ts-plug sets from
  the caller's WhoIs and leaves empty for a tagged node, and the login must
  be in the member table. A POST also needs `Datastar-Request: true` and
  `Sec-Fetch-Site: same-origin`. Pages and actions under `/admin`, their
  streams included, answer only members with the admin role. The login is
  the request's `:actor`, its member ID `:member`, and `:admin?` tells the
  role. `GET /api/v1/connectors` serves the authenticated
  `connectors-discovery/1` JSON document with `Cache-Control: no-store`,
  and errors on that path answer JSON. `GET /oauth/google/callback` answers
  `303` with `Cache-Control: no-store`. Member link routes under
  `/accounts/google/<accountId>` and `/accounts/action/<name>` enforce
  owner isolation (`404 not_found`) and required body identifiers
  (`400 malformed`) before running handlers.

  Picker integration: [[start!]] accepts an optional `:picker` map for the
  reserved calendar picker routes (`/accounts/google/<accountId>/calendar`
  GET/POST, optional `/accounts/google/<accountId>/calendar/discover` POST,
  and `/accounts/action/google-calendars` POST) and optional `:css` appended
  to the single registered stylesheet asset. When `:picker` is absent,
  explicit safe placeholders answer with no shadow picker logic."
  (:require
   [cheshire.core :as json]
   [cheshire.factory :as factory]
   [clojure.string :as str]
   [hiccup2.core :as h]
   [org.httpkit.server :as server]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [ts-broker.accounts :as accounts]
   [ts-broker.connections :as connections]
   [ts-broker.connectors :as connectors]
   [ts-broker.google :as google]
   [ts-broker.lib :as lib]
   [ts-broker.listener :as listener]
   [ts-broker.store :as store])
  (:import
   [java.io ByteArrayOutputStream InputStream StringReader]
   [java.net StandardProtocolFamily UnixDomainSocketAddress URLDecoder]
   [java.nio ByteBuffer]
   [java.nio.channels ServerSocketChannel]
   [java.nio.charset CharacterCodingException CodingErrorAction StandardCharsets]
   [java.nio.file Files Path]
   [java.nio.file.attribute PosixFilePermissions]
   [java.security MessageDigest]
   [java.time Duration]
   [java.util Base64]
   [java.util.zip GZIPOutputStream]))

(def ^:private read-wait
  (Duration/ofSeconds 2))

(def ^:private max-account-body-bytes 131072)

(def ^:private strict-json
  (factory/make-json-factory (assoc factory/default-factory-options :strict-duplicate-detection true)))

(def ^:private account-page-re
  #"/accounts/google/(acct_[a-z2-7]{20,32})")

(def ^:private picker-page-re
  #"/accounts/google/(acct_[a-z2-7]{20,32})/calendar")

(def ^:private picker-discover-re
  #"/accounts/google/(acct_[a-z2-7]{20,32})/calendar/discover")

(def ^:private account-action-re
  #"/accounts/action/([a-z-]{1,64})")

(def ^:private account-action-names
  #{"google-connect" "google-calendars" "google-label" "google-disconnect" "google-revocation-retry"})

(defn- digest [^String s]
  (-> (doto (MessageDigest/getInstance "SHA-256") (.update (.getBytes s "UTF-8")))
      (.digest)
      (->> (.encodeToString (.withoutPadding (Base64/getUrlEncoder))))
      (subs 0 16)))

(defn- gzip [^String s]
  (let [out (ByteArrayOutputStream.)]
    (with-open [z (GZIPOutputStream. out)]
      (.write z (.getBytes s "UTF-8")))
    (.toByteArray out)))

(defn- accepts-gzip? [request]
  (boolean (some->> (get-in request [:headers "accept-encoding"])
                    (re-find #"(?i)\bgzip\b"))))

(defn- asset [body content-type]
  {:path      (str "/" (digest body))
   :body      body
   :gzip-body (gzip body)
   :headers   {"Cache-Control" "max-age=31536000, immutable"
               "Content-Type"  content-type
               "Vary"          "Accept-Encoding"}})

(defn- asset-response [{:keys [body gzip-body headers]} request]
  (if (accepts-gzip? request)
    {:status 200 :headers (assoc headers "Content-Encoding" "gzip") :body gzip-body}
    {:status 200 :headers headers :body body}))

(defn- decode-utf8-bytes [^bytes bs]
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap bs)))
    (catch CharacterCodingException e
      (throw (ex-info "Malformed UTF-8." {:type ::bad-request} e)))))

(defn- decode
  "Decodes the URL-encoded `s` as strict UTF-8, throwing a bad request for a
  broken escape or an invalid byte sequence instead of substituting U+FFFD."
  [s]
  (try
    (let [latin1 (URLDecoder/decode (str s) "ISO-8859-1")
          bytes  (.getBytes latin1 StandardCharsets/ISO_8859_1)]
      (decode-utf8-bytes bytes))
    (catch IllegalArgumentException e
      (throw (ex-info "Malformed URL encoding." {:type ::bad-request} e)))))

(defn parse-params
  "Returns the parameters of the URL-encoded `s` as a map of keyword to a
  vector of values."
  [s]
  (reduce (fn [m pair]
            (let [[k v] (str/split pair #"=" 2)]
              (if (str/blank? k)
                m
                (update m (keyword (decode k)) (fnil conj []) (decode (or v ""))))))
          {}
          (str/split (str s) #"&")))

(defn- read-body-bytes [body]
  (cond
    (nil? body) (byte-array 0)
    (bytes? body) body
    (string? body) (.getBytes ^String body StandardCharsets/UTF_8)
    (instance? InputStream body)
    (with-open [^InputStream in body]
      (let [bs (.readNBytes in (inc max-account-body-bytes))]
        (when (> (alength bs) max-account-body-bytes)
          (throw (ex-info "Request body too large." {:type ::bad-request})))
        bs))
    :else (throw (ex-info "Unsupported request body." {:type ::bad-request}))))

(defn- parse-json-object-strict [s]
  (try
    (binding [factory/*json-factory* strict-json]
      (let [[m & more] (doall (json/parsed-seq (StringReader. s)))]
        (when-not (and (map? m) (empty? more))
          (throw (ex-info "Expected a JSON object." {:type ::bad-request})))
        m))
    (catch clojure.lang.ExceptionInfo e
      (throw e))
    (catch Exception e
      (throw (ex-info "Malformed JSON body." {:type ::bad-request} e)))))

(defn- json-map->params [m]
  (into {}
        (keep (fn [[k v]]
                (when (some? v)
                  [(keyword k) (if (sequential? v) (mapv str v) [(str v)])])))
        m))

(defn- json-params [s]
  (let [m (try (json/parse-string s) (catch Exception _ nil))]
    (if (map? m)
      (json-map->params m)
      {})))

(defn- body-params
  "Returns the parameters of the form or JSON object body of `request` as a
  map of keyword to a vector of values."
  [request]
  (let [content-type (str (get-in request [:headers "content-type"]))
        body (:body request)]
    (cond
      (str/starts-with? content-type "application/x-www-form-urlencoded")
      (parse-params (some-> body (slurp :encoding "ISO-8859-1")))

      (str/starts-with? content-type "application/json") (json-params (some-> body slurp))
      :else {})))

(defn- parse-account-body
  "Parses an account action body as form data or a strict JSON object,
  preserving `:json-body` for structured payloads such as picker saves."
  [request]
  (let [content-type (str/lower-case (str (get-in request [:headers "content-type"])))
        body (:body request)]
    (cond
      (str/starts-with? content-type "application/x-www-form-urlencoded")
      (let [raw (if (string? body)
                  body
                  (String. ^bytes (read-body-bytes body) StandardCharsets/ISO_8859_1))]
        {:params (parse-params raw) :json-body nil})

      (str/starts-with? content-type "application/json")
      (let [s (decode-utf8-bytes (read-body-bytes body))]
        (if (str/blank? s)
          {:params {} :json-body nil}
          (let [m (parse-json-object-strict s)]
            {:params (json-map->params m) :json-body m})))

      :else
      {:params {} :json-body nil})))

(def ^:private security-headers
  {"Content-Security-Policy" "frame-ancestors 'none'"
   "X-Frame-Options"         "DENY"})

(defn shell-page
  "Returns the HTML shell document loading the registered stylesheet and
  Datastar bundle assets."
  [{:keys [css js]} title]
  (str "<!doctype html>"
       (h/html
        [:html {:lang "en"}
         [:head
          [:meta {:charset "UTF-8"}]
          [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
          [:title title]
          [:link {:rel "stylesheet" :href (:path css)}]
          [:script {:type "module" :src (:path js)}]]
         [:body
          [:div {:data-init "@post(window.location.pathname + window.location.search, {retryMaxCount: Infinity})"}]
          [:div#flash]
          [:main#morph [:p "Loading"]]
          [:noscript "This page needs JavaScript."]]])))

(defn html-response
  "Returns a `no-store` HTML response for `body`, gzipped when accepted."
  [request body]
  (let [gzip? (accepts-gzip? request)]
    {:status  200
     :headers (cond-> {"Content-Type"  "text/html; charset=utf-8"
                       "Cache-Control" "no-store"
                       "Vary"          "Accept-Encoding"}
                gzip? (assoc "Content-Encoding" "gzip"))
     :body    (if gzip? (gzip body) body)}))

(defn- sse-options
  ([request opts] (sse-options request nil opts))
  ([request extra-headers opts]
   (cond-> (assoc opts :headers (merge security-headers
                                       {"Cache-Control" "no-store"
                                        "Vary"          "Accept-Encoding"}
                                       extra-headers))
     (accepts-gzip? request) (assoc hk-gen/write-profile hk-gen/gzip-profile))))

(defn- render-stream [{:keys [renders ctx]} request page]
  (hk-gen/->sse-response
   request
   (sse-options request
                {hk-gen/on-open  (fn [sse]
                                   (let [render #(d*/patch-elements! sse (str (h/html (page ctx request))))]
                                     (swap! renders assoc sse render)
                                     (render)))
                 hk-gen/on-close (fn [sse _status]
                                   (swap! renders dissoc sse))})))

(defn- flash
  ([messages] (flash messages nil))
  ([messages kind]
   [:div#flash {:role (if (= :error kind) "alert" "status")}
    (when (seq messages)
      [:div {:class (if kind (str "message " (name kind)) "message")}
       (for [m messages] [:p m])])]))

(defn action-response
  "Runs `action` against `ctx` and `request`, returning a single-shot
  Datastar SSE response that patches `#flash`, optionally replaces an
  element, sends extra response headers such as `Set-Cookie`, and
  optionally redirects."
  [{:keys [ctx]} request action]
  (let [[elements {:keys [replace redirect headers]}]
        (try
          (let [result (action ctx request)
                flash-msg (:flash result)]
            [(if flash-msg
               (flash (:messages flash-msg) (:kind flash-msg))
               (flash nil))
             result])
          (catch Exception e
            [(flash (or (store/invalid-errors e)
                        (do (binding [*out* *err*]
                              (println "action failed:" (.getSimpleName (class e))))
                            ["The action failed. See the broker log."])))]))]
    (hk-gen/->sse-response
     request
     (sse-options request
                  headers
                  {hk-gen/on-open (fn [sse]
                                    (d*/patch-elements! sse (str (h/html elements)))
                                    (when replace
                                      (d*/patch-elements! sse (str (h/html replace))
                                                          {d*/patch-mode d*/pm-replace}))
                                    (when redirect
                                      (d*/redirect! sse redirect))
                                    (d*/close-sse! sse))}))))

(defn- text-response [status message]
  {:status  status
   :headers {"Content-Type"  "text/plain; charset=utf-8"
             "Cache-Control" "no-store"}
   :body    message})

(defn- deny [status reason message]
  (text-response status (str message " (" reason ")\n")))

(defn- error-response [e]
  (case (:type (ex-data e))
    ::bad-request (deny 400 "malformed" (str "Bad request: " (ex-message e)))
    ::unavailable (deny 503 "unavailable" "Service unavailable")
    (do (binding [*out* *err*]
          (println "request failed:" (.getSimpleName (class e))))
        (text-response 500 "The request failed. See the broker log.\n"))))

(defn- connectors-api? [uri]
  (= connectors/api-path uri))

(defn- deny-for [uri status reason message]
  (if (connectors-api? uri)
    (connectors/error-response status reason)
    (deny status reason message)))

(defn- admin-route?
  "Whether `uri` is an admin page or an admin action path."
  [pages uri]
  (or (and (contains? pages uri) (or (= "/admin" uri) (str/starts-with? uri "/admin/")))
      (some? (re-matches #"/admin/action/[a-z-]{1,64}" uri))))

(defn- store-read-bounded [store f]
  (when-not store
    (throw (ex-info "Store is missing from context." {:type ::unavailable})))
  (try
    (store/read store read-wait f)
    (catch clojure.lang.ExceptionInfo e
      (if (= ::store/busy (:type (ex-data e)))
        (throw (ex-info "Store readers are busy." {:type ::unavailable} e))
        (throw e)))))

(defn- owns-account? [ctx member account-id]
  (and (google/id? "acct_" account-id)
       (some? (store-read-bounded (:store ctx) #(connections/account % member account-id)))))

(defn- owns-revocation? [ctx member retry-ref]
  (and (google/id? "rvk_" retry-ref)
       (some? (store-read-bounded (:store ctx) #(connections/revocation-credential % member retry-ref)))))

(defn- body-id-value
  "Returns the string value of `k` in parsed body `{:params :json-body}`,
  nil when absent/nil, or `::invalid` when present as a non-string JSON
  value."
  [{:keys [params json-body]} k]
  (if (some? json-body)
    (let [v (get json-body (name k))]
      (cond
        (nil? v) nil
        (string? v) v
        :else ::invalid))
    (lib/param {:params params} k)))

(defn- route-account-action [{:keys [ctx picker] :as app} {:keys [member] :as request} action-name]
  (if-not (account-action-names action-name)
    (deny 404 "not_found" "Not found")
    (let [{:keys [params json-body] :as parsed} (parse-account-body request)
          req (assoc request :params params :json-body json-body)]
      (case action-name
        "google-revocation-retry"
        (let [retry-ref (body-id-value parsed :retryRef)]
          (cond
            (or (nil? retry-ref) (= ::invalid retry-ref) (str/blank? retry-ref))
            (deny 400 "malformed" "Bad request: retryRef is required")

            (not (owns-revocation? ctx member retry-ref))
            (deny 404 "not_found" "Not found")

            :else
            (action-response app (assoc req :retry-ref retry-ref) accounts/google-revocation-retry)))

        "google-connect"
        (let [account-id (body-id-value parsed :accountId)]
          (cond
            (= ::invalid account-id)
            (deny 400 "malformed" "Bad request: invalid accountId")

            (and (some? account-id) (not (owns-account? ctx member account-id)))
            (deny 404 "not_found" "Not found")

            :else
            (action-response app (cond-> req account-id (assoc :account-id account-id))
                             accounts/google-connect)))

        (let [account-id (body-id-value parsed :accountId)]
          (cond
            (or (nil? account-id) (= ::invalid account-id) (str/blank? account-id))
            (deny 400 "malformed" "Bad request: accountId is required")

            (not (owns-account? ctx member account-id))
            (deny 404 "not_found" "Not found")

            :else
            (let [owned-req (assoc req :account-id account-id)]
              (case action-name
                "google-label"
                (action-response app owned-req accounts/google-label)

                "google-disconnect"
                (action-response app owned-req accounts/google-disconnect)

                "google-calendars"
                (if-let [save-fn (:save picker)]
                  (save-fn app owned-req)
                  (action-response app owned-req accounts/google-calendars-placeholder))))))))))

(defn- route [{:keys [ctx pages actions assets picker] :as app}
              {:keys [request-method uri member admin?] :as request}]
  (let [page (get pages uri)
        asset (some #(when (= uri (:path %)) %) (vals assets))
        get? (= :get request-method)
        [_ account-id] (re-matches account-page-re uri)
        [_ picker-account-id] (re-matches picker-page-re uri)
        [_ discover-account-id] (re-matches picker-discover-re uri)
        [_ account-action] (re-matches account-action-re uri)]
    (cond
      asset
      (if get? (asset-response asset request) (deny 404 "not_found" "Not found"))

      (connectors-api? uri)
      (if get? (connectors/response ctx member) (connectors/error-response 404 "not_found"))

      (= "/oauth/google/callback" uri)
      (if get? (accounts/oauth-callback ctx request) (deny 404 "not_found" "Not found"))

      account-id
      (if-not (owns-account? ctx member account-id)
        (deny 404 "not_found" "Not found")
        (if get?
          (html-response request (shell-page assets "Google account"))
          (render-stream app
                         (assoc request
                                :account-id account-id
                                :params (parse-params (:query-string request)))
                         accounts/account-page)))

      picker-account-id
      (if-not (owns-account? ctx member picker-account-id)
        (deny 404 "not_found" "Not found")
        (let [picker-req (assoc request
                                :account-id picker-account-id
                                :params (parse-params (:query-string request)))]
          (if get?
            (if-let [get-fn (:get picker)]
              (get-fn app picker-req)
              (html-response request (shell-page assets "Choose calendars")))
            (if-let [post-fn (:post picker)]
              (post-fn app picker-req)
              (render-stream app picker-req accounts/picker-placeholder-page)))))

      (and discover-account-id (not get?) (:discover picker))
      (if-not (owns-account? ctx member discover-account-id)
        (deny 404 "not_found" "Not found")
        ((:discover picker) app (assoc request :account-id discover-account-id)))

      account-action
      (if get?
        (deny 404 "not_found" "Not found")
        (route-account-action app request account-action))

      (and (admin-route? pages uri) (not admin?))
      (deny 403 "admin_only" "Forbidden: administration only")

      (and page get?)
      (html-response request (shell-page assets (:title page)))

      page
      (render-stream app (assoc request :params (parse-params (:query-string request))) (:fn page))

      (and (not get?) (get actions uri))
      (action-response app (assoc request :params (body-params request)) (get actions uri))

      :else
      (deny 404 "not_found" "Not found"))))

(defn handler
  "Returns the Ring handler of `app`. See the namespace docstring for the
  rules every request must meet."
  [{:keys [members] :as app}]
  (fn [{:keys [headers request-method uri] :as request}]
    (let [actor (some-> (get headers "tailscale-user-login") str/trim not-empty)
          member (get-in members [:members actor])
          response (cond
                     (nil? actor)
                     (deny-for uri 403 "no_login" "Forbidden: the Tailscale-User-Login header is missing.")

                     (nil? member)
                     (deny-for uri 403 "not_member" "Forbidden: this login is not a member of the household.")

                     (not (#{:get :post} request-method))
                     (deny-for uri 405 "method" "Method not allowed")

                     (and (= :post request-method)
                          (not (and (= "true" (get headers "datastar-request"))
                                    (= "same-origin" (get headers "sec-fetch-site")))))
                     (deny-for uri 403 "csrf" "Forbidden: not a same-origin Datastar request.")

                     :else
                     (try
                       (route app (assoc request
                                         :actor actor
                                         :member member
                                         :admin? (contains? (:admins members) member)))
                       (catch Exception e
                         (if (connectors-api? uri)
                           (do (binding [*out* *err*]
                                 (println "ts-broker: connectors discovery failed:" (.getSimpleName (class e))))
                               (connectors/error-response 503 "unavailable"))
                           (error-response e)))))]
      (update response :headers merge security-headers))))

(defn- definition? [member-ids d]
  (and (map? d)
       (= #{"id" "name" "member"} (set (keys d)))
       (string? (d "id"))
       (re-matches #"[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}" (d "id"))
       (string? (d "name"))
       (re-matches #"[a-z][a-z0-9-]{0,63}" (d "name"))
       (member-ids (d "member"))))

(defn parse-members
  "Returns the member table of the JSON text `s`, an object with `members`,
  a map of Tailscale login to member ID, `admins`, a list of member IDs,
  and optional `definitions`, a list of the reviewed Swamp definitions as
  `{id, name, member}`. Throws when the table has another shape, a
  malformed member ID, an admin who is not a member, or a definition that
  is malformed, names no member, or repeats an ID or name.

  Returns `{:members :admins :definitions}`, with `:definitions` a set of
  `[id name member]`."
  [s]
  (let [{:strs [members admins definitions] :or {definitions []} :as m} (json/parse-string s)
        id? #(and (string? %) (re-matches #"[a-z][a-z0-9-]{0,31}" %))
        member-ids (set (when (map? members) (vals members)))]
    (when-not (and (map? m)
                   (contains? #{#{"members" "admins"} #{"members" "admins" "definitions"}} (set (keys m)))
                   (map? members)
                   (every? #(and (string? %) (not (str/blank? %))) (keys members))
                   (every? id? (vals members))
                   (sequential? admins)
                   (every? member-ids admins)
                   (sequential? definitions)
                   (every? #(definition? member-ids %) definitions)
                   (apply distinct? nil (map #(% "id") definitions))
                   (apply distinct? nil (map #(% "name") definitions)))
      (throw (ex-info "The member table needs members, a map of login to member ID, admins, a list of member IDs, and optionally definitions, a list of distinct {id, name, member}."
                      {:type ::members})))
    {:members     members
     :admins      (set admins)
     :definitions (into #{} (map (juxt #(% "id") #(% "name") #(% "member"))) definitions)}))

(defn- refresh-fn
  "Returns a function that re-renders every open stream. Renders run one at
  a time on an agent, and calls that arrive while one is queued share it."
  [renders]
  (let [renderer (agent nil)
        pending (atom false)]
    (fn []
      (when (compare-and-set! pending false true)
        (send-off renderer
                  (fn [_]
                    (reset! pending false)
                    (doseq [render (vals @renders)]
                      (try
                        (render)
                        (catch Exception e
                          (binding [*out* *err*]
                            (println "render failed:" (.getSimpleName (class e)))))))))))))

(defn start!
  "Starts the UI server on a unix socket and returns it for [[stop!]].
  Replaces a stale socket file. The socket file gets mode 0600.

  Options:

  | key            | description |
  |----------------|-------------|
  | `:socket`      | Path of the unix socket |
  | `:ctx`         | App context passed to pages and actions; must hold `:store` |
  | `:pages`       | Pages from [[ts-broker.lib/routes]] |
  | `:actions`     | Actions from [[ts-broker.lib/routes]] |
  | `:css`         | Stylesheet text |
  | `:datastar-js` | Datastar bundle text |
  | `:members`     | Member table from [[parse-members]]; none reaches the UI without it |
  | `:picker`      | Optional picker handler map `{:get :post :discover :save :css}` |"
  [{:keys [socket ctx pages actions css datastar-js members picker]}]
  (let [renders (atom {})
        refresh (refresh-fn renders)
        full-css (if (and (string? (:css picker)) (not (str/blank? (:css picker))))
                   (str css "\n" (:css picker))
                   css)
        app {:ctx     ctx
             :members members
             :pages   pages
             :actions actions
             :picker  picker
             :renders renders
             :assets  {:css (asset full-css "text/css; charset=utf-8")
                       :js  (asset datastar-js "text/javascript; charset=utf-8")}}
        path (Path/of socket (into-array String []))
        address (UnixDomainSocketAddress/of path)
        _ (listener/prepare-socket-path! path)
        server-ref (atom nil)
        socket-key (atom nil)]
    (try
      (let [server (server/run-server (handler app)
                                      {:address-finder       (constantly address)
                                       :channel-factory      (fn [_] (ServerSocketChannel/open StandardProtocolFamily/UNIX))
                                       :legacy-return-value? false})]
        (reset! server-ref server)
        (reset! socket-key (listener/socket-identity path))
        (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rw-------"))
        (store/listen! (:store ctx) ::ui (fn [_events] (refresh)))
        {:server     server
         :path       path
         :socket-key @socket-key
         :ctx        ctx})
      (catch Throwable t
        (when-let [srv @server-ref]
          (try (some-> (server/server-stop! srv {:timeout 1000}) deref) (catch Exception _ nil)))
        (listener/delete-owned-socket! path @socket-key)
        (throw t)))))

(defn stop!
  "Stops the UI server and removes its owned socket file."
  [{:keys [server ^Path path socket-key ctx]}]
  (store/unlisten! (:store ctx) ::ui)
  (some-> (server/server-stop! server {:timeout 1000}) deref)
  (listener/delete-owned-socket! path socket-key)
  nil)
