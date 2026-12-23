(ns ts-broker.http
  "Datastar HTTP server for the broker UI.

  Pages and actions come from [[ts-broker.lib/routes]]. GET on a page path
  serves a shell page; its `data-init` opens one long-lived SSE stream by
  POST on the same path. The stream renders the page when it opens and
  again after each committed store write. Pages read their parameters from
  the query string. An action is a POST that runs a command and answers
  with the `#flash` element, empty on success. When the action returns a
  map with `:replace`, that element also replaces the element with its id,
  which morphing would skip. With `:redirect`, the browser then loads that
  path. Actions read their parameters from the body
  only, a form or a JSON object.

  The server listens on a unix socket that only ts-plug reaches. Every
  request needs the `Tailscale-User-Login` header, which ts-plug sets from
  the caller's WhoIs and leaves empty for a tagged node, and the login must
  be in the member table. A POST also needs `Datastar-Request: true` and
  `Sec-Fetch-Site: same-origin`. Pages and actions under `/admin`, their
  streams included, answer only members with the admin role. The login is
  the request's `:actor`, its member ID `:member`, and `:admin?` tells the
  role. `GET /api/v1/connectors` serves the authenticated
  `connectors-discovery/1` JSON document with `Cache-Control: no-store`,
  and errors on that path answer JSON. Other routes keep plain text
  errors. Malformed URL encoding is a 400. No response may be framed,
  errors included."
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [hiccup2.core :as h]
   [org.httpkit.server :as server]
   [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
   [starfederation.datastar.clojure.api :as d*]
   [ts-broker.connectors :as connectors]
   [ts-broker.listener :as listener]
   [ts-broker.store :as store])
  (:import
   [java.io ByteArrayOutputStream]
   [java.net StandardProtocolFamily UnixDomainSocketAddress URLDecoder]
   [java.nio ByteBuffer]
   [java.nio.channels ServerSocketChannel]
   [java.nio.charset CharacterCodingException CodingErrorAction StandardCharsets]
   [java.nio.file Files Path]
   [java.nio.file.attribute PosixFilePermissions]
   [java.security MessageDigest]
   [java.util Base64]
   [java.util.zip GZIPOutputStream]))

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

(defn- decode
  "Decodes the URL-encoded `s` as strict UTF-8, throwing a bad request for a
  broken escape or an invalid byte sequence instead of substituting U+FFFD."
  [s]
  (try
    (let [latin1 (URLDecoder/decode (str s) "ISO-8859-1")
          bytes  (.getBytes latin1 StandardCharsets/ISO_8859_1)]
      (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                      (.onMalformedInput CodingErrorAction/REPORT)
                      (.onUnmappableCharacter CodingErrorAction/REPORT))
                    (ByteBuffer/wrap bytes))))
    (catch IllegalArgumentException e
      (throw (ex-info "Malformed URL encoding." {:type ::bad-request} e)))
    (catch CharacterCodingException e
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

(defn- json-params [s]
  (let [m (try (json/parse-string s) (catch Exception _ nil))]
    (if (map? m)
      (into {}
            (keep (fn [[k v]]
                    (when (some? v)
                      [(keyword k) (if (sequential? v) (mapv str v) [(str v)])])))
            m)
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

(def ^:private security-headers
  {"Content-Security-Policy" "frame-ancestors 'none'"
   "X-Frame-Options"         "DENY"})

(defn- shell-page [{:keys [css js]} title]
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

(defn- html-response [request body]
  (let [gzip? (accepts-gzip? request)]
    {:status  200
     :headers (cond-> {"Content-Type"  "text/html; charset=utf-8"
                       "Cache-Control" "no-store"
                       "Vary"          "Accept-Encoding"}
                gzip? (assoc "Content-Encoding" "gzip"))
     :body    (if gzip? (gzip body) body)}))

(defn- sse-options [request opts]
  (cond-> (assoc opts :headers (assoc security-headers "Cache-Control" "no-store" "Vary" "Accept-Encoding"))
    (accepts-gzip? request) (assoc hk-gen/write-profile hk-gen/gzip-profile)))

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

(defn- flash [messages]
  [:div#flash {:role "status"}
   (when (seq messages)
     [:div.message (for [m messages] [:p m])])])

(defn- action-response [{:keys [ctx]} request action]
  (let [[elements {:keys [replace redirect]}]
        (try
          [(flash nil) (action ctx request)]
          (catch Exception e
            [(flash (or (store/invalid-errors e)
                        (do (binding [*out* *err*]
                              (println "action failed:" (ex-message e)))
                            ["The action failed. See the broker log."])))]))]
    (hk-gen/->sse-response
     request
     (sse-options request
                  {hk-gen/on-open (fn [sse]
                                    (d*/patch-elements! sse (str (h/html elements)))
                                    (when replace
                                      (d*/patch-elements! sse (str (h/html replace))
                                                          {d*/patch-mode d*/pm-replace}))
                                    (when redirect
                                      (d*/redirect! sse redirect))
                                    (d*/close-sse! sse))}))))

(defn- text-response [status message]
  {:status status :headers {"Content-Type" "text/plain; charset=utf-8"} :body message})

(defn- error-response [e]
  (if (= ::bad-request (:type (ex-data e)))
    (text-response 400 (str "Bad request: " (ex-message e) "\n"))
    (do (binding [*out* *err*]
          (println "request failed:" (ex-message e)))
        (text-response 500 "The request failed. See the broker log.\n"))))

(defn- deny [status reason message]
  (text-response status (str message " (" reason ")\n")))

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

(defn- route [{:keys [ctx pages actions assets] :as app} {:keys [request-method uri member admin?] :as request}]
  (let [page (get pages uri)
        asset (some #(when (= uri (:path %)) %) (vals assets))
        get? (= :get request-method)]
    (cond
      asset (if get? (asset-response asset request) (deny 404 "not_found" "Not found"))
      (connectors-api? uri) (if get? (connectors/response ctx member) (connectors/error-response 404 "not_found"))
      (and (admin-route? pages uri) (not admin?)) (deny 403 "admin_only" "Forbidden: administration only")
      (and page get?) (html-response request (shell-page assets (:title page)))
      page (render-stream app (assoc request :params (parse-params (:query-string request))) (:fn page))
      (and (not get?) (get actions uri)) (action-response app (assoc request :params (body-params request)) (get actions uri))
      :else (deny 404 "not_found" "Not found"))))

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
                            (println "render failed:" (ex-message e))))))))))))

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
  | `:members`     | Member table from [[parse-members]]; none reaches the UI without it |"
  [{:keys [socket ctx pages actions css datastar-js members]}]
  (let [renders (atom {})
        refresh (refresh-fn renders)
        app {:ctx     ctx
             :members members
             :pages   pages
             :actions actions
             :renders renders
             :assets  {:css (asset css "text/css; charset=utf-8")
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
