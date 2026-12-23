(ns ts-broker.picker-test
  (:require
   [babashka.fs :as fs]
   [babashka.http-client :as http-client]
   [babashka.sqlite :as sq]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [org.httpkit.server :as server]
   [ts-broker.accounts]
   [ts-broker.actions]
   [ts-broker.connections :as connections]
   [ts-broker.contract-world :as world]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.discovery :as discovery]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.google :as google]
   [ts-broker.http :as http]
   [ts-broker.lib :as lib]
   [ts-broker.listener :as listener]
   [ts-broker.oauth :as oauth]
   [ts-broker.pages :as pages]
   [ts-broker.picker :as picker]
   [ts-broker.setup :as setup]
   [ts-broker.socket :as socket]
   [ts-broker.store :as store])
  (:import
   [java.io BufferedReader ByteArrayOutputStream InputStream InputStreamReader StringWriter]
   [java.net InetAddress InetSocketAddress ServerSocket Socket StandardProtocolFamily UnixDomainSocketAddress URLEncoder]
   [java.nio ByteBuffer]
   [java.nio.channels Channels ServerSocketChannel SocketChannel]
   [java.nio.charset StandardCharsets]
   [java.nio.file Files Path]
   [java.nio.file.attribute PosixFilePermissions]
   [java.security MessageDigest]
   [java.time Duration Instant]
   [java.util Base64]
   [java.util.concurrent CountDownLatch Executors TimeUnit]))

(def ^:private client
  (http-client/client {:version :http1.1}))

(def ^:private me (System/getProperty "user.name"))

(def ^:private definitions
  (set (map (juxt :id :name :member) (:definitions world/world))))

(def ^:private transport-world
  (assoc world/world :calendars (:calendars (world/fixture "transport-world"))))

(def ^:private swamp-token-sentinel "SYNTHETIC_PICKER_SWAMP_TOKEN_9911")
(def ^:private run-id-sentinel "run_PICKER_SENTINEL_7744")
(def ^:private client-secret-sentinel "GOCSPX-PICKER-CLIENT-SECRET-5533")
(def ^:private google-id-family "c_casey-family@group.calendar.example.test")
(def ^:private google-id-primary "casey.primary.secret@example.test")
(def ^:private google-id-choir "c_choir-dup@group.calendar.example.test")
(def ^:private google-id-busy "c_colleague-fb@group.calendar.example.test")
(def ^:private google-id-school "c_viki-school@group.calendar.example.test")

(def ^:private casey-login {"Tailscale-User-Login" "casey@example.test"})
(def ^:private viki-login {"Tailscale-User-Login" "viki@example.test"})
(def ^:private casey-datastar (assoc casey-login "Datastar-Request" "true" "Sec-Fetch-Site" "same-origin"))
(def ^:private viki-datastar (assoc viki-login "Datastar-Request" "true" "Sec-Fetch-Site" "same-origin"))

(def ^:private return-link-cases
  "Exact frozen cases from contracts/fixtures/return-link.json."
  [{:case "live variant"
    :origin "https://moot-broker.example.ts.net" :query "return=live"
    :link "intent://connectors#Intent;scheme=mycroft;package=com.outskirtslabs.mycroft;S.browser_fallback_url=https%3A%2F%2Fmoot-broker.example.ts.net%2Faccounts;end"}
   {:case "dev variant"
    :origin "https://moot-broker.example.ts.net" :query "return=dev"
    :link "intent://connectors#Intent;scheme=mycroft;package=com.outskirtslabs.mycroft.dev;S.browser_fallback_url=https%3A%2F%2Fmoot-broker.example.ts.net%2Faccounts;end"}
   {:case "variant after an unrelated parameter"
    :origin "https://moot-broker.example.ts.net" :query "notice=linked&return=dev"
    :link "intent://connectors#Intent;scheme=mycroft;package=com.outskirtslabs.mycroft.dev;S.browser_fallback_url=https%3A%2F%2Fmoot-broker.example.ts.net%2Faccounts;end"}
   {:case "direct browser entry: no return link"
    :origin "https://moot-broker.example.ts.net" :query "" :link nil}
   {:case "variant outside the allowlist"
    :origin "https://moot-broker.example.ts.net" :query "return=avatars" :link nil}
   {:case "injected destination"
    :origin "https://moot-broker.example.ts.net" :query "return=https%3A%2F%2Fevil.example" :link nil}
   {:case "injected package"
    :origin "https://moot-broker.example.ts.net" :query "return=com.evil.app" :link nil}
   {:case "repeated variant"
    :origin "https://moot-broker.example.ts.net" :query "return=dev&return=live" :link nil}
   {:case "case variant"
    :origin "https://moot-broker.example.ts.net" :query "return=Dev" :link nil}
   {:case "malformed escape"
    :origin "https://moot-broker.example.ts.net" :query "return=%zz" :link nil}])

(defn- digest-path [^String s]
  (str "/"
       (-> (doto (MessageDigest/getInstance "SHA-256") (.update (.getBytes s StandardCharsets/UTF_8)))
           (.digest)
           (->> (.encodeToString (.withoutPadding (Base64/getUrlEncoder))))
           (subs 0 16))))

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
    {:base (str "http://127.0.0.1:" (.getPort ^InetSocketAddress (.getLocalAddress listener)))
     :stop #(.close listener)}))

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

(defn- start-swamp-mcp!
  "Starts a loopback HTTP/1.1 fixture Swamp MCP server. `on-discover` is
  called with `{:behavior :account-id :setup :out}`."
  [on-discover]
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
                                                  :auth       (headers "authorization")}]
                                       (swap! calls conj entry)
                                       (on-discover (assoc entry :out (.getOutputStream sock)))))))
                               (catch Exception _ nil)
                               (finally
                                 (swap! sockets disj sock))))))))
           "picker-test-swamp")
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

(defn- write-mcp-ok! [out]
  (let [body (json/generate-string {"jsonrpc" "2.0"
                                    "id"      1
                                    "result"  {"structuredContent" {"runId" run-id-sentinel}}})
        bs (.getBytes body StandardCharsets/UTF_8)
        head (str "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
                  (alength bs) "\r\nConnection: close\r\n\r\n")]
    (.write out (.getBytes head StandardCharsets/ISO_8859_1))
    (.write out bs)
    (.flush out)))

(defn- write-mcp-error! [out status]
  (let [body "{\"error\":\"refused\"}"
        bs (.getBytes body StandardCharsets/UTF_8)
        head (str "HTTP/1.1 " status " Error\r\nContent-Type: application/json\r\nContent-Length: "
                  (alength bs) "\r\nConnection: close\r\n\r\n")]
    (.write out (.getBytes head StandardCharsets/ISO_8859_1))
    (.write out bs)
    (.flush out)))

(def ^:private world-members
  (http/parse-members
   (json/generate-string {"members"     (:logins world/world)
                          "admins"      (:admins world/world)
                          "definitions" (:definitions world/world)})))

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

(defn- raw-uds-get
  "Sends a raw HTTP/1.1 GET over `socket-path` (used for malformed URL
  escapes that `java.net.URI` rejects client-side)."
  [socket-path raw-target login]
  (with-open [ch (SocketChannel/open StandardProtocolFamily/UNIX)]
    (.connect ch (UnixDomainSocketAddress/of ^String socket-path))
    (let [req (str "GET " raw-target " HTTP/1.1\r\n"
                   "Host: localhost\r\n"
                   "Tailscale-User-Login: " login "\r\n"
                   "Connection: close\r\n\r\n")]
      (.write ch (ByteBuffer/wrap (.getBytes req StandardCharsets/ISO_8859_1))))
    (let [in (Channels/newInputStream ch)
          out (ByteArrayOutputStream.)]
      (.transferTo in out)
      (.toString out "UTF-8"))))

(defn- combined-handler
  "Mirrors ts-broker.http/handler auth rows 1-4 and security headers,
  routing picker paths to ts-broker.picker/handle and everything else to
  ts-broker.http/handler."
  [app]
  (let [base (http/handler app)
        members (:members app)
        sec {"Content-Security-Policy" "frame-ancestors 'none'"
             "X-Frame-Options"         "DENY"}]
    (fn [{:keys [headers request-method uri] :as request}]
      (if-not (picker/route? uri)
        (base request)
        (let [actor (some-> (get headers "tailscale-user-login") str/trim not-empty)
              member (get-in members [:members actor])
              deny (fn [status reason msg]
                     {:status  status
                      :headers (assoc sec
                                      "Content-Type" "text/plain; charset=utf-8"
                                      "Cache-Control" "no-store")
                      :body    (str msg " (" reason ")\n")})]
          (cond
            (nil? actor) (deny 403 "no_login" "Forbidden: the Tailscale-User-Login header is missing.")
            (nil? member) (deny 403 "not_member" "Forbidden: this login is not a member of the household.")
            (not (#{:get :post} request-method)) (deny 405 "method" "Method not allowed")
            (and (= :post request-method)
                 (not (and (= "true" (get headers "datastar-request"))
                           (= "same-origin" (get headers "sec-fetch-site")))))
            (deny 403 "csrf" "Forbidden: not a same-origin Datastar request.")
            :else
            (update (picker/handle app (assoc request
                                              :actor actor
                                              :member member
                                              :admin? (contains? (:admins members) member)))
                    :headers merge sec)))))))

(defn- with-picker-stack
  "Starts a real UDS HTTP server, real setup.sock, real decide.sock, real
  fake-google OAuth client + coordinator, real discovery starter, and a
  loopback Swamp MCP server. Calls `f` with the running env map."
  [{:keys [world-data on-discover clock ttl google-configured? discovery-enabled?
           discovery-timeout store-opts]
    :or   {world-data         transport-world
           clock              #(Instant/now)
           ttl                (Duration/ofMinutes 2)
           google-configured? true
           discovery-enabled? true
           discovery-timeout  (Duration/ofSeconds 2)}} f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-picker-test"})
        db (str (fs/path dir "broker.db"))
        ui-sock (str (fs/path dir "ui.sock"))
        setup-sock (str (fs/path dir "setup.sock"))
        decide-sock (str (fs/path dir "decide.sock"))
        token-file (str (fs/path dir "swamp-token"))
        audits (atom [])
        err-log (StringWriter.)
        prev-err *err*
        st (store/start! db (merge {:clock clock :audit-out #(swap! audits conj %)} store-opts))
        _ (when world-data (world/seed! db world-data))
        _ (spit token-file (str swamp-token-sentinel "\n"))
        fg (fake-google/start!)
        oauth-client (oauth/client {:client-id     world/client
                                    :client-secret (oauth/secret client-secret-sentinel)
                                    :origin        fake-google/origin
                                    :endpoints     (:endpoints fg)})
        coord (when google-configured?
                (coordinator/coordinator st oauth-client {:consent? true :clock clock}))
        reg (setup/registry st definitions {:clock clock :ttl ttl})
        setup-srv (setup/start! reg setup-sock {:peer-user me})
        swamp (start-swamp-mcp! (or on-discover (fn [{:keys [out]}] (write-mcp-ok! out))))
        starter (when discovery-enabled?
                  (discovery/starter reg {:swamp-url  (:url swamp)
                                          :token-file token-file
                                          :timeout    discovery-timeout}))
        decide-srv (socket/start! st decide-sock {})
        combined-css (str pages/css "\n" picker/css)
        js-body "/* synthetic datastar */"
        css-path (digest-path combined-css)
        js-path (digest-path js-body)
        ctx {:store      st
             :clock      clock
             :connectors {:enabled?           (boolean google-configured?)
                          :google-configured? (boolean google-configured?)
                          :consent-enabled?   (boolean google-configured?)
                          :definitions        definitions
                          :coordinator        coord
                          :setup-registry     reg
                          :discovery          starter
                          :status             {:google    {:state (if google-configured? :running :disabled)}
                                               :setup     {:state :running}
                                               :discovery {:state (if starter :running :disabled)}}}}
        routes (lib/routes 'ts-broker.accounts 'ts-broker.pages 'ts-broker.actions)
        app (merge routes
                   {:ctx     ctx
                    :members world-members
                    :renders (atom {})
                    :assets  {:css {:path css-path :body combined-css :gzip-body (.getBytes "" StandardCharsets/UTF_8)
                                    :headers {"Cache-Control" "max-age=31536000, immutable"
                                              "Content-Type"  "text/css; charset=utf-8"}}
                              :js  {:path js-path :body js-body :gzip-body (.getBytes "" StandardCharsets/UTF_8)
                                    :headers {"Cache-Control" "max-age=31536000, immutable"
                                              "Content-Type"  "text/javascript; charset=utf-8"}}}})
        ui-path (Path/of ui-sock (into-array String []))
        _ (listener/prepare-socket-path! ui-path)
        http-srv (server/run-server (combined-handler app)
                                    {:address-finder       (constantly (UnixDomainSocketAddress/of ui-path))
                                     :channel-factory      (fn [_] (ServerSocketChannel/open StandardProtocolFamily/UNIX))
                                     :legacy-return-value? false})
        _ (Files/setPosixFilePermissions ui-path (PosixFilePermissions/fromString "rw-------"))
        bridge (tcp-bridge ui-sock)]
    (alter-var-root #'*err* (constantly err-log))
    (try
      (f {:base        (:base bridge)
          :store       st
          :db          db
          :reg         reg
          :starter     starter
          :coord       coord
          :setup-sock  setup-sock
          :decide-sock decide-sock
          :ui-sock     ui-sock
          :swamp       swamp
          :fake-google fg
          :audits      audits
          :err-log     err-log
          :css-path    css-path
          :js-path     js-path
          :dir         dir})
      (finally
        (alter-var-root #'*err* (constantly prev-err))
        ((:stop bridge))
        (some-> (server/server-stop! http-srv {:timeout 1000}) deref)
        (socket/stop! decide-srv)
        (when starter (discovery/stop! starter))
        (setup/stop-server! setup-srv)
        (when coord (coordinator/stop! coord))
        (setup/stop! reg)
        ((:stop! swamp))
        (fake-google/stop! fg)
        (store/stop! st)
        (fs/delete-tree dir)))))

(defn- http-req [base method path & {:keys [headers body as]}]
  (http-client/request (cond-> {:client  client
                                :method  method
                                :uri     (str base path)
                                :headers (into {} (remove (comp nil? val)) headers)
                                :body    body
                                :throw   false
                                :timeout 5000}
                         as (assoc :as as))))

(defn- form-encode [pairs]
  (str/join "&" (for [[k v] pairs]
                  (str (URLEncoder/encode (name k) "UTF-8") "=" (URLEncoder/encode (str v) "UTF-8")))))

(defn- parse-sse-events
  "Parses a complete SSE body into a vector of `{:event :data}` maps."
  [text]
  (let [normalized (-> (str text) (str/replace "\r\n" "\n"))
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

(defn- assert-no-store-and-unframed! [resp label]
  (is (= "no-store" (get-in resp [:headers "cache-control"])) (str label ": Cache-Control no-store"))
  (is (= "frame-ancestors 'none'" (get-in resp [:headers "content-security-policy"])) (str label ": CSP"))
  (is (= "DENY" (get-in resp [:headers "x-frame-options"])) (str label ": X-Frame-Options")))

(defn- report-frame [member account-id setup-ref calendars]
  (let [[def-id def-name] (first (filter #(= member (nth % 2)) definitions))]
    {"v"          1
     "op"         "report"
     "definition" {"id" def-id "name" def-name}
     "member"     member
     "accountId"  account-id
     "setup"      setup-ref
     "complete"   true
     "calendars"  calendars}))

(defn- checked-radios
  "Returns a map of calendarId -> checked radio level from rendered HTML."
  [html]
  (into {}
        (for [[_ attrs] (re-seq #"<input ([^>]*type=\"radio\"[^>]*checked=\"checked\"[^>]*|[^>]*checked[^>]*type=\"radio\"[^>]*)>" html)
              :let [[_ cid] (re-find #"name=\"access\[([^\]]+)\]\"" attrs)
                    [_ lvl] (re-find #"value=\"([^\"]+)\"" attrs)]
              :when (and cid lvl)]
          [cid lvl])))

(defn- disabled-radios
  "Returns a map of calendarId -> set of disabled radio levels."
  [html]
  (reduce (fn [acc [_ attrs]]
            (let [[_ cid] (re-find #"name=\"access\[([^\]]+)\]\"" attrs)
                  [_ lvl] (re-find #"value=\"([^\"]+)\"" attrs)]
              (if (and cid lvl (re-find #"\bdisabled\b" attrs))
                (update acc cid (fnil conj #{}) lvl)
                acc)))
          {}
          (re-seq #"<input ([^>]*type=\"radio\"[^>]*)>" html)))

(defn- hidden-inputs [html]
  (into {}
        (for [[_ attrs] (re-seq #"<input ([^>]*type=\"hidden\"[^>]*)>" html)
              :let [[_ n] (re-find #"name=\"([^\"]+)\"" attrs)
                    [_ v] (re-find #"value=\"([^\"]*)\"" attrs)]
              :when n]
          [n v])))

(defn- extract-outcome [sse-body]
  (let [[_ a b] (re-find #"id=\"picker-feedback\"[^>]*data-outcome=\"([^\"]+)\"|data-outcome=\"([^\"]+)\"[^>]*id=\"picker-feedback\""
                         sse-body)]
    (or a b)))

(defn- assert-no-leaks! [texts extra-sentinels]
  (let [sentinels (into #{}
                        (map str/lower-case)
                        (concat [swamp-token-sentinel run-id-sentinel client-secret-sentinel
                                 google-id-family google-id-primary google-id-choir google-id-busy google-id-school]
                                (map :credentialHandle (vals (:connections world/world)))
                                (map name (keys (:connections world/world)))
                                extra-sentinels))
        combined (str/lower-case (str/join "\n" texts))
        positive-detected? (boolean
                            (some #(str/includes? (str/lower-case (str "positive-control:" google-id-family)) %)
                                  sentinels))
        leaked-count (count (filter #(str/includes? combined %) sentinels))]
    (is positive-detected?
        "positive control confirms sentinel scanner catches a leaked Google calendar ID")
    (is (zero? leaked-count)
        "no sensitive sentinel leaked into output surfaces")))

(deftest frozen-return-link-cases
  (doseq [{:keys [case origin query link]} return-link-cases]
    (is (= link (picker/return-link origin query)) case))
  (is (nil? (picker/return-link "http://moot-broker.example.ts.net" "return=live"))
      "non-https origin produces no return link")
  (with-picker-stack {}
    (fn [{:keys [base ui-sock]}]
      (let [expected-dev (picker/return-link fake-google/origin "return=dev")
            resp-dev (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=dev"
                               :headers casey-login)
            resp-bad (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=https%3A%2F%2Fevil.example"
                               :headers casey-login)
            resp-dup (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=dev&return=live"
                               :headers casey-login)
            raw-mal (raw-uds-get ui-sock "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=%zz"
                                 "casey@example.test")]
        (is (= [200 200 200] (mapv :status [resp-dev resp-bad resp-dup])))
        (is (str/starts-with? raw-mal "HTTP/1.1 200 OK"))
        (is (str/includes? (:body resp-dev) expected-dev))
        (is (str/includes? (:body resp-dev) "Return to Mycroft"))
        (doseq [body [(:body resp-bad) (:body resp-dup) raw-mal]]
          (is (not (str/includes? body "intent://")))
          (is (not (str/includes? body "Return to Mycroft"))))))))

(def ^:private full-scopes
  ["openid" "email" google/scope-list google/scope-events])

(def ^:private read-scopes
  ["openid" "email" google/scope-list google/scope-events-read])

(defn- picker-case-world [{:keys [accountId owner state ceiling credentialCeiling revision]}]
  {:connections {:sub-picker {:credentialHandle "picker-fixture-grant"
                              :scopes           (if (= "read" credentialCeiling) read-scopes full-scopes)
                              :working          (not= "off" credentialCeiling)}
                 :sub-other  {:credentialHandle "picker-fixture-grant-other"
                              :scopes           full-scopes
                              :working          true}}
   :links       (cond-> {(keyword accountId) {:member     owner
                                              :sub        "sub-picker"
                                              :label      "Fixture Account"
                                              :state      state
                                              :ceiling    ceiling
                                              :revision   revision
                                              :selections []}}
                  (= accountId "acct_caseypersonalaaaaaaaaaaaaa")
                  (assoc :acct_caseysharedaaaaaaaaaaaaaaa {:member     "casey"
                                                           :sub        "sub-other"
                                                           :label      "Other Link"
                                                           :state      "ok"
                                                           :ceiling    "edit"
                                                           :revision   revision
                                                           :selections []}))})

(deftest frozen-picker-cases-over-uds-http
  (doseq [{:keys [case input expect]} (world/fixture "picker")
          :let [{:keys [member link discovered submission]} input
                login (if (= "viki" member) "viki@example.test" "casey@example.test")
                headers {"Tailscale-User-Login" login
                         "Datastar-Request"     "true"
                         "Sec-Fetch-Site"       "same-origin"
                         "Content-Type"         "application/json"}]]
    (testing case
      (with-picker-stack {:world-data (picker-case-world link)}
        (fn [{:keys [base store db reg]}]
          (let [conn (sq/open db)]
            (try
              (doseq [{:keys [calendarId]} discovered]
                (sq/execute! conn ["insert into google_calendar (calendar_id, account_id, google_id) values (?, ?, ?)"
                                   calendarId (:accountId link) (str "google-secret-" calendarId)]))
              (finally
                (sq/close! conn))))
          (let [stp "stp_pickerfixtureaaaaaaaaaaaa"
                def-id (first (first (filter #(= (:owner link) (nth % 2)) definitions)))]
            (swap! (:sessions reg) assoc stp
                   {:member     (:owner link)
                    :account-id (:accountId link)
                    :definition def-id
                    :state      "reported"
                    :seq        1
                    :expires-at (.plus (Instant/now) (Duration/ofMinutes 2))
                    :candidates (mapv (fn [{:keys [calendarId accessRole]}]
                                        {:calendar-id calendarId :name "Cal" :access-role accessRole})
                                      discovered)})
            (let [payload (assoc submission :setup stp)
                  resp (http-req base :post picker/action-path
                                 :headers headers
                                 :body (json/generate-string payload))]
              (assert-no-store-and-unframed! resp case)
              (if (:accept expect)
                (do (is (= 200 (:status resp)))
                    (is (= "saved" (extract-outcome (:body resp))))
                    (let [saved (:selections (store/read store #(connections/account % member (:accountId submission))))]
                      (is (= (:selected expect)
                             (mapv (fn [{:keys [calendar-id access]}] {:calendarId calendar-id :access access})
                                   saved)))))
                (let [err (:error expect)]
                  (if (= "not_found" err)
                    (do (is (= 404 (:status resp)))
                        (is (str/includes? (:body resp) "(not_found)")))
                    (do (is (= 200 (:status resp)))
                        (is (= err (extract-outcome (:body resp))))))
                  (when-let [acct (store/read store #(connections/account % member (:accountId submission)))]
                    (is (= [] (:selections acct)) "rejected submission commits nothing")))))))))))

(deftest end-to-end-discovery-sse-and-form-save-over-uds
  (let [setup-sock-ref (atom nil)
        disc-started (CountDownLatch. 1)
        allow-report (CountDownLatch. 1)]
    (with-picker-stack
      {:on-discover (fn [{:keys [account-id setup out]}]
                      (write-mcp-ok! out)
                      (.countDown disc-started)
                      (future
                        (.await allow-report 5 TimeUnit/SECONDS)
                        (send-uds-line!
                         @setup-sock-ref
                         (report-frame "casey" account-id setup
                                       [{"providerId" google-id-family "summary" "Family" "accessRole" "owner"}
                                        {"providerId" google-id-primary "summary" google-id-primary "accessRole" "owner"}
                                        {"providerId" google-id-choir "summary" "Family" "accessRole" "reader"}
                                        {"providerId" google-id-busy "summary" "Colleague" "accessRole" "freeBusyReader"}]))))}
      (fn [{:keys [base store reg setup-sock swamp audits err-log css-path js-path]}]
        (reset! setup-sock-ref setup-sock)

        (testing "GET renders accessible picker page with 2 assets, no-store, no polling, and zero Swamp calls"
          (let [resp (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=live"
                               :headers casey-login)
                body (:body resp)
                asset-paths (map second (re-seq #"(?:href|src)=\"(/[A-Za-z0-9_-]{16})\"" body))]
            (is (= 200 (:status resp)))
            (assert-no-store-and-unframed! resp "GET picker")
            (is (= [css-path js-path] asset-paths) "exact 2-asset contract preserved")
            (is (str/includes? body "Choose calendars"))
            (is (str/includes? body "retryMaxCount: 0"))
            (is (not (str/includes? body "retryMaxCount: Infinity")) "picker never polls or loops retries")
            (is (zero? (count @(:calls swamp))) "GET never starts discovery")))

        (testing "POST starts discovery, streams one datastar-patch-signals event + form, then closes"
          (let [sse-fut (future
                          (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=live"
                                    :headers casey-datastar
                                    :body "{}"))]
            (is (.await disc-started 5 TimeUnit/SECONDS) "discovery starter called loopback Swamp MCP")
            (let [call (first @(:calls swamp))]
              (is (= "google-calendar-casey" (:behavior call)))
              (is (= "discover" (:method call)))
              (is (= "acct_caseypersonalaaaaaaaaaaaaa" (:account-id call)))
              (is (= (str "Bearer " swamp-token-sentinel) (:auth call)))
              (.countDown allow-report)
              (let [resp (deref sse-fut 5000 nil)
                    events (parse-sse-events (:body resp))
                    sigs (sse-signals events)
                    els (sse-elements events)
                    form-html (last els)
                    hiddens (hidden-inputs form-html)
                    checked (checked-radios form-html)
                    disabled (disabled-radios form-html)
                    candidates (get (first sigs) "candidates")
                    by-role (into {} (map (juxt #(get % "name") identity)) candidates)
                    primary-id (get-in by-role ["Unnamed calendar" "calendarId"])
                    colleague-id (get-in by-role ["Colleague" "calendarId"])
                    family-cands (filter #(= "Family" (get % "name")) candidates)
                    family-owner-id (get (first (filter #(= "owner" (get % "accessRole")) family-cands)) "calendarId")
                    family-reader-id (get (first (filter #(= "reader" (get % "accessRole")) family-cands)) "calendarId")]
                (is (= 200 (:status resp)))
                (assert-no-store-and-unframed! resp "POST discovery SSE")
                (is (= 1 (count sigs)) "exactly one datastar-patch-signals event")
                (is (= "reported" (get (first sigs) "state")))
                (is (= 4 (count candidates)))
                (is (every? #(google/id? "cal_" (get % "calendarId")) candidates))
                (is (= #{"state" "candidates"} (set (keys (first sigs)))) "no setup timing or runId in signals")
                (is (= (:setup call) (get hiddens "setup")))
                (is (= "acct_caseypersonalaaaaaaaaaaaaa" (get hiddens "accountId") (get hiddens "formAccountId")))
                (is (= "live" (get hiddens "return")))
                (is (str/includes? form-html "Duplicate 1 of 2"))
                (is (str/includes? form-html "Duplicate 2 of 2"))
                (is (str/includes? form-html "Unnamed calendar"))
                (is (= "edit" (get checked family-owner-id)) "previously saved Family retains edit")
                (is (= "off" (get checked primary-id)) "unselected primary calendar is never preselected")
                (is (= "off" (get checked family-reader-id)) "unselected duplicate calendar starts off")
                (is (= "off" (get checked colleague-id)))
                (is (= #{"edit"} (get disabled family-reader-id)) "reader calendar disables edit")
                (is (= #{"read" "edit"} (get disabled colleague-id)) "freeBusyReader disables read and edit")
                (is (empty? @(:watchers reg)) "closed SSE stream leaves no leaked watchers")

                (testing "SSE reconnect on ended session gets final state immediately and closes"
                  (let [reconn (http-req base :post
                                         (str "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?setup=" (:setup call))
                                         :headers casey-datastar
                                         :body "{}")
                        re-sigs (sse-signals (parse-sse-events (:body reconn)))]
                    (is (= 200 (:status reconn)))
                    (assert-no-store-and-unframed! reconn "SSE reconnect")
                    (is (= sigs re-sigs))))

                (testing "form submission commits selected calendars and updates /api/v1/connectors"
                  (let [save-resp (http-req base :post picker/action-path
                                            :headers (assoc casey-datastar "Content-Type" "application/x-www-form-urlencoded")
                                            :body (form-encode [["accountId" (get hiddens "accountId")]
                                                                ["formAccountId" (get hiddens "formAccountId")]
                                                                ["setup" (get hiddens "setup")]
                                                                ["revision" (get hiddens "revision")]
                                                                ["return" "live"]
                                                                [(str "access[" family-owner-id "]") "edit"]
                                                                [(str "access[" family-reader-id "]") "read"]
                                                                [(str "access[" primary-id "]") "off"]
                                                                [(str "access[" colleague-id "]") "off"]]))
                        acct (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa"))]
                    (is (= 200 (:status save-resp)))
                    (assert-no-store-and-unframed! save-resp "POST save form")
                    (is (= "saved" (extract-outcome (:body save-resp))))
                    (is (str/includes? (:body save-resp) "Saved 2 calendars."))
                    (is (str/includes? (:body save-resp) "Return to Mycroft"))
                    (is (= [{:calendar-id family-owner-id :name "Family" :access "edit" :access-role "owner"}
                            {:calendar-id family-reader-id :name "Family" :access "read" :access-role "reader"}]
                           (:selections acct)))
                    (is (not= (get hiddens "revision") (:revision acct)) "revision bumped on save")

                    (testing "replaying the submitted form is rejected as stale_form"
                      (let [replay (http-req base :post picker/action-path
                                             :headers (assoc casey-datastar "Content-Type" "application/x-www-form-urlencoded")
                                             :body (form-encode [["accountId" (get hiddens "accountId")]
                                                                 ["formAccountId" (get hiddens "formAccountId")]
                                                                 ["setup" (get hiddens "setup")]
                                                                 ["revision" (get hiddens "revision")]
                                                                 [(str "access[" family-owner-id "]") "read"]]))]
                        (is (= 200 (:status replay)))
                        (is (= "stale_form" (extract-outcome (:body replay))))))

                    (assert-no-leaks! [(:body resp) (:body save-resp) (pr-str @audits) (str err-log)]
                                      [])))))))))))

(deftest fresh-link-never-preselects-sole-or-primary-calendar
  (let [setup-sock-ref (atom nil)]
    (with-picker-stack
      {:on-discover (fn [{:keys [account-id setup out]}]
                      (write-mcp-ok! out)
                      (future
                        (send-uds-line!
                         @setup-sock-ref
                         (report-frame "viki" account-id setup
                                       [{"providerId" google-id-school "summary" "School" "accessRole" "owner"}]))))}
      (fn [{:keys [base store setup-sock]}]
        (reset! setup-sock-ref setup-sock)
        (let [resp (http-req base :post "/accounts/google/acct_vikinewaaaaaaaaaaaaaaaaaaa/calendar"
                             :headers viki-datastar
                             :body "{}")
              form-html (last (sse-elements (parse-sse-events (:body resp))))
              hiddens (hidden-inputs form-html)
              checked (checked-radios form-html)
              [cal-id level] (first checked)]
          (is (= 200 (:status resp)))
          (is (= 1 (count checked)))
          (is (google/id? "cal_" cal-id))
          (is (= "off" level) "sole owned calendar defaults to off, never read or edit")
          (let [save (http-req base :post picker/action-path
                               :headers (assoc viki-datastar "Content-Type" "application/x-www-form-urlencoded")
                               :body (form-encode [["accountId" (get hiddens "accountId")]
                                                   ["formAccountId" (get hiddens "formAccountId")]
                                                   ["setup" (get hiddens "setup")]
                                                   ["revision" (get hiddens "revision")]
                                                   [(str "access[" cal-id "]") "off"]]))]
            (is (= 200 (:status save)))
            (is (= "saved" (extract-outcome (:body save))))
            (is (= [] (:selections (store/read store #(connections/account % "viki" "acct_vikinewaaaaaaaaaaaaaaaaaaa")))))))))))

(deftest role-downgrade-supersession-and-disable-without-revoke
  (let [setup-sock-ref (atom nil)
        round (atom 0)]
    (with-picker-stack
      {:on-discover (fn [{:keys [account-id setup out]}]
                      (let [n (swap! round inc)]
                        (write-mcp-ok! out)
                        (future
                          (send-uds-line!
                           @setup-sock-ref
                           (report-frame "casey" account-id setup
                                         [{"providerId" google-id-family
                                           "summary"    "Family"
                                           "accessRole" (if (= 1 n) "owner" "reader")}])))))}
      (fn [{:keys [base store setup-sock fake-google]}]
        (reset! setup-sock-ref setup-sock)
        (let [tab1 (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                             :headers casey-datastar
                             :body "{}")
              h1 (hidden-inputs (last (sse-elements (parse-sse-events (:body tab1)))))
              tab2 (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                             :headers casey-datastar
                             :body "{}")
              form2 (last (sse-elements (parse-sse-events (:body tab2))))
              h2 (hidden-inputs form2)
              checked2 (checked-radios form2)
              disabled2 (disabled-radios form2)
              cal-id (first (keys checked2))]
          (is (= "read" (get checked2 cal-id)) "previously edit selection is capped down to read")
          (is (= #{"edit"} (get disabled2 cal-id)) "edit radio is disabled after role downgrade")
          (is (str/includes? form2 "Previously edit; now capped at read."))

          (testing "stale Tab 1 cannot commit edit using its superseded reported session"
            (let [stale-save (http-req base :post picker/action-path
                                       :headers (assoc casey-datastar "Content-Type" "application/json")
                                       :body (json/generate-string
                                              {"accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                               "setup"      (get h1 "setup")
                                               "revision"   (get h1 "revision")
                                               "selections" [{"calendarId" cal-id "access" "edit"}]}))]
              (is (= 200 (:status stale-save)))
              (is (= "stale_form" (extract-outcome (:body stale-save))))))

          (testing "Tab 2 tampered edit is rejected as above_ceiling"
            (let [tampered (http-req base :post picker/action-path
                                     :headers (assoc casey-datastar "Content-Type" "application/json")
                                     :body (json/generate-string
                                            {"accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                             "setup"      (get h2 "setup")
                                             "revision"   (get h2 "revision")
                                             "selections" [{"calendarId" cal-id "access" "edit"}]}))]
              (is (= 200 (:status tampered)))
              (is (= "above_ceiling" (extract-outcome (:body tampered))))))

          (testing "saving empty selections disables Calendar without revoking Google"
            (let [disable (http-req base :post picker/action-path
                                    :headers (assoc casey-datastar "Content-Type" "application/json")
                                    :body (json/generate-string
                                           {"accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                            "setup"      (get h2 "setup")
                                            "revision"   (get h2 "revision")
                                            "selections" []}))
                  disc-resp (http-req base :get "/api/v1/connectors" :headers casey-login)
                  disc-accts (get-in (json/parse-string (:body disc-resp) true) [:connectors 0 :accounts])
                  personal (first (filter #(= "acct_caseypersonalaaaaaaaaaaaaa" (:accountId %)) disc-accts))]
              (is (= 200 (:status disable)))
              (is (= "saved" (extract-outcome (:body disable))))
              (is (str/includes? (:body disable) "Calendar turned off"))
              (is (= "disabled" (:state personal)) "/api/v1/connectors reflects disabled state")
              (is (some? (store/read store #(connections/link-credential % "casey" "acct_caseypersonalaaaaaaaaaaaaa")))
                  "stored refresh credential stays intact")
              (is (empty? (fake-google/calls fake-google :revoke)) "Google revoke is never called"))))))))

(deftest mixed-member-cross-link-disconnect-expiry-and-supersession
  (let [now (atom (Instant/parse "2026-12-23T09:00:00Z"))]
    (with-picker-stack {:clock #(deref now) :ttl (Duration/ofSeconds 2)}
      (fn [{:keys [base store reg setup-sock swamp]}]
        (testing "admin Casey cannot open Viki's picker or SSE; Viki cannot open Casey's"
          (doseq [[hdrs method path body]
                  [[casey-login :get "/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa/calendar" nil]
                   [casey-datastar :post "/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa/calendar" "{}"]
                   [viki-login :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar" nil]
                   [viki-datastar :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar" "{}"]
                   [casey-login :get "/accounts/google/100000000000000000001/calendar" nil]
                   [casey-login :get "/accounts/google/acct_nonexistentaaaaaaaaaaaaa/calendar" nil]]]
            (let [r (http-req base method path :headers hdrs :body body)]
              (is (= 404 (:status r)) (str method " " path))
              (assert-no-store-and-unframed! r (str method " " path)))))

        (testing "cross-link and cross-member setup refs are rejected with 404 on SSE and save (even with empty selections)"
          (let [{stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")]
            (send-uds-line! setup-sock (report-frame "casey" "acct_caseypersonalaaaaaaaaaaaaa" stp
                                                     [{"providerId" google-id-family "summary" "Family" "accessRole" "owner"}]))
            (let [cross-sse (http-req base :post (str "/accounts/google/acct_caseysharedaaaaaaaaaaaaaaa/calendar?setup=" stp)
                                      :headers casey-datastar :body "{}")
                  viki-sse (http-req base :post (str "/accounts/google/acct_vikisharedaaaaaaaaaaaaaaaa/calendar?setup=" stp)
                                     :headers viki-datastar :body "{}")
                  shared-rev (:revision (store/read store #(connections/account % "casey" "acct_caseysharedaaaaaaaaaaaaaaa")))
                  cross-save (http-req base :post picker/action-path
                                       :headers (assoc casey-datastar "Content-Type" "application/json")
                                       :body (json/generate-string
                                              {"accountId"  "acct_caseysharedaaaaaaaaaaaaaaa"
                                               "setup"      stp
                                               "revision"   shared-rev
                                               "selections" []}))
                  tampered-form (http-req base :post picker/action-path
                                          :headers (assoc casey-datastar "Content-Type" "application/json")
                                          :body (json/generate-string
                                                 {"accountId"     "acct_caseysharedaaaaaaaaaaaaaaa"
                                                  "formAccountId" "acct_caseypersonalaaaaaaaaaaaaa"
                                                  "setup"         stp
                                                  "revision"      shared-rev
                                                  "selections"    []}))]
              (is (= [404 404 404 404] (mapv :status [cross-sse viki-sse cross-save tampered-form])))
              (is (= 1 (count (:selections (store/read store #(connections/account % "casey" "acct_caseysharedaaaaaaaaaaaaaaa")))))
                  "cross-link save never mutates target link"))))

        (testing "open session supersession sends failed/superseded on SSE and closes"
          (let [{stp1 :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
                sse1 (future (http-req base :post (str "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?setup=" stp1)
                                       :headers casey-datastar :body "{}"))]
            (Thread/sleep 80)
            (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
            (let [r (deref sse1 3000 nil)]
              (is (= 200 (:status r)))
              (is (= [{"state" "failed" "reason" "superseded"}] (sse-signals (parse-sse-events (:body r))))))))

        (testing "expired session sends expired on SSE and rejects save as stale_form"
          (let [{stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")
                rev (:revision (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa")))]
            (reset! now (Instant/parse "2026-12-23T09:05:00Z"))
            (let [sse (http-req base :post (str "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?setup=" stp)
                                :headers casey-datastar :body "{}")
                  save (http-req base :post picker/action-path
                                 :headers (assoc casey-datastar "Content-Type" "application/json")
                                 :body (json/generate-string {"accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                                              "setup"      stp
                                                              "revision"   rev
                                                              "selections" []}))]
              (is (= [{"state" "expired"}] (sse-signals (parse-sse-events (:body sse)))))
              (is (= "stale_form" (extract-outcome (:body save)))))))

        (testing "reconnect_required link renders reconnect state without starting discovery"
          (let [calls-before (count @(:calls swamp))
                get-r (http-req base :get "/accounts/google/acct_vikiworkaaaaaaaaaaaaaaaaaa/calendar" :headers viki-login)
                post-r (http-req base :post "/accounts/google/acct_vikiworkaaaaaaaaaaaaaaaaaa/calendar"
                                 :headers viki-datastar :body "{}")
                save-r (http-req base :post picker/action-path
                                 :headers (assoc viki-datastar "Content-Type" "application/json")
                                 :body (json/generate-string {"accountId"  "acct_vikiworkaaaaaaaaaaaaaaaaaa"
                                                              "revision"   "r0"
                                                              "selections" []}))]
            (is (= 200 (:status get-r)))
            (is (str/includes? (:body get-r) "Reconnect account"))
            (is (not (str/includes? (:body get-r) "data-init")))
            (is (= 200 (:status post-r)))
            (is (= [{"state" "failed" "reason" "reconnect_required"}] (sse-signals (parse-sse-events (:body post-r)))))
            (is (= 200 (:status save-r)))
            (is (= "reconnect_required" (extract-outcome (:body save-r))))
            (is (= calls-before (count @(:calls swamp))) "reconnect_required never starts Swamp discovery")))

        (testing "disconnect during discovery ends session and rejects subsequent save with 404"
          (let [{stp :setup} (setup/open! reg "casey" "acct_caseyclubaaaaaaaaaaaaaaaaa")
                rev (:revision (store/read store #(connections/account % "casey" "acct_caseyclubaaaaaaaaaaaaaaaaa")))
                sse (future (http-req base :post (str "/accounts/google/acct_caseyclubaaaaaaaaaaaaaaaaa/calendar?setup=" stp)
                                      :headers casey-datastar :body "{}"))]
            (Thread/sleep 80)
            (store/write! store {:command    :google/disconnect
                                 :actor      "casey@example.test"
                                 :member     "casey"
                                 :account-id "acct_caseyclubaaaaaaaaaaaaaaaaa"
                                 :confirm    "acct_caseyclubaaaaaaaaaaaaaaaaa"})
            (send-uds-line! setup-sock (report-frame "casey" "acct_caseyclubaaaaaaaaaaaaaaaaa" stp
                                                     [{"providerId" "c_club@example.test" "summary" "Club" "accessRole" "owner"}]))
            (let [r (deref sse 3000 nil)
                  save (http-req base :post picker/action-path
                                 :headers (assoc casey-datastar "Content-Type" "application/json")
                                 :body (json/generate-string {"accountId"  "acct_caseyclubaaaaaaaaaaaaaaaaa"
                                                              "setup"      stp
                                                              "revision"   rev
                                                              "selections" []}))]
              (is (= [{"state" "failed" "reason" "not_found"}] (sse-signals (parse-sse-events (:body r)))))
              (is (= 404 (:status save))))))))))

(deftest auth-csrf-malformed-swamp-failure-and-ordinary-decides-preserved
  (let [stall-swamp (atom false)
        swamp-arrived (CountDownLatch. 1)
        swamp-release (CountDownLatch. 1)]
    (with-picker-stack
      {:on-discover (fn [{:keys [out]}]
                      (if @stall-swamp
                        (do (.countDown swamp-arrived)
                            (.await swamp-release 3 TimeUnit/SECONDS)
                            (write-mcp-error! out 500))
                        (write-mcp-error! out 500)))
       :discovery-timeout (Duration/ofMillis 400)}
      (fn [{:keys [base decide-sock]}]
        (testing "auth, CSRF, method, and malformed body gates"
          (is (= 403 (:status (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"))))
          (is (= 403 (:status (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                        :headers {"Tailscale-User-Login" "guest@example.test"}))))
          (is (= 405 (:status (http-req base :delete "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                        :headers casey-login))))
          (is (= 403 (:status (http-req base :post picker/action-path :headers casey-login :body "{}"))))
          (is (= 404 (:status (http-req base :get picker/action-path :headers casey-login))))
          (is (= 400 (:status (http-req base :post picker/action-path
                                        :headers (assoc casey-datastar "Content-Type" "application/json")
                                        :body "{}")))
              "missing accountId is 400 malformed")
          (is (= 400 (:status (http-req base :post picker/action-path
                                        :headers (assoc casey-datastar "Content-Type" "application/json")
                                        :body "{\"accountId\":\"acct_caseypersonalaaaaaaaaaaaaa\",\"accountId\":\"acct_caseypersonalaaaaaaaaaaaaa\"}")))
              "duplicate JSON keys rejected as 400")
          (is (= 400 (:status (http-req base :post picker/action-path
                                        :headers (assoc casey-datastar "Content-Type" "application/x-www-form-urlencoded")
                                        :body "accountId=%FF")))
              "invalid UTF-8 rejected as 400")
          (is (= 200 (:status (http-req base :post picker/action-path
                                        :headers (assoc viki-datastar "Content-Type" "application/json")
                                        :body (json/generate-string {"accountId" "acct_vikisharedaaaaaaaaaaaaaaaa"}))))
              "route-access case: member saves calendars on own link answers 200 without committing")
          (is (= 404 (:status (http-req base :post picker/action-path
                                        :headers (assoc casey-datastar "Content-Type" "application/json")
                                        :body (json/generate-string {"accountId" "acct_vikisharedaaaaaaaaaaaaaaaa"}))))
              "route-access case: another member's link in action body answers 404"))

        (testing "Swamp start refusal propagates cleanly via SSE"
          (let [r (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                            :headers casey-datastar :body "{}")]
            (is (= 200 (:status r)))
            (is (= [{"state" "failed" "reason" "start_refused"}] (sse-signals (parse-sse-events (:body r)))))))

        (testing "admin routes remain protected and ordinary decide.sock answers while discovery is stalled"
          (is (= 200 (:status (http-req base :get "/admin" :headers casey-login))))
          (is (= 403 (:status (http-req base :get "/admin" :headers viki-login))))
          (reset! stall-swamp true)
          (let [sse-fut (future (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                          :headers casey-datastar :body "{}"))]
            (try
              (is (.await swamp-arrived 2 TimeUnit/SECONDS))
              (let [t0 (System/nanoTime)
                    dec-ans (send-uds-line! decide-sock
                                            {:op         "decide"
                                             :identity   "tag:t3-alice"
                                             :node       "t3-alice"
                                             :groups     []
                                             :modes      ["inject"]
                                             :credential "UNKNOWN"
                                             :host       "api.example.com"
                                             :header     "Authorization"
                                             :mode       "inject"})
                    ms (quot (- (System/nanoTime) t0) 1000000)]
                (is (= {:decision "deny" :reason "unknown"} dec-ans))
                (is (< ms 200) "ordinary decide completes promptly while picker discovery stalls")
                (let [r (deref sse-fut 3000 nil)]
                  (is (= [{"state" "failed" "reason" "swamp_unavailable"}]
                         (sse-signals (parse-sse-events (:body r)))))))
              (finally
                (.countDown swamp-release)))))))))

(deftest unconfigured-google-hides-picker-routes
  (with-picker-stack {:google-configured? false :discovery-enabled? false}
    (fn [{:keys [base]}]
      (is (= 404 (:status (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                    :headers casey-login))))
      (is (= 404 (:status (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                    :headers casey-datastar :body "{}"))))
      (is (= 404 (:status (http-req base :post picker/action-path
                                    :headers (assoc casey-datastar "Content-Type" "application/json")
                                    :body (json/generate-string {"accountId" "acct_caseypersonalaaaaaaaaaaaaa"}))))))))

(deftest form-malformed-cases-readonly-credential-empty-account-and-setup-binding
  (let [setup-sock-ref (atom nil)
        mode (atom :readonly)]
    (with-picker-stack
      {:on-discover (fn [{:keys [account-id setup out]}]
                      (write-mcp-ok! out)
                      (future
                        (let [member (if (str/starts-with? account-id "acct_viki") "viki" "casey")
                              cals (case @mode
                                     :readonly [{"providerId" "c_club@example.test" "summary" "Club" "accessRole" "owner"}]
                                     :empty [])]
                          (send-uds-line! @setup-sock-ref (report-frame member account-id setup cals)))))}
      (fn [{:keys [base reg setup-sock]}]
        (reset! setup-sock-ref setup-sock)

        (testing "read-only stored credential caps owned calendar to read in HTML and rejects form tampering"
          (let [get-r (http-req base :get "/accounts/google/acct_caseyclubaaaaaaaaaaaaaaaaa/calendar" :headers casey-login)
                sse-r (http-req base :post "/accounts/google/acct_caseyclubaaaaaaaaaaaaaaaaa/calendar"
                                :headers casey-datastar :body "{}")
                form-html (last (sse-elements (parse-sse-events (:body sse-r))))
                hiddens (hidden-inputs form-html)
                disabled (disabled-radios form-html)
                cal-id (first (keys disabled))]
            (is (= 200 (:status get-r)))
            (is (str/includes? (:body get-r) "Read-only connection"))
            (is (= #{"edit"} (get disabled cal-id)))
            (doseq [[label pairs expected-err]
                    [["duplicate calendar in form"
                      [["accountId" (get hiddens "accountId")]
                       ["formAccountId" (get hiddens "formAccountId")]
                       ["setup" (get hiddens "setup")]
                       ["revision" (get hiddens "revision")]
                       [(str "access[" cal-id "]") "read"]
                       [(str "access[" cal-id "]") "off"]]
                      "malformed"]
                     ["raw Google calendar ID in form"
                      [["accountId" (get hiddens "accountId")]
                       ["formAccountId" (get hiddens "formAccountId")]
                       ["setup" (get hiddens "setup")]
                       ["revision" (get hiddens "revision")]
                       ["access[c_club@example.test]" "read"]]
                      "malformed"]
                     ["broken bracket key in form"
                      [["accountId" (get hiddens "accountId")]
                       ["formAccountId" (get hiddens "formAccountId")]
                       ["setup" (get hiddens "setup")]
                       ["revision" (get hiddens "revision")]
                       ["access[]" "read"]]
                      "malformed"]
                     ["tampered edit above stored credential ceiling"
                      [["accountId" (get hiddens "accountId")]
                       ["formAccountId" (get hiddens "formAccountId")]
                       ["setup" (get hiddens "setup")]
                       ["revision" (get hiddens "revision")]
                       [(str "access[" cal-id "]") "edit"]]
                      "above_ceiling"]]]
              (let [r (http-req base :post picker/action-path
                                :headers (assoc casey-datastar "Content-Type" "application/x-www-form-urlencoded")
                                :body (form-encode pairs))]
                (is (= 200 (:status r)) label)
                (is (= expected-err (extract-outcome (:body r))) label)))))

        (testing "empty account reports 0 candidates cleanly and allows saving"
          (reset! mode :empty)
          (let [sse-r (http-req base :post "/accounts/google/acct_vikinewaaaaaaaaaaaaaaaaaaa/calendar"
                                :headers viki-datastar :body "{}")
                sigs (sse-signals (parse-sse-events (:body sse-r)))
                form-html (last (sse-elements (parse-sse-events (:body sse-r))))
                hiddens (hidden-inputs form-html)]
            (is (= [{"state" "reported" "candidates" []}] sigs))
            (is (str/includes? form-html "No calendars were found on this Google account."))
            (let [save (http-req base :post picker/action-path
                                 :headers (assoc viki-datastar "Content-Type" "application/x-www-form-urlencoded")
                                 :body (form-encode [["accountId" (get hiddens "accountId")]
                                                     ["formAccountId" (get hiddens "formAccountId")]
                                                     ["setup" (get hiddens "setup")]
                                                     ["revision" (get hiddens "revision")]]))]
              (is (= 200 (:status save)))
              (is (= "saved" (extract-outcome (:body save)))))))

        (testing "5-arity setup/subscribe! with explicit nil account-id never matches"
          (let [{stp :setup} (setup/open! reg "casey" "acct_caseypersonalaaaaaaaaaaaaa")]
            (is (nil? (setup/subscribe! reg "casey" nil stp (fn [_]))))
            (is (nil? (setup/session reg "casey" "acct_caseysharedaaaaaaaaaaaaaaa" stp)))
            (is (= {:status :foreign} (setup/submission-session reg "casey" "acct_caseysharedaaaaaaaaaaaaaaa" stp)))
            (is (= {:status :open} (setup/submission-session reg "casey" "acct_caseypersonalaaaaaaaaaaaaa" stp)))))))))

(defmethod store/command ::hold-writer [_ {:keys [^CountDownLatch entered ^CountDownLatch release]}]
  (.countDown entered)
  (.await release 10 TimeUnit/SECONDS)
  nil)

(defn- read-line-crlf [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop [prev -1]
      (let [b (.read in)]
        (cond
          (neg? b) (when (pos? (.size out)) (.toString out "UTF-8"))
          (and (= prev 13) (= b 10)) (let [s (.toString out "UTF-8")]
                                       (subs s 0 (dec (count s))))
          :else (do (.write out b) (recur b)))))))

(defn- read-chunked-until-sse-event [^InputStream in]
  (let [sb (StringBuilder.)]
    (loop []
      (let [size-line (read-line-crlf in)
            n (when size-line (try (Long/parseLong (str/trim (first (str/split size-line #";" 2))) 16)
                                   (catch Exception _ nil)))]
        (when (and n (pos? n))
          (let [chunk (read-exact in n)]
            (read-line-crlf in)
            (.append sb (String. ^bytes chunk StandardCharsets/UTF_8))
            (let [s (.toString sb)]
              (if (str/includes? (str/replace s "\r\n" "\n") "\n\n")
                s
                (recur)))))))))

(defn- open-and-read-first-sse-event!
  "Opens a raw HTTP/1.1 POST SSE connection over `socket-path`, reads ONLY
  the response headers and the first complete SSE event (`\\n\\n`), and
  closes the connection immediately (simulating a dropped stream before
  report)."
  [socket-path target headers body]
  (with-open [ch (SocketChannel/open StandardProtocolFamily/UNIX)]
    (.connect ch (UnixDomainSocketAddress/of ^String socket-path))
    (let [body-bs (.getBytes ^String (or body "") StandardCharsets/UTF_8)
          req (str "POST " target " HTTP/1.1\r\n"
                   "Host: localhost\r\n"
                   (apply str (for [[k v] headers] (str k ": " v "\r\n")))
                   "Content-Length: " (alength body-bs) "\r\n"
                   "Connection: close\r\n\r\n")]
      (.write ch (ByteBuffer/wrap (.getBytes req StandardCharsets/ISO_8859_1)))
      (when (pos? (alength body-bs))
        (.write ch (ByteBuffer/wrap body-bs))))
    (let [in (Channels/newInputStream ch)
          head (read-until-crlf-crlf in)
          chunked? (boolean (re-find #"(?i)transfer-encoding:\s*chunked" (or head "")))
          first-event (if chunked?
                        (read-chunked-until-sse-event in)
                        (let [sb (StringBuilder.)]
                          (loop []
                            (let [b (.read in)]
                              (if (neg? b)
                                (.toString sb)
                                (do (.append sb (char b))
                                    (let [s (.toString sb)]
                                      (if (str/includes? (str/replace s "\r\n" "\n") "\n\n")
                                        s
                                        (recur)))))))))]
      {:head head :first-event first-event})))

(defn- await-until
  "Polls `pred` every 5 ms up to `timeout-ms`, returning true when met."
  [pred timeout-ms]
  (let [deadline (+ (System/nanoTime) (* (long timeout-ms) 1000000))]
    (loop []
      (cond
        (pred) true
        (>= (System/nanoTime) deadline) false
        :else (do (Thread/sleep 5) (recur))))))

(deftest supersession-between-snapshot-and-writer-loses-deterministically
  (let [setup-sock-ref (atom nil)
        round (atom 0)
        tab2-started (CountDownLatch. 1)
        allow-tab2-report (CountDownLatch. 1)]
    (with-picker-stack
      {:on-discover (fn [{:keys [account-id setup out]}]
                      (let [n (swap! round inc)]
                        (write-mcp-ok! out)
                        (if (= 1 n)
                          (future
                            (send-uds-line!
                             @setup-sock-ref
                             (report-frame "casey" account-id setup
                                           [{"providerId" google-id-family "summary" "Family" "accessRole" "owner"}])))
                          (do (.countDown tab2-started)
                              (future
                                (.await allow-tab2-report 5 TimeUnit/SECONDS)
                                (send-uds-line!
                                 @setup-sock-ref
                                 (report-frame "casey" account-id setup
                                               [{"providerId" google-id-family "summary" "Family" "accessRole" "reader"}])))))))}
      (fn [{:keys [base store setup-sock decide-sock]}]
        (reset! setup-sock-ref setup-sock)
        (let [tab1 (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                             :headers casey-datastar :body "{}")
              h1 (hidden-inputs (last (sse-elements (parse-sse-events (:body tab1)))))
              cal-id (first (keys (checked-radios (last (sse-elements (parse-sse-events (:body tab1)))))))
              baseline (http-req base :post picker/action-path
                                 :headers (assoc casey-datastar "Content-Type" "application/json")
                                 :body (json/generate-string
                                        {"accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                         "setup"      (get h1 "setup")
                                         "revision"   (get h1 "revision")
                                         "selections" [{"calendarId" cal-id "access" "read"}]}))
              acct-before (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa"))
              _ (is (= "saved" (extract-outcome (:body baseline))))
              _ (is (= [{:calendar-id cal-id :name "Family" :access "read" :access-role "owner"}]
                       (:selections acct-before)))
              _ (reset! round 0)
              tab1b (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                              :headers casey-datastar :body "{}")
              h1b (hidden-inputs (last (sse-elements (parse-sse-events (:body tab1b)))))
              entered (CountDownLatch. 1)
              release (CountDownLatch. 1)
              holder (store/submit! store {:command ::hold-writer :entered entered :release release})]
          (try
            (is (.await entered 5 TimeUnit/SECONDS) "writer is held deterministically")
            (let [save-fut (future
                             (http-req base :post picker/action-path
                                       :headers (assoc casey-datastar "Content-Type" "application/json")
                                       :body (json/generate-string
                                              {"accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                               "setup"      (get h1b "setup")
                                               "revision"   (get h1b "revision")
                                               "selections" [{"calendarId" cal-id "access" "edit"}]})))]
              (is (await-until #(pos? (.size ^java.util.concurrent.LinkedBlockingQueue (:queue store))) 5000)
                  "Tab 1 save passed pre-writer checks and entered store writer queue")
              (let [tab2-fut (future
                               (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                         :headers casey-datastar :body "{}"))]
                (is (.await tab2-started 5 TimeUnit/SECONDS)
                    "Tab 2 newer discovery opened without deadlocking on held writer")
                (.countDown release)
                (is (some? (deref holder 5000 nil)))
                (let [save-resp (deref save-fut 5000 nil)
                      acct-after (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa"))]
                  (is (= 200 (:status save-resp)))
                  (is (= "stale_form" (extract-outcome (:body save-resp)))
                      "superseded Tab 1 owner edit loses deterministically")
                  (is (= (:selections acct-before) (:selections acct-after))
                      "previous selections stay unchanged in SQLite")
                  (is (= (:revision acct-before) (:revision acct-after))
                      "link revision stays unchanged when superseded save is rejected"))
                (.countDown allow-tab2-report)
                (let [tab2-resp (deref tab2-fut 5000 nil)
                      dec-ans (send-uds-line! decide-sock
                                              {:op "decide" :identity "tag:t3-alice" :node "t3-alice"
                                               :groups [] :modes ["inject"] :credential "UNKNOWN"
                                               :host "api.example.com" :header "Authorization" :mode "inject"})]
                  (is (= 200 (:status tab2-resp)))
                  (is (= "reported" (get (first (sse-signals (parse-sse-events (:body tab2-resp)))) "state")))
                  (is (= {:decision "deny" :reason "unknown"} dec-ans)))))
            (finally
              (.countDown release)
              (.countDown allow-tab2-report))))))))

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

(deftest loading-panel-delivers-setup-ref-for-explicit-authenticated-resume-without-redispatch
  (let [setup-sock-ref (atom nil)
        round (atom 0)
        disc-started-1 (CountDownLatch. 1)
        allow-report-1 (promise)
        report-1-result (promise)
        allow-report-2 (promise)
        report-2-result (promise)]
    (with-picker-stack
      {:on-discover (fn [{:keys [account-id setup out]}]
                      (let [n (swap! round inc)]
                        (write-mcp-ok! out)
                        (when (= 1 n)
                          (.countDown disc-started-1))
                        (future
                          (if (= 1 n)
                            (await-report-gate!
                             allow-report-1
                             report-1-result
                             #(send-uds-line!
                               @setup-sock-ref
                               (report-frame "casey" account-id setup
                                             [{"providerId" google-id-family "summary" "Family" "accessRole" "owner"}])))
                            (await-report-gate!
                             allow-report-2
                             report-2-result
                             #(send-uds-line!
                               @setup-sock-ref
                               (report-frame "casey" account-id setup
                                             [{"providerId" google-id-family "summary" "Family" "accessRole" "reader"}])))))))}
      (fn [{:keys [base store ui-sock setup-sock swamp audits err-log]}]
        (reset! setup-sock-ref setup-sock)
        (try
          (testing "GET shell has explicit empty payload, no polling, and fetch-error fallback"
            (let [get-r (http-req base :get "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=live"
                                  :headers casey-login)
                  decoded-get (or (html-unescape (:body get-r)) "")
                  empty-payload-wired? (str/includes? decoded-get "payload: {}, retryMaxCount: 0")
                  retry-button-present? (str/includes? decoded-get "Retry discovery")
                  fetch-error-wired? (str/includes? decoded-get "data-on:datastar-fetch__document")
                  no-infinite-retry? (not (str/includes? decoded-get "retryMaxCount: Infinity"))]
              (is (= 200 (:status get-r)))
              (is empty-payload-wired? "GET shell wires explicit empty payload without polling")
              (is retry-button-present? "GET shell renders Retry discovery action")
              (is fetch-error-wired? "GET shell wires document fetch-error fallback")
              (is no-infinite-retry? "GET shell forbids infinite retry polling")))

          (testing "initial SSE delivers setup ref + explicit resume button before report; resume while open does not redispatch"
            (let [{:keys [head first-event]}
                  (open-and-read-first-sse-event!
                   ui-sock
                   "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=live"
                   (assoc casey-datastar "Content-Type" "application/json")
                   "{}")
                  events (parse-sse-events first-event)
                  els (sse-elements events)
                  loading-html (first els)
                  delivered-stp (second (re-find #"data-setup=\"(stp_[a-z2-7]{20,32})\"" (or loading-html "")))
                  ok-head? (str/starts-with? (or head "") "HTTP/1.1 200 OK")
                  no-initial-signals? (empty? (sse-signals events))
                  delivered-stp-present? (some? delivered-stp)]
              (is ok-head? "initial SSE returned HTTP 200")
              (is no-initial-signals? "no datastar-patch-signals before report")
              (is delivered-stp-present? "setup ref delivered directly in initial SSE loading panel before report")
              (is (.await disc-started-1 5 TimeUnit/SECONDS) "async Swamp discovery call started once")
              (when delivered-stp
                (let [decoded-loading (or (html-unescape loading-html) "")
                      initial-resume-wired? (str/includes?
                                             decoded-loading
                                             (str "{payload: {setup: '" delivered-stp "'}, retryMaxCount: 0}"))
                      initial-resume-label? (str/includes? decoded-loading "Resume loading")]
                  (is initial-resume-wired?
                      "loading panel wires explicit authenticated resume on the delivered setup ref without polling")
                  (is initial-resume-label?
                      "initial loading panel renders Resume loading action")
                  (is (= 1 (count @(:calls swamp)))))

                (testing "resume enforces auth, CSRF, member, and link boundaries without redispatching Swamp"
                  (is (= 403 (:status (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                                :headers {"Content-Type" "application/json"}
                                                :body (json/generate-string {"setup" delivered-stp})))))
                  (is (= 403 (:status (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                                :headers (assoc casey-login "Content-Type" "application/json")
                                                :body (json/generate-string {"setup" delivered-stp})))))
                  (is (= 404 (:status (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                                :headers (assoc viki-datastar "Content-Type" "application/json")
                                                :body (json/generate-string {"setup" delivered-stp})))))
                  (is (= 404 (:status (http-req base :post "/accounts/google/acct_caseysharedaaaaaaaaaaaaaaa/calendar"
                                                :headers (assoc casey-datastar "Content-Type" "application/json")
                                                :body (json/generate-string {"setup" delivered-stp})))))
                  (is (= 1 (count @(:calls swamp))) "rejected resumes never redispatch Swamp"))

                (let [resumed-resp (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar?return=live"
                                             :headers (assoc casey-datastar "Content-Type" "application/json")
                                             :body (json/generate-string {"setup" delivered-stp})
                                             :as :stream)]
                  (with-open [r (BufferedReader. (InputStreamReader. ^InputStream (:body resumed-resp) StandardCharsets/UTF_8))]
                    (let [loading-event (with-timeout 5000 #(read-sse-event r))
                          loading-event-received? (string? loading-event)
                          loading-events (when loading-event-received? (parse-sse-events loading-event))
                          no-resumed-signals? (empty? (sse-signals loading-events))
                          resumed-loading-html (first (sse-elements loading-events))
                          resumed-stp (second (re-find #"data-setup=\"(stp_[a-z2-7]{20,32})\"" (or resumed-loading-html "")))
                          decoded-resumed-loading (or (html-unescape resumed-loading-html) "")
                          resumed-stp-matches? (boolean (and delivered-stp (= delivered-stp resumed-stp)))
                          resumed-wiring-present? (str/includes?
                                                   decoded-resumed-loading
                                                   (str "{payload: {setup: '" delivered-stp "'}, retryMaxCount: 0}"))
                          resumed-label-present? (str/includes? (or resumed-loading-html "") "Resume loading")]
                      (is (= 200 (:status resumed-resp)))
                      (assert-no-store-and-unframed! resumed-resp "resumed SSE while open")
                      (is loading-event-received?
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
                      (when (and loading-event-received? resumed-stp-matches?)
                        (deliver allow-report-1 :release)
                        (let [report-1-status (deref report-1-result report-gate-timeout-ms :timeout)]
                          (is (= :sent report-1-status)
                              "held Swamp report sent after explicit release before gate timeout")
                          (when (= :sent report-1-status)
                            (let [tail-body (with-timeout 5000 #(read-remaining-sse r))
                                  tail-received? (string? tail-body)
                                  tail-events (when tail-received? (parse-sse-events tail-body))
                                  res-sigs (sse-signals tail-events)
                                  form-html (last (sse-elements tail-events))
                                  hiddens (hidden-inputs form-html)
                                  cal-id (get-in (first res-sigs) ["candidates" 0 "calendarId"])
                                  form-setup-matches? (boolean (and delivered-stp (= delivered-stp (get hiddens "setup"))))]
                              (is tail-received?
                                  "resumed SSE delivers terminal report and closes after release")
                              (is (= 1 (count @(:calls swamp)))
                                  "resume reuses same setup with one total Swamp dispatch")
                              (is (= 1 (count res-sigs)))
                              (is (= "reported" (get (first res-sigs) "state")))
                              (is form-setup-matches?
                                  "reported picker form carries the same browser-delivered setup ref")
                              (let [save-resp (http-req base :post picker/action-path
                                                        :headers (assoc casey-datastar "Content-Type" "application/json")
                                                        :body (json/generate-string
                                                               {"accountId"  "acct_caseypersonalaaaaaaaaaaaaa"
                                                                "setup"      (get hiddens "setup")
                                                                "revision"   (get hiddens "revision")
                                                                "selections" [{"calendarId" cal-id "access" "read"}]}))
                                    acct (store/read store #(connections/account % "casey" "acct_caseypersonalaaaaaaaaaaaaa"))
                                    saved-empty-payload? (str/includes?
                                                          (or (html-unescape (:body save-resp)) "")
                                                          "payload: {}, retryMaxCount: 0")]
                                (is (= "saved" (extract-outcome (:body save-resp))))
                                (is saved-empty-payload?
                                    "saved panel refresh also uses explicit empty payload")
                                (is (= [{:calendar-id cal-id :name "Family" :access "read" :access-role "owner"}]
                                       (:selections acct))))
                              (assert-no-leaks! [first-event loading-event tail-body (pr-str @audits) (str err-log)] [])))))))))))

          (testing "resume after Swamp already reported while disconnected returns terminal state with zero redispatch"
            (let [{:keys [first-event]}
                  (open-and-read-first-sse-event!
                   ui-sock
                   "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                   (assoc casey-datastar "Content-Type" "application/json")
                   "{}")
                  loading-html (first (sse-elements (parse-sse-events first-event)))
                  delivered-stp (second (re-find #"data-setup=\"(stp_[a-z2-7]{20,32})\"" (or loading-html "")))
                  delivered-stp-present? (some? delivered-stp)]
              (is delivered-stp-present? "second initial SSE delivers setup ref before report")
              (when delivered-stp
                (deliver allow-report-2 :release)
                (let [report-2-status (deref report-2-result report-gate-timeout-ms :timeout)]
                  (is (= :sent report-2-status)
                      "second held Swamp report sent after explicit release before gate timeout")
                  (when (= :sent report-2-status)
                    (let [calls-before (count @(:calls swamp))
                          resumed (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                            :headers (assoc casey-datastar "Content-Type" "application/json")
                                            :body (json/generate-string {"setup" delivered-stp}))
                          res-events (parse-sse-events (:body resumed))
                          res-sigs (sse-signals res-events)]
                      (is (= 200 (:status resumed)))
                      (is (= calls-before (count @(:calls swamp))) "post-report resume never redispatches Swamp")
                      (is (= 1 (count res-sigs)))
                      (is (= "reported" (get (first res-sigs) "state")))
                      (is (= "reader" (get-in (first res-sigs) ["candidates" 0 "accessRole"])))))))))
          (finally
            (deliver allow-report-1 :abort)
            (deliver allow-report-2 :abort)))))))

(deftest large-calendar-list-refresh-uses-explicit-empty-payload-without-candidate-roundtrip
  (let [setup-sock-ref (atom nil)
        name-pad (apply str (repeat 650 "x"))
        large-calendars (mapv (fn [i]
                                {"providerId" (format "c_bulk-%03d@group.calendar.example.test" i)
                                 "summary"    (format "Bulk Calendar %03d %s" i name-pad)
                                 "accessRole" "reader"})
                              (range 420))]
    (with-picker-stack
      {:on-discover (fn [{:keys [account-id setup out]}]
                      (write-mcp-ok! out)
                      (future
                        (send-uds-line!
                         @setup-sock-ref
                         (report-frame "casey" account-id setup large-calendars))))}
      (fn [{:keys [base setup-sock swamp]}]
        (reset! setup-sock-ref setup-sock)
        (let [resp1 (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                              :headers casey-datastar :body "{}")
              events1 (parse-sse-events (:body resp1))
              sig1 (first (sse-signals events1))
              sig1-json (json/generate-string sig1)
              sig1-bytes (alength (.getBytes sig1-json StandardCharsets/UTF_8))
              form-html (last (sse-elements events1))]
          (is (= 200 (:status resp1)))
          (is (= 420 (count (get sig1 "candidates"))))
          (is (> sig1-bytes 262144) "valid candidate list exceeds 256 KiB server body limit")

          (testing "posting full public signals back (>256 KiB) is rejected by server body bound"
            (let [oversized (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                      :headers (assoc casey-datastar "Content-Type" "application/json")
                                      :body sig1-json)]
              (is (= 400 (:status oversized)))))

          (testing "refresh button specifies explicit empty payload so browser sends {} with no candidate roundtrip"
            (let [expected-expr "@post('/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar', {payload: {}, retryMaxCount: 0})"
                  decoded-form (html-unescape form-html)]
              (is (str/includes? decoded-form expected-expr)
                  "Refresh calendars uses explicit payload: {} to prevent Datastar from serializing public candidates")
              (let [refresh-resp (http-req base :post "/accounts/google/acct_caseypersonalaaaaaaaaaaaaa/calendar"
                                           :headers (assoc casey-datastar "Content-Type" "application/json")
                                           :body "{}")
                    refresh-sig (first (sse-signals (parse-sse-events (:body refresh-resp))))]
                (is (= 200 (:status refresh-resp)))
                (is (= "reported" (get refresh-sig "state")))
                (is (= 420 (count (get refresh-sig "candidates"))))
                (is (= 2 (count @(:calls swamp))) "bounded {} refresh starts a fresh discovery")))))))))
