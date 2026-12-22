(ns ts-broker.discovery-test
  (:require
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is use-fixtures]]
   [ts-broker.contract-world :as world]
   [ts-broker.discovery :as discovery]
   [ts-broker.domain :as domain]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io ByteArrayOutputStream InputStream OutputStream StringWriter]
   [java.net InetAddress ServerSocket Socket]
   [java.nio.charset StandardCharsets]
   [java.time Duration Instant]
   [java.util.concurrent CountDownLatch Executors TimeUnit]))

(def ^:private overlay (world/fixture "transport-world"))

(def ^:private transport-world (assoc world/world :calendars (:calendars overlay)))

(def ^:private definitions
  (set (map (juxt :id :name :member) (:definitions world/world))))

(def ^:private synthetic-token "SYNTHETIC_SETUP_TOKEN_9f8e7d6c")
(def ^:private rotated-token "SYNTHETIC_ROTATED_TOKEN_1a2b3c4d")
(def ^:private rpc-error-sentinel "RPC_ERROR_SENTINEL_x7y8z9")
(def ^:private run-id-sentinel "run_SENTINEL_abc123")
(def ^:private body-sentinel "RAW_BODY_SENTINEL_q1w2e3")

(def ^:private casey-acct "acct_caseypersonalaaaaaaaaaaaaa")
(def ^:private casey-shared "acct_caseysharedaaaaaaaaaaaaaaa")
(def ^:private viki-acct "acct_vikisharedaaaaaaaaaaaaaaaa")

(def ^:dynamic *dir* nil)
(def ^:dynamic *store* nil)
(def ^:dynamic *log* nil)
(def ^:dynamic *token-file* nil)

(defn- with-world [f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-discovery"})
        db (str (fs/path dir "broker.db"))
        token-file (str (fs/path dir "swamp-setup-token"))
        st (store/start! db {:audit-out (fn [_])})
        log (StringWriter.)
        err *err*]
    (spit token-file (str synthetic-token "\n"))
    (world/seed! db transport-world)
    (alter-var-root #'*err* (constantly log))
    (try
      (binding [*dir* dir *store* st *log* log *token-file* token-file]
        (f))
      (finally
        (alter-var-root #'*err* (constantly err))
        (store/stop! st)
        (fs/delete-tree dir)))))

(use-fixtures :each with-world)

;; Loopback HTTP/1.1 fixture server

(defn- read-until-crlf-crlf [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop [state 0]
      (let [b (.read in)]
        (when-not (neg? b)
          (.write out b)
          (let [next-state (case [state b]
                             [0 13] 1
                             [1 10] 2
                             [2 13] 3
                             [3 10] 4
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

(defn- read-http-request [^Socket sock]
  (let [in (.getInputStream sock)]
    (when-let [head (read-until-crlf-crlf in)]
      (let [[request-line & header-lines] (remove empty? (str/split head #"\r\n"))
            [method path version] (str/split request-line #" " 3)
            raw-headers (mapv #(let [[k v] (str/split % #":\s*" 2)] [k (or v "")]) header-lines)
            headers (into {} (map (fn [[k v]] [(str/lower-case k) v])) raw-headers)
            len (or (some-> (headers "content-length") parse-long) 0)
            body-bytes (if (pos? len) (read-exact in len) (byte-array 0))
            body-str (when body-bytes (String. ^bytes body-bytes StandardCharsets/UTF_8))
            parsed (try (json/parse-string body-str) (catch Exception _ nil))]
        {:method      method
         :path        path
         :version     version
         :raw-headers raw-headers
         :headers     headers
         :body        body-str
         :json        parsed}))))

(defn- write-http!
  ([^OutputStream out status content-type body]
   (write-http! out status content-type body {}))
  ([^OutputStream out status content-type body extra-headers]
   (let [^bytes bs (if (bytes? body) body (.getBytes (str body) StandardCharsets/UTF_8))
         headers (cond-> (merge {"Content-Length" (str (alength bs))
                                 "Connection"     "close"}
                                extra-headers)
                   content-type (assoc "Content-Type" content-type))
         head (str "HTTP/1.1 " status " Status\r\n"
                   (apply str (for [[k v] headers] (str k ": " v "\r\n")))
                   "\r\n")]
     (.write out (.getBytes head StandardCharsets/ISO_8859_1))
     (.write out bs)
     (.flush out))))

(defn- json-ok-body
  ([] (json-ok-body run-id-sentinel))
  ([run-id]
   (json/generate-string {"jsonrpc" "2.0"
                          "id"      1
                          "result"  {"structuredContent" {"runId" run-id}
                                     "content"           [{"type" "text" "text" body-sentinel}]}})))

(defn- sse-ok-body
  ([] (sse-ok-body run-id-sentinel))
  ([run-id]
   (str "event: message\ndata: " (json-ok-body run-id) "\n\n")))

(defn- start-server!
  "Starts a loopback HTTP/1.1 fixture server on 127.0.0.1 with an
  ephemeral port. `handler` receives `[req out sock]`. Tracks recorded
  requests and per-account concurrency."
  [handler]
  (let [ss (ServerSocket. 0 64 (InetAddress/getByName "127.0.0.1"))
        port (.getLocalPort ss)
        pool (Executors/newCachedThreadPool)
        stopped (atom false)
        accepts (atom 0)
        requests (atom [])
        in-flight (atom {})
        max-in-flight (atom {})
        sockets (atom #{})
        handle-one (fn [^Socket sock]
                     (swap! sockets conj sock)
                     (try
                       (with-open [sock sock]
                         (when-let [req (read-http-request sock)]
                           (let [acct (get-in (:json req) ["params" "arguments" "inputs" "accountId"])]
                             (swap! requests conj req)
                             (when acct
                               (let [cur (get (swap! in-flight update acct (fnil inc 0)) acct)]
                                 (swap! max-in-flight update acct #(max (or % 0) cur))))
                             (try
                               (handler req (.getOutputStream sock) sock)
                               (finally
                                 (when acct
                                   (swap! in-flight update acct dec)))))))
                       (catch Exception _ nil)
                       (finally
                         (swap! sockets disj sock))))]
    (doto (Thread.
           (fn []
             (while (not @stopped)
               (when-let [sock (try (.accept ss) (catch Exception _ nil))]
                 (swap! accepts inc)
                 (try
                   (.execute pool ^Runnable #(handle-one sock))
                   (catch Exception _
                     (try (.close sock) (catch Exception _ nil)))))))
           "discovery-test-server")
      (.setDaemon true)
      (.start))
    {:url           (str "http://127.0.0.1:" port)
     :port          port
     :accepts       accepts
     :requests      requests
     :in-flight     in-flight
     :max-in-flight max-in-flight
     :stop!         (fn []
                      (reset! stopped true)
                      (try (.close ss) (catch Exception _ nil))
                      (doseq [^Socket s @sockets]
                        (try (.close s) (catch Exception _ nil)))
                      (.shutdownNow pool)
                      nil)}))

(defn- await-requests [server n]
  (loop [tries 300]
    (if (or (>= (count @(:requests server)) n) (zero? tries))
      @(:requests server)
      (do (Thread/sleep 10)
          (recur (dec tries))))))

(defn- await-idle [starter]
  (loop [tries 300]
    (if (or (empty? (:links @(:state starter))) (zero? tries))
      (empty? (:links @(:state starter)))
      (do (Thread/sleep 10)
          (recur (dec tries))))))

(defn- subscription [reg member stp]
  (let [p (promise)]
    (setup/subscribe! reg member stp #(deliver p %))
    p))

(defn- with-starter
  ([server f] (with-starter server {} {} f))
  ([server reg-opts starter-opts f]
   (let [reg (setup/registry *store* (or (:definitions reg-opts) definitions) (dissoc reg-opts :definitions))
         s (discovery/starter reg (merge {:swamp-url  (:url server)
                                          :token-file *token-file*
                                          :timeout    (Duration/ofSeconds 2)}
                                         starter-opts))]
     (try
       (f reg s)
       (finally
         (discovery/stop! s)
         (setup/stop! reg))))))

;; Configuration validation

(deftest starter-rejects-non-loopback-and-invalid-options
  (let [reg (setup/registry *store* definitions {})]
    (try
      (doseq [bad-url ["https://127.0.0.1:9090"
                       "http://localhost:9090"
                       "http://[::1]:9090"
                       "http://10.0.0.1:9090"
                       "http://example.test:9090"
                       "http://127.0.0.1"
                       "http://127.0.0.1:0"
                       "http://127.0.0.1:9090/mcp"
                       "http://127.0.0.1:9090/other"
                       "http://127.0.0.1:9090?a=1"
                       "http://user@127.0.0.1:9090"
                       "http://127.0.0.1:9090#frag"
                       "not a url"
                       nil]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid discovery starter options"
                              (discovery/starter reg {:swamp-url bad-url :token-file *token-file*}))
            (str "rejected url: " (pr-str bad-url))))
      (doseq [bad-opts [{:swamp-url "http://127.0.0.1:9090" :token-file ""}
                        {:swamp-url "http://127.0.0.1:9090" :token-file "   "}
                        {:swamp-url "http://127.0.0.1:9090" :token-file nil}
                        {:swamp-url "http://127.0.0.1:9090" :token-file *token-file* :timeout Duration/ZERO}
                        {:swamp-url "http://127.0.0.1:9090" :token-file *token-file* :timeout (Duration/ofMillis -1)}
                        {:swamp-url "http://127.0.0.1:9090" :token-file *token-file* :max-response-bytes 0}]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid discovery starter options"
                              (discovery/starter reg bad-opts))
            (str "rejected opts: " (pr-str bad-opts))))
      (let [s1 (discovery/starter reg {:swamp-url "http://127.0.0.1:9090" :token-file *token-file*})
            s2 (discovery/starter reg {:swamp-url "http://127.0.0.1:9090/" :token-file *token-file*})]
        (try
          (is (= "http://127.0.0.1:9090/mcp" (str (:endpoint s1))))
          (is (= "http://127.0.0.1:9090/mcp" (str (:endpoint s2))))
          (finally
            (discovery/stop! s1)
            (discovery/stop! s2))))
      (finally
        (setup/stop! reg)))))

;; Happy paths: JSON, SSE, HTTP/1.1 wire invariants, exact reviewed definition

(deftest starts-discovery-over-http11-post-mcp-with-exact-reviewed-definitions
  (let [srv (start-server! (fn [req out _]
                             (let [behavior (get-in (:json req) ["params" "arguments" "behavior"])]
                               (if (= "google-calendar-casey" behavior)
                                 (write-http! out 200 "application/json; charset=utf-8" (json-ok-body))
                                 (write-http! out 200 "text/event-stream; charset=utf-8" (sse-ok-body))))))]
    (try
      (with-starter srv
        (fn [reg s]
          (let [c-open (discovery/start! s "casey" casey-acct)
                v-open (discovery/start! s "viki" viki-acct)]
            (is (= {:id "11111111-2222-4333-8444-555555555555" :name "google-calendar-casey"}
                   (:definition c-open)))
            (is (= {:id "66666666-7777-4888-8999-aaaaaaaaaaaa" :name "google-calendar-viki"}
                   (:definition v-open)))
            (is (true? (await-idle s)))
            (let [reqs (await-requests srv 2)
                  by-behavior (into {} (map (juxt #(get-in (:json %) ["params" "arguments" "behavior"]) identity)) reqs)]
              (is (= 2 (count reqs)) "one stateless POST /mcp per start, no initialize")
              (doseq [req reqs]
                (is (= ["POST" "/mcp" "HTTP/1.1"] [(:method req) (:path req) (:version req)]))
                (is (= (str "Bearer " synthetic-token) (get-in req [:headers "authorization"])))
                (is (= "application/json" (get-in req [:headers "content-type"])))
                (is (= "application/json, text/event-stream" (get-in req [:headers "accept"])))
                (is (not (contains? (:headers req) "upgrade")) "never offers h2c upgrade")
                (is (not (contains? (:headers req) "http2-settings")) "never sends HTTP2-Settings"))
              (is (= {"jsonrpc" "2.0"
                      "id"      1
                      "method"  "tools/call"
                      "params"  {"name"      "behavior_run"
                                 "arguments" {"behavior" "google-calendar-casey"
                                              "method"   "discover"
                                              "inputs"   {"accountId" casey-acct
                                                          "setup"     (:setup c-open)}}}}
                     (:json (by-behavior "google-calendar-casey"))))
              (is (= {"jsonrpc" "2.0"
                      "id"      1
                      "method"  "tools/call"
                      "params"  {"name"      "behavior_run"
                                 "arguments" {"behavior" "google-calendar-viki"
                                              "method"   "discover"
                                              "inputs"   {"accountId" viki-acct
                                                          "setup"     (:setup v-open)}}}}
                     (:json (by-behavior "google-calendar-viki")))))
            (is (= {:state "open"} (setup/session reg "casey" (:setup c-open))))
            (is (= {:state "open"} (setup/session reg "viki" (:setup v-open))))
            (let [ended (subscription reg "casey" (:setup c-open))
                  report (json/generate-string
                          {"v" 1 "op" "report"
                           "definition" {"id" "11111111-2222-4333-8444-555555555555" "name" "google-calendar-casey"}
                           "member" "casey" "accountId" casey-acct "setup" (:setup c-open)
                           "complete" true
                           "calendars" [{"providerId" "c_choir@group.calendar.example.test"
                                         "summary" "Choir" "accessRole" "reader"}]})]
              (is (= {"v" 1 "ok" true "state" "reported" "count" 1}
                     (setup/report! reg (.getBytes report StandardCharsets/UTF_8))))
              (is (= "reported" (:state (deref ended 1000 ::waiting))))))))
      (finally
        ((:stop! srv))))))

(deftest sse-stream-variants-accept-valid-events-and-refuse-malformed-streams
  (let [payloads (atom [(str ": keep-alive\r\n\r\n"
                             "event: ping\r\ndata: ignored\r\n\r\n"
                             "data: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\",\"params\":{}}\r\n\r\n"
                             "data:{\"jsonrpc\":\"2.0\",\"id\":1,\r\n"
                             "data: \"result\":{\"isError\":false,\"structuredContent\":{\"runId\":\"run-sse-1\"}}}\r\n\r\n")
                        (str "event: message\ndata: " (json-ok-body) "\n")
                        (str "event: other\ndata: " (json-ok-body) "\n\n")
                        (str "data: " (json-ok-body "run-a") "\n\ndata: " (json-ok-body "run-b") "\n\n")
                        "event: message\ndata: {not-json}\n\n"
                        "event: message\ndata: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"structuredContent\":{\"runId\":\"a\"}},\"result\":{\"structuredContent\":{\"runId\":\"b\"}}}\n\n"])
        srv (start-server! (fn [_ out _]
                             (let [body (first @payloads)]
                               (swap! payloads subvec 1)
                               (write-http! out 200 "text/event-stream" body))))]
    (try
      (with-starter srv
        (fn [reg s]
          (let [{stp :setup} (discovery/start! s "casey" casey-acct)]
            (is (true? (await-idle s)))
            (is (= {:state "open"} (setup/session reg "casey" stp)) "valid multi-event CRLF SSE succeeds"))
          (dotimes [i 5]
            (let [{stp :setup} (discovery/start! s "casey" casey-acct)
                  ended (subscription reg "casey" stp)]
              (is (= {:state "failed" :failure "start_refused"} (deref ended 2000 ::waiting))
                  (str "bad SSE variant " i " refused"))))))
      (finally
        ((:stop! srv))))))

;; Total deadline including stalled headers, stalled body and slow-drip body

(deftest total-deadline-covers-stalled-headers-stalled-body-and-slow-drip-body
  (let [mode (atom :stalled-body)
        srv (start-server! (fn [_ out _]
                             (case @mode
                               :stalled-headers
                               (Thread/sleep 3000)

                               :stalled-body
                               (do (.write out (.getBytes "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 100\r\n\r\n{\"jso"
                                                          StandardCharsets/ISO_8859_1))
                                   (.flush out)
                                   (Thread/sleep 3000))

                               :slow-drip
                               (do (.write out (.getBytes "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 40\r\n\r\n"
                                                          StandardCharsets/ISO_8859_1))
                                   (.flush out)
                                   (dotimes [_ 40]
                                     (Thread/sleep 35)
                                     (.write out (int \a))
                                     (.flush out))))))]
    (try
      (with-starter srv {} {:timeout (Duration/ofMillis 250)}
        (fn [reg s]
          (doseq [m [:stalled-headers :stalled-body :slow-drip]]
            (reset! mode m)
            (let [t0 (System/nanoTime)
                  {stp :setup} (discovery/start! s "casey" casey-acct)
                  return-ms (quot (- (System/nanoTime) t0) 1000000)
                  ended (subscription reg "casey" stp)
                  outcome (deref ended 2000 ::waiting)
                  total-ms (quot (- (System/nanoTime) t0) 1000000)]
              (is (< return-ms 150) (str m ": start! returns immediately"))
              (is (= {:state "failed" :failure "swamp_unavailable"} outcome) (str m ": fails with swamp_unavailable"))
              (is (< total-ms 1000) (str m ": timed out near 250ms deadline, not server sleep"))))))
      (finally
        ((:stop! srv))))))

(deftest connection-refused-and-mid-response-reset-fail-once-without-retries
  (let [closed-port (with-open [ss (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
                      (.getLocalPort ss))
        reg (setup/registry *store* definitions {})
        down (discovery/starter reg {:swamp-url  (str "http://127.0.0.1:" closed-port)
                                     :token-file *token-file*
                                     :timeout    (Duration/ofSeconds 2)})]
    (try
      (let [{stp :setup} (discovery/start! down "casey" casey-acct)
            ended (subscription reg "casey" stp)]
        (is (= {:state "failed" :failure "swamp_unavailable"} (deref ended 2000 ::waiting))))
      (finally
        (discovery/stop! down)
        (setup/stop! reg))))
  (let [srv (start-server! (fn [_ _ _] nil))]
    (try
      (with-starter srv
        (fn [reg s]
          (let [{stp :setup} (discovery/start! s "casey" casey-acct)
                ended (subscription reg "casey" stp)]
            (is (= {:state "failed" :failure "swamp_unavailable"} (deref ended 2000 ::waiting)))
            (is (true? (await-idle s)))
            (is (= 1 @(:accepts srv)) "no retry after connection close"))))
      (finally
        ((:stop! srv))))))

;; Refusals: redirects, HTTP status errors, RPC errors, isError, malformed and oversized replies

(deftest refuses-redirects-http-errors-rpc-errors-and-bad-replies-without-retries
  (let [responses (atom [[:redirect]
                         [:status-stalled 500]
                         [:status 400 "application/json" (json-ok-body)]
                         [:status 401 "application/json" "{\"error\":\"unauthorized\"}"]
                         [:status 403 "application/json" "{\"error\":\"forbidden\"}"]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                 "error"   {"code" -32603 "message" rpc-error-sentinel}})]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                 "result"  {"isError" true
                                                            "content" [{"type" "text" "text" rpc-error-sentinel}]}})]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                 "result"  {"isError" "true"
                                                            "structuredContent" {"runId" "run-str-err"}}})]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                 "result"  {"structuredContent" {}}})]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                 "result"  {"structuredContent" {"runId" "  "}}})]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                 "result"  {"structuredContent" {"runId" 12345}}})]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "2.0" "id" 2
                                                 "result"  {"structuredContent" {"runId" "run-wrong-id"}}})]
                         [:status 200 "application/json"
                          (json/generate-string {"jsonrpc" "1.0" "id" 1
                                                 "result"  {"structuredContent" {"runId" "run-bad-ver"}}})]
                         [:status 200 "application/json" "not json"]
                         [:status 200 "text/plain" (json-ok-body)]
                         [:status 200 "application/json" (byte-array [(unchecked-byte 0xff) (unchecked-byte 0xfe)])]
                         [:status 200 "application/json" (str "{\"pad\":\"" (apply str (repeat 2048 "x")) "\"}")]])
        srv (start-server! (fn [_ out _]
                             (let [[kind a b c] (first @responses)]
                               (swap! responses subvec 1)
                               (case kind
                                 :redirect
                                 (write-http! out 302 "text/plain" "" {"Location" "/mcp"})

                                 :status-stalled
                                 (do (.write out (.getBytes (str "HTTP/1.1 " a " Error\r\nContent-Type: text/plain\r\nContent-Length: 500\r\n\r\nerr")
                                                            StandardCharsets/ISO_8859_1))
                                     (.flush out)
                                     (Thread/sleep 2000))

                                 :status
                                 (write-http! out a b c)))))]
    (try
      (with-starter srv {} {:timeout (Duration/ofSeconds 2) :max-response-bytes 1024}
        (fn [reg s]
          (let [total (count @responses)]
            (dotimes [i total]
              (let [t0 (System/nanoTime)
                    {stp :setup} (discovery/start! s "casey" casey-acct)
                    ended (subscription reg "casey" stp)
                    outcome (deref ended 2000 ::waiting)
                    ms (quot (- (System/nanoTime) t0) 1000000)]
                (is (= {:state "failed" :failure "start_refused"} outcome) (str "case " i))
                (when (= 1 i)
                  (is (< ms 500) "non-200 status does not wait for stalled error body"))))
            (is (true? (await-idle s)))
            (is (= total @(:accepts srv)) "exact 1 request per case, no redirect follow and no retry"))))
      (finally
        ((:stop! srv))))))

;; Credential file handling and rotation

(deftest token-file-rotation-and-invalid-token-files
  (let [srv (start-server! (fn [_ out _]
                             (write-http! out 200 "application/json" (json-ok-body))))]
    (try
      (with-starter srv
        (fn [reg s]
          (discovery/start! s "casey" casey-acct)
          (is (true? (await-idle s)))
          (spit *token-file* (str rotated-token "\r\n"))
          (discovery/start! s "casey" casey-acct)
          (is (true? (await-idle s)))
          (is (= [(str "Bearer " synthetic-token) (str "Bearer " rotated-token)]
                 (mapv #(get-in % [:headers "authorization"]) @(:requests srv)))
              "reads rotated token from disk on each start")
          (doseq [[label setup-fn] [["blank" #(spit *token-file* "  \n")]
                                    ["newline-inside" #(spit *token-file* "tok1\ntok2\n")]
                                    ["space-inside" #(spit *token-file* "bad token\n")]
                                    ["oversized" #(spit *token-file* (apply str (repeat 9000 "a")))]
                                    ["missing" #(fs/delete-if-exists *token-file*)]]]
            (setup-fn)
            (let [{stp :setup} (discovery/start! s "casey" casey-acct)
                  ended (subscription reg "casey" stp)]
              (is (= {:state "failed" :failure "swamp_unavailable"} (deref ended 2000 ::waiting)) label)))
          (is (= 2 (count @(:requests srv))) "invalid or missing token files send no HTTP request")))
      (with-starter srv {} {:token-file (str *dir*)}
        (fn [reg s]
          (let [{stp :setup} (discovery/start! s "casey" casey-acct)
                ended (subscription reg "casey" stp)]
            (is (= {:state "failed" :failure "swamp_unavailable"} (deref ended 2000 ::waiting)) "directory token path")
            (is (= 2 (count @(:requests srv))) "directory token path sends no HTTP request"))))
      (finally
        ((:stop! srv))))))

;; Reviewed definition binding and link authorization

(deftest rejects-foreign-links-missing-or-ambiguous-definitions-and-full-registry
  (let [srv (start-server! (fn [_ out _]
                             (write-http! out 200 "application/json" (json-ok-body))))]
    (try
      (with-starter srv
        (fn [reg s]
          (let [{casey-stp :setup} (discovery/start! s "casey" casey-acct)]
            (is (true? (await-idle s)))
            (is (= {:error "not_found"} (discovery/start! s "viki" casey-acct)))
            (is (= {:error "not_found"} (discovery/start! s "casey" "acct_missingaaaaaaaaaaaaaaaaa")))
            (is (= {:error "not_found"} (discovery/start! s nil casey-acct)))
            (is (= {:state "open"} (setup/session reg "casey" casey-stp)) "foreign refusal leaves open session untouched")
            (is (= 1 (count @(:requests srv)))))))
      (with-starter srv {:definitions #{}} {}
        (fn [_ s]
          (is (= {:error "not_found"} (discovery/start! s "viki" casey-acct)))
          (is (= {:error "definition"} (discovery/start! s "casey" casey-acct)))
          (is (= 1 (count @(:requests srv))) "missing definition sends no HTTP request")))
      (let [ambiguous (conj definitions ["22222222-3333-4444-8555-666666666666" "google-calendar-casey-extra" "casey"])]
        (with-starter srv {:definitions ambiguous} {}
          (fn [_ s]
            (is (= {:error "not_found"} (discovery/start! s "viki" casey-acct)))
            (is (= {:error "definition"} (discovery/start! s "casey" casey-acct)))
            (is (= 1 (count @(:requests srv))) "ambiguous definition sends no HTTP request"))))
      (with-starter srv {:max-sessions 1} {}
        (fn [_ s]
          (is (some? (:setup (discovery/start! s "casey" casey-acct))))
          (is (true? (await-idle s)))
          (is (= {:error "busy"} (discovery/start! s "viki" viki-acct)))
          (is (= 2 (count @(:requests srv))) "busy registry sends no HTTP request")))
      (finally
        ((:stop! srv))))))

;; At most one start in flight per link and safe supersession

(deftest duplicate-open-supersedes-coalesces-and-never-overlaps-per-link
  (let [first-arrived (CountDownLatch. 1)
        release-first (CountDownLatch. 1)
        second-arrived (CountDownLatch. 1)
        seen-setups (atom [])
        srv (start-server! (fn [req out _]
                             (let [stp (get-in (:json req) ["params" "arguments" "inputs" "setup"])
                                   n (count (swap! seen-setups conj stp))]
                               (if (= 1 n)
                                 (do (.countDown first-arrived)
                                     (.await release-first 2 TimeUnit/SECONDS)
                                     (write-http! out 500 "text/plain" "late-error"))
                                 (do (write-http! out 200 "application/json" (json-ok-body))
                                     (.countDown second-arrived))))))]
    (try
      (with-starter srv {} {:timeout (Duration/ofSeconds 2)}
        (fn [reg s]
          (let [{stp1 :setup} (discovery/start! s "casey" casey-acct)
                sub1 (subscription reg "casey" stp1)]
            (is (.await first-arrived 2 TimeUnit/SECONDS) "first start reached server")
            (let [t0 (System/nanoTime)
                  {stp2 :setup} (discovery/start! s "casey" casey-acct)
                  sub2 (subscription reg "casey" stp2)
                  {stp3 :setup} (discovery/start! s "casey" casey-acct)
                  open-ms (quot (- (System/nanoTime) t0) 1000000)]
              (is (< open-ms 150) "duplicate start! calls return without waiting on in-flight call")
              (is (= {:state "failed" :failure "superseded"} (deref sub1 1000 ::waiting))
                  "first session superseded immediately")
              (is (= {:state "failed" :failure "superseded"} (deref sub2 1000 ::waiting))
                  "intermediate session superseded immediately")
              (is (= [stp1] @seen-setups) "no second request sent while first is still in flight")
              (.countDown release-first)
              (is (.await second-arrived 2 TimeUnit/SECONDS) "latest session starts once first finishes")
              (is (true? (await-idle s)))
              (is (= {:state "failed" :failure "superseded"} (setup/session reg "casey" stp1))
                  "late failure of first call never overwrites superseded reason")
              (is (= {:state "failed" :failure "superseded"} (setup/session reg "casey" stp2)))
              (is (= {:state "open"} (setup/session reg "casey" stp3)) "latest session stays open")
              (is (= [stp1 stp3] @seen-setups) "coalesced intermediate session never hits Swamp")
              (is (= 1 (get @(:max-in-flight srv) casey-acct))
                  "at most one start in flight per link")))))
      (finally
        (.countDown release-first)
        ((:stop! srv))))))

(deftest stalled-first-start-times-out-then-pending-successor-starts
  (let [first-arrived (CountDownLatch. 1)
        second-arrived (CountDownLatch. 1)
        seen-setups (atom [])
        srv (start-server! (fn [req out _]
                             (let [stp (get-in (:json req) ["params" "arguments" "inputs" "setup"])
                                   n (count (swap! seen-setups conj stp))]
                               (if (= 1 n)
                                 (do (.countDown first-arrived)
                                     (.write out (.getBytes "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 100\r\n\r\n{\"a"
                                                            StandardCharsets/ISO_8859_1))
                                     (.flush out)
                                     (Thread/sleep 2000))
                                 (do (write-http! out 200 "application/json" (json-ok-body))
                                     (.countDown second-arrived))))))]
    (try
      (with-starter srv {} {:timeout (Duration/ofMillis 250)}
        (fn [reg s]
          (let [{stp1 :setup} (discovery/start! s "casey" casey-acct)
                sub1 (subscription reg "casey" stp1)]
            (is (.await first-arrived 2 TimeUnit/SECONDS))
            (let [{stp2 :setup} (discovery/start! s "casey" casey-acct)]
              (is (= {:state "failed" :failure "superseded"} (deref sub1 1000 ::waiting)))
              (is (.await second-arrived 2 TimeUnit/SECONDS))
              (is (true? (await-idle s)))
              (is (= {:state "failed" :failure "superseded"} (setup/session reg "casey" stp1)))
              (is (= {:state "open"} (setup/session reg "casey" stp2)))
              (is (= [stp1 stp2] @seen-setups))))))
      (finally
        ((:stop! srv))))))

(deftest expired-pending-session-skips-mcp-request
  (let [first-arrived (CountDownLatch. 1)
        release-first (CountDownLatch. 1)
        srv (start-server! (fn [_ out _]
                             (.countDown first-arrived)
                             (.await release-first 2 TimeUnit/SECONDS)
                             (write-http! out 200 "application/json" (json-ok-body))))]
    (try
      (let [now (atom (Instant/parse "2026-12-22T10:00:00Z"))]
        (with-starter srv {:clock #(deref now) :ttl (Duration/ofSeconds 2)} {:timeout (Duration/ofSeconds 2)}
          (fn [reg s]
            (discovery/start! s "casey" casey-acct)
            (is (.await first-arrived 2 TimeUnit/SECONDS))
            (let [{stp2 :setup} (discovery/start! s "casey" casey-acct)]
              (reset! now (Instant/parse "2026-12-22T10:00:05Z"))
              (.countDown release-first)
              (is (true? (await-idle s)))
              (is (= {:state "expired"} (setup/session reg "casey" stp2)))
              (is (= 1 (count @(:requests srv))) "expired pending session sends no HTTP request")))))
      (finally
        (.countDown release-first)
        ((:stop! srv))))))

(deftest concurrent-burst-on-one-link-serializes-starts-and-different-links-run-independently
  (let [srv (start-server! (fn [_ out _]
                             (Thread/sleep 60)
                             (write-http! out 200 "application/json" (json-ok-body))))]
    (try
      (with-starter srv
        (fn [reg s]
          (let [go (CountDownLatch. 1)
                opens (doall (repeatedly 6 #(future
                                              (.await go)
                                              (discovery/start! s "casey" casey-acct))))]
            (.countDown go)
            (let [results (mapv deref opens)
                  setups (mapv :setup results)]
              (is (every? some? setups))
              (is (true? (await-idle s)))
              (is (= 1 (get @(:max-in-flight srv) casey-acct))
                  "burst on one link never runs two starts in flight")
              (let [states (mapv #(setup/session reg "casey" %) setups)
                    open-ones (filterv #(= {:state "open"} %) states)
                    superseded-ones (filterv #(= {:state "failed" :failure "superseded"} %) states)]
                (is (= 1 (count open-ones)) "exactly one winning session stays open")
                (is (= 5 (count superseded-ones)) "every earlier session is failed/superseded"))))))
      (finally
        ((:stop! srv)))))
  (let [stall (CountDownLatch. 1)
        slow-srv (start-server! (fn [req out _]
                                  (if (= casey-acct (get-in (:json req) ["params" "arguments" "inputs" "accountId"]))
                                    (do (.countDown stall) (Thread/sleep 3000))
                                    (write-http! out 200 "application/json" (json-ok-body)))))]
    (try
      (with-starter slow-srv {} {:timeout (Duration/ofSeconds 2)}
        (fn [reg2 s2]
          (discovery/start! s2 "casey" casey-acct)
          (is (.await stall 2 TimeUnit/SECONDS))
          (let [t0 (System/nanoTime)
                {shared-stp :setup} (discovery/start! s2 "casey" casey-shared)]
            (loop [tries 200]
              (when (and (pos? tries) (< (count @(:requests slow-srv)) 2))
                (Thread/sleep 10)
                (recur (dec tries))))
            (is (< (quot (- (System/nanoTime) t0) 1000000) 500)
                "second link completes while first link is stalled")
            (is (= {:state "open"} (setup/session reg2 "casey" shared-stp))))))
      (finally
        ((:stop! slow-srv))))))

;; No store writer waits in either direction

(defmethod store/command ::hold-writer [_ {:keys [^CountDownLatch held ^CountDownLatch release]}]
  (.countDown held)
  (.await release)
  nil)

(deftest discovery-never-waits-on-store-writer-and-never-blocks-store-writes
  (let [stalled (CountDownLatch. 1)
        mode (atom :fail)
        srv (start-server! (fn [_ out _]
                             (case @mode
                               :fail (write-http! out 500 "text/plain" "err")
                               :stall (do (.countDown stalled) (Thread/sleep 3000)))))]
    (try
      (with-starter srv {} {:timeout (Duration/ofMillis 400)}
        (fn [reg s]
          (let [held (CountDownLatch. 1)
                release (CountDownLatch. 1)
                writer (store/submit! *store* {:command ::hold-writer :held held :release release})]
            (try
              (is (.await held 2 TimeUnit/SECONDS))
              (let [{stp :setup} (discovery/start! s "casey" casey-acct)
                    ended (subscription reg "casey" stp)]
                (is (some? stp) "start! opens while store writer is blocked")
                (is (= {:state "failed" :failure "start_refused"} (deref ended 1000 ::waiting))
                    "async failure notifies while store writer is blocked"))
              (finally
                (.countDown release)
                (deref writer 2000 nil))))
          (reset! mode :stall)
          (let [{stp :setup} (discovery/start! s "casey" casey-acct)
                ended (subscription reg "casey" stp)]
            (is (.await stalled 2 TimeUnit/SECONDS))
            (let [t0 (System/nanoTime)
                  decision (store/write! *store*
                                         {:command :decide
                                          :request (domain/parse-request
                                                    {:op "decide" :identity "tag:t3-alice" :node "t3-alice"
                                                     :groups [] :modes ["inject"] :credential "UNKNOWN"
                                                     :host "api.example.com" :header "Authorization" :mode "inject"})})
                  ms (quot (- (System/nanoTime) t0) 1000000)]
              (is (= {:decision "deny" :reason "unknown"} decision))
              (is (< ms 150) "decide completes while discovery start is stalled")
              (is (= {:state "failed" :failure "swamp_unavailable"} (deref ended 1500 ::waiting)))))))
      (finally
        ((:stop! srv))))))

;; Atomic failure notify, stop! cleanup, and non-leakage

(deftest late-start-failure-never-overwrites-a-reported-session
  (let [release (CountDownLatch. 1)
        arrived (CountDownLatch. 1)
        srv (start-server! (fn [_ out _]
                             (.countDown arrived)
                             (.await release 2 TimeUnit/SECONDS)
                             (write-http! out 500 "text/plain" "late-failure")))]
    (try
      (with-starter srv
        (fn [reg s]
          (let [{stp :setup} (discovery/start! s "casey" casey-acct)
                ended (subscription reg "casey" stp)
                report (json/generate-string
                        {"v" 1 "op" "report"
                         "definition" {"id" "11111111-2222-4333-8444-555555555555" "name" "google-calendar-casey"}
                         "member" "casey" "accountId" casey-acct "setup" stp
                         "complete" true
                         "calendars" [{"providerId" "c_choir@group.calendar.example.test"
                                       "summary" "Choir" "accessRole" "reader"}]})]
            (is (.await arrived 2 TimeUnit/SECONDS))
            (is (= {"v" 1 "ok" true "state" "reported" "count" 1}
                   (setup/report! reg (.getBytes report StandardCharsets/UTF_8))))
            (.countDown release)
            (is (true? (await-idle s)))
            (is (= "reported" (:state (deref ended 1000 ::waiting))))
            (is (= "reported" (:state (setup/session reg "casey" stp)))))))
      (finally
        (.countDown release)
        ((:stop! srv))))))

(deftest stop-aborts-in-flight-and-pending-sessions-and-rejects-new-starts
  (let [arrived (CountDownLatch. 1)
        srv (start-server! (fn [_ _ _]
                             (.countDown arrived)
                             (Thread/sleep 5000)))]
    (try
      (let [reg (setup/registry *store* definitions {})
            s (discovery/starter reg {:swamp-url  (:url srv)
                                      :token-file *token-file*
                                      :timeout    (Duration/ofSeconds 5)})]
        (try
          (let [{stp1 :setup} (discovery/start! s "casey" casey-acct)
                _ (is (.await arrived 2 TimeUnit/SECONDS))
                {stp2 :setup} (discovery/start! s "casey" casey-acct)
                sub2 (subscription reg "casey" stp2)]
            (discovery/stop! s)
            (discovery/stop! s)
            (is (= {:state "failed" :failure "superseded"} (setup/session reg "casey" stp1)))
            (is (= {:state "failed" :failure "swamp_unavailable"} (deref sub2 1000 ::waiting)))
            (is (= {:error "unavailable"} (discovery/start! s "casey" casey-acct)))
            (is (= 1 @(:accepts srv)) "stopped starter never sends new requests"))
          (finally
            (discovery/stop! s)
            (setup/stop! reg))))
      (finally
        ((:stop! srv))))))

(deftest no-token-run-id-or-rpc-error-text-leaks-to-sessions-picker-or-logs
  (let [responses (atom [(json-ok-body run-id-sentinel)
                         (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                "error"   {"code" -32603 "message" (str rpc-error-sentinel " " synthetic-token)}})
                         (json/generate-string {"jsonrpc" "2.0" "id" 1
                                                "result"  {"isError" true
                                                           "content" [{"type" "text" "text" (str body-sentinel " " synthetic-token)}]}})])
        srv (start-server! (fn [_ out _]
                             (let [body (first @responses)]
                               (swap! responses subvec 1)
                               (write-http! out 200 "application/json" body))))]
    (try
      (with-starter srv
        (fn [reg s]
          (let [observed (atom [])]
            (dotimes [_ 3]
              (let [opened (discovery/start! s "casey" casey-acct)
                    stp (:setup opened)]
                (is (true? (await-idle s)))
                (let [view (setup/session reg "casey" stp)]
                  (swap! observed conj opened view (setup/picker-state view)))))
            (let [surface (str (pr-str @observed) "\n" *log*)]
              (doseq [secret [synthetic-token rotated-token rpc-error-sentinel run-id-sentinel body-sentinel]]
                (is (not (str/includes? surface secret)) (str "must not leak " secret)))))))
      (finally
        ((:stop! srv))))))
