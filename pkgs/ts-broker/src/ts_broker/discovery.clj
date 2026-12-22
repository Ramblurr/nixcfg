(ns ts-broker.discovery
  "Starts setup-time calendar discovery on the loopback household Swamp MCP
  endpoint and orchestrates setup sessions in [[ts-broker.setup]].

  Each start opens a setup session in the registry for one member's link
  and sends one stateless HTTP/1.1 `POST /mcp` JSON-RPC `tools/call` of
  `behavior_run` for `discover` off the caller's thread and off the store
  writer. No `initialize` call, redirect, retry, polling or subprocess
  runs. At most one start is in flight per link; opening a new session for
  a link supersedes the open one and coalesces onto a single pending slot
  that starts once the in-flight call finishes or times out.

  The bearer token for `user:ts-broker-setup` is read from `:token-file`
  for each start and never appears in return values, session state,
  exceptions or logs."
  (:require
   [cheshire.core :as json]
   [cheshire.factory :as factory]
   [clojure.string :as str]
   [ts-broker.connections :as connections]
   [ts-broker.setup :as setup]
   [ts-broker.store :as store])
  (:import
   [java.io ByteArrayOutputStream InputStream StringReader]
   [java.net ProxySelector URI]
   [java.net.http HttpClient HttpClient$Redirect HttpClient$Version HttpRequest HttpRequest$BodyPublishers HttpResponse HttpResponse$BodyHandlers]
   [java.nio ByteBuffer]
   [java.nio.charset CodingErrorAction StandardCharsets]
   [java.nio.file Files LinkOption OpenOption Path]
   [java.time Duration]
   [java.util Locale]
   [java.util.concurrent CompletableFuture ExecutorService Executors ScheduledExecutorService ScheduledFuture ThreadFactory TimeUnit TimeoutException]
   [java.util.concurrent.locks ReentrantLock]
   [java.util.function BiConsumer]))

(def ^:private max-token-file-bytes 8192)
(def ^:private stripe-count 64)
(def ^:private uuid-re #"[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}")
(def ^:private def-name-re #"[a-z][a-z0-9-]{0,63}")
(def ^:private member-re #"[a-z][a-z0-9-]{0,31}")
(def ^:private token-re #"[\x{21}-\x{7e}]{1,4096}")
(def ^:private run-id-re #"[\x{21}-\x{7e}]{1,128}")

(def ^:private strict-json
  (factory/make-json-factory (assoc factory/default-factory-options :strict-duplicate-detection true)))

(defn- decode-utf8
  "Returns `bs` decoded as strict UTF-8, or nil on invalid bytes."
  [^bytes bs]
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap bs)))
    (catch Exception _ nil)))

(defn- parse-json
  "Returns the single JSON object in `s` with string keys, or nil."
  [s]
  (when (string? s)
    (try
      (binding [factory/*json-factory* strict-json]
        (let [[m & more] (doall (json/parsed-seq (StringReader. s)))]
          (when (and (map? m) (empty? more)) m)))
      (catch Exception _ nil))))

(defn- parse-endpoint
  "Validates loopback base URL `url` (`http://127.0.0.1:<port>`) and
  returns the fixed `/mcp` [[URI]], or nil."
  [url]
  (when (string? url)
    (try
      (let [uri (URI. url)
            port (.getPort uri)
            path (.getRawPath uri)]
        (when (and (= "http" (.getScheme uri))
                   (= "127.0.0.1" (.getHost uri))
                   (<= 1 port 65535)
                   (nil? (.getRawUserInfo uri))
                   (nil? (.getRawQuery uri))
                   (nil? (.getRawFragment uri))
                   (or (empty? path) (= "/" path))
                   (= (str "127.0.0.1:" port) (.getRawAuthority uri)))
          (URI. "http" nil "127.0.0.1" port "/mcp" nil nil)))
      (catch Exception _ nil))))

(defn- resolve-token-path [token-file]
  (cond
    (instance? Path token-file) token-file
    (and (string? token-file) (not (str/blank? token-file)))
    (try (Path/of token-file (into-array String [])) (catch Exception _ nil))))

(defn- daemon-factory [thread-name]
  (reify ThreadFactory
    (newThread [_ r]
      (doto (Thread. r thread-name)
        (.setDaemon true)))))

(defn starter
  "Returns a discovery starter for setup `registry` against the loopback
  household Swamp MCP endpoint at `:swamp-url`, authenticating with the
  bearer token in `:token-file`. Stop it with [[stop!]].

  Throws when an option is invalid.

  Options:

  | key                   | description |
  |-----------------------|-------------|
  | `:swamp-url`          | Loopback base URL `http://127.0.0.1:<port>` (required) |
  | `:token-file`         | Path of the file holding the `user:ts-broker-setup` bearer token (required) |
  | `:timeout`            | Total deadline for one start call including body, a `Duration` (default 10 seconds) |
  | `:max-response-bytes` | Longest MCP response body in bytes (default 65536) |"
  [registry {:keys [swamp-url token-file timeout max-response-bytes]
             :or   {timeout            (Duration/ofSeconds 10)
                    max-response-bytes 65536}}]
  (let [endpoint (parse-endpoint swamp-url)
        token-path (resolve-token-path token-file)]
    (when-not (and (map? registry)
                   (:store registry)
                   (set? (:definitions registry))
                   endpoint
                   token-path
                   (instance? Duration timeout)
                   (pos? (.toNanos ^Duration timeout))
                   (int? max-response-bytes)
                   (pos? max-response-bytes))
      (throw (ex-info "Invalid discovery starter options." {:type ::config})))
    {:registry   registry
     :endpoint   endpoint
     :token-file token-path
     :timeout    timeout
     :max-bytes  (long max-response-bytes)
     :http       (-> (HttpClient/newBuilder)
                     (.version HttpClient$Version/HTTP_1_1)
                     (.followRedirects HttpClient$Redirect/NEVER)
                     (.proxy (ProxySelector/of nil))
                     (.connectTimeout timeout)
                     (.build))
     :timer      (Executors/newSingleThreadScheduledExecutor (daemon-factory "ts-broker-discovery-timer"))
     :workers    (Executors/newCachedThreadPool (daemon-factory "ts-broker-discovery-worker"))
     :stripes    (vec (repeatedly stripe-count #(ReentrantLock.)))
     :state      (atom {:stopped? false :links {}})}))

;; Token and definitions

(defn- read-token
  "Reads and validates the bearer token from `path`, returning it or nil."
  [^Path path]
  (try
    (when (Files/isRegularFile path (into-array LinkOption []))
      (with-open [in (Files/newInputStream path (into-array OpenOption []))]
        (let [buf (.readNBytes in (inc max-token-file-bytes))]
          (when (<= (alength buf) max-token-file-bytes)
            (when-let [raw (decode-utf8 buf)]
              (let [token (str/trim raw)]
                (when (re-matches token-re token)
                  token)))))))
    (catch Exception _ nil)))

(defn- valid-definition? [entry]
  (and (vector? entry)
       (= 3 (count entry))
       (let [[id def-name member] entry]
         (and (string? id) (boolean (re-matches uuid-re id))
              (string? def-name) (boolean (re-matches def-name-re def-name))
              (string? member) (boolean (re-matches member-re member))))))

(defn- member-definition
  "Returns the unique reviewed definition `[id name member]` for `member`,
  `:none` when absent, or `:ambiguous` when multiple or malformed entries
  match."
  [definitions member]
  (let [matches (filterv #(= member (nth % 2 nil)) definitions)]
    (cond
      (empty? matches) :none
      (and (= 1 (count matches)) (valid-definition? (first matches))) (first matches)
      :else :ambiguous)))

;; MCP response parsing

(defn- media-type [content-type]
  (when (string? content-type)
    (-> content-type
        (str/split #";" 2)
        first
        str/trim
        (.toLowerCase Locale/ROOT))))

(defn- sse-events
  "Returns the dispatched SSE events of `text` as maps of `:event` and
  `:data`. Trailing lines without a terminating blank line are discarded."
  [text]
  (let [normalized (-> text (str/replace "\r\n" "\n") (str/replace "\r" "\n"))
        lines (pop (str/split normalized #"\n" -1))]
    (:events
     (reduce (fn [{:keys [event data events] :as acc} line]
               (cond
                 (empty? line)
                 {:event  "message"
                  :data   []
                  :events (if (seq data)
                            (conj events {:event event :data (str/join "\n" data)})
                            events)}

                 (str/starts-with? line ":")
                 acc

                 :else
                 (let [colon (str/index-of line ":")
                       field (if colon (subs line 0 colon) line)
                       raw-val (if colon (subs line (inc colon)) "")
                       val (if (str/starts-with? raw-val " ") (subs raw-val 1) raw-val)]
                   (case field
                     "event" (assoc acc :event val)
                     "data" (update acc :data conj val)
                     acc))))
             {:event "message" :data [] :events []}
             lines))))

(defn- parse-sse-reply
  "Extracts the JSON-RPC response for id `1` from an SSE stream `text`, or
  nil when malformed or absent."
  [text]
  (let [messages (filter #(= "message" (:event %)) (sse-events text))
        parsed (mapv #(parse-json (:data %)) messages)]
    (when (and (seq parsed) (every? some? parsed))
      (or (first (filter #(contains? % "error") parsed))
          (let [matches (filterv #(= 1 (% "id")) parsed)]
            (when (= 1 (count matches))
              (first matches)))))))

(defn- valid-rpc-success? [msg]
  (and (map? msg)
       (= "2.0" (msg "jsonrpc"))
       (= 1 (msg "id"))
       (not (contains? msg "error"))
       (let [result (msg "result")]
         (and (map? result)
              (or (not (contains? result "isError"))
                  (false? (result "isError")))
              (let [run-id (get-in result ["structuredContent" "runId"])]
                (and (string? run-id) (boolean (re-matches run-id-re run-id))))))))

(defn- classify-reply [content-type ^bytes body]
  (if-let [text (decode-utf8 body)]
    (let [msg (case (media-type content-type)
                "application/json" (parse-json text)
                "text/event-stream" (parse-sse-reply text)
                nil)]
      (if (valid-rpc-success? msg)
        {:outcome "started"}
        {:outcome "failed" :reason "start_refused"}))
    {:outcome "failed" :reason "start_refused"}))

;; HTTP/1.1 MCP start call

(defn- make-abort []
  (atom {:aborted? false :cf nil :stream nil}))

(defn- close-quietly! [^InputStream in]
  (when in
    (try (.close in) (catch Exception _ nil))))

(defn- abort! [handle]
  (let [[_ after] (swap-vals! handle assoc :aborted? true)]
    (when-let [^CompletableFuture cf (:cf after)]
      (.cancel cf true))
    (close-quietly! (:stream after))))

(defn- read-bounded-body
  "Reads `in` until EOF, `max-bytes`, `deadline-ns`, or `handle` abort.
  Returns the byte array, `::too-large`, or throws [[TimeoutException]]."
  [^InputStream in ^long max-bytes ^long deadline-ns handle]
  (let [out (ByteArrayOutputStream.)
        buf (byte-array 4096)]
    (loop []
      (when (or (:aborted? @handle) (not (pos? (- deadline-ns (System/nanoTime)))))
        (throw (TimeoutException.)))
      (let [n (.read in buf)]
        (when (or (:aborted? @handle) (not (pos? (- deadline-ns (System/nanoTime)))))
          (throw (TimeoutException.)))
        (cond
          (neg? n) (.toByteArray out)
          (> (+ (.size out) n) max-bytes) ::too-large
          :else (do (.write out buf 0 n)
                    (recur)))))))

(defn- request-body [def-name account-id setup-ref]
  (json/generate-string
   {"jsonrpc" "2.0"
    "id"      1
    "method"  "tools/call"
    "params"  {"name"      "behavior_run"
               "arguments" {"behavior" def-name
                            "method"   "discover"
                            "inputs"   {"accountId" account-id
                                        "setup"     setup-ref}}}}))

(defn- post-mcp!
  "Sends one stateless HTTP/1.1 `POST /mcp` start request with a strict
  total deadline covering connect, headers and body. Returns
  `{:outcome \"started\"}` or `{:outcome \"failed\" :reason r}`."
  [{:keys [^HttpClient http ^ScheduledExecutorService timer ^URI endpoint ^Duration timeout ^long max-bytes token-file]}
   {:keys [account-id setup definition abort]}]
  (if-let [token (read-token token-file)]
    (if (:aborted? @abort)
      {:outcome "failed" :reason "swamp_unavailable"}
      (let [timeout-ns (.toNanos timeout)
            deadline-ns (+ (System/nanoTime) timeout-ns)
            task-ref (volatile! nil)]
        (try
          (let [req (-> (HttpRequest/newBuilder endpoint)
                        (.version HttpClient$Version/HTTP_1_1)
                        (.timeout timeout)
                        (.header "Authorization" (str "Bearer " token))
                        (.header "Content-Type" "application/json")
                        (.header "Accept" "application/json, text/event-stream")
                        (.POST (HttpRequest$BodyPublishers/ofString (request-body (:name definition) account-id setup)
                                                                    StandardCharsets/UTF_8))
                        (.build))
                _ (vreset! task-ref (.schedule timer ^Runnable #(abort! abort) timeout-ns TimeUnit/NANOSECONDS))
                cf (.sendAsync http req (HttpResponse$BodyHandlers/ofInputStream))]
            (.whenComplete cf (reify BiConsumer
                                (accept [_ resp _]
                                  (when (and resp (:aborted? @abort))
                                    (close-quietly! (.body ^HttpResponse resp))))))
            (let [[_ after] (swap-vals! abort assoc :cf cf)]
              (when (:aborted? after)
                (.cancel cf true)))
            (let [rem-ns (- deadline-ns (System/nanoTime))
                  _ (when-not (pos? rem-ns) (throw (TimeoutException.)))
                  ^HttpResponse resp (.get cf rem-ns TimeUnit/NANOSECONDS)
                  ^InputStream in (.body resp)]
              (let [[_ after] (swap-vals! abort assoc :stream in)]
                (when (:aborted? after)
                  (close-quietly! in)
                  (throw (TimeoutException.))))
              (with-open [in in]
                (let [status (.statusCode resp)
                      content-type (.orElse (.firstValue (.headers resp) "content-type") nil)]
                  (if (and (= 200 status)
                           (#{"application/json" "text/event-stream"} (media-type content-type)))
                    (let [body (read-bounded-body in max-bytes deadline-ns abort)]
                      (if (= ::too-large body)
                        {:outcome "failed" :reason "start_refused"}
                        (classify-reply content-type body)))
                    {:outcome "failed" :reason "start_refused"})))))
          (catch Exception _
            {:outcome "failed" :reason "swamp_unavailable"})
          (finally
            (when-let [^ScheduledFuture task @task-ref]
              (.cancel task false))
            (close-quietly! (:stream @abort))))))
    {:outcome "failed" :reason "swamp_unavailable"}))

;; Per-link orchestration

(defn- advance!
  "Promotes the link's pending successor to `:active`, or removes the link
  from `:state` when none waits. Returns the next active job or nil."
  [{:keys [state]} account-id finished]
  (let [next-active (volatile! nil)]
    (swap! state
           (fn [{:keys [stopped? links] :as st}]
             (if (or stopped? (not (identical? finished (get-in links [account-id :active]))))
               (do (vreset! next-active nil) st)
               (if-let [pending (get-in links [account-id :pending])]
                 (let [active (assoc pending :abort (make-abort))]
                   (vreset! next-active active)
                   (assoc-in st [:links account-id] {:active active :pending nil}))
                 (do (vreset! next-active nil)
                     (update st :links dissoc account-id))))))
    @next-active))

(defn- run-job! [{:keys [registry] :as s} {:keys [member account-id setup definition] :as job}]
  (let [still-open? (and (contains? (:definitions registry) [(:id definition) (:name definition) member])
                         (nil? (setup/authorize-setup registry {:member        member
                                                                :account-id    account-id
                                                                :definition-id (:id definition)
                                                                :setup         setup})))]
    (when still-open?
      (let [{:keys [outcome reason]} (post-mcp! s job)]
        (when (= "failed" outcome)
          (setup/fail! registry setup reason))))))

(defn- run-loop! [{:keys [registry] :as s} initial]
  (loop [active initial]
    (try
      (run-job! s active)
      (catch Throwable _
        (setup/fail! registry (:setup active) "swamp_unavailable")))
    (when-let [next-active (advance! s (:account-id active) active)]
      (recur next-active))))

(defn- enqueue!
  "Installs `job` for `account-id` in `:state`. Returns `[:stopped]`,
  `[:queued]`, or `[:run active]`."
  [{:keys [state]} job]
  (let [account-id (:account-id job)
        action (volatile! nil)]
    (swap! state
           (fn [{:keys [stopped? links] :as st}]
             (cond
               stopped?
               (do (vreset! action [:stopped]) st)

               (contains? links account-id)
               (do (vreset! action [:queued])
                   (assoc-in st [:links account-id :pending] job))

               :else
               (let [active (assoc job :abort (make-abort))]
                 (vreset! action [:run active])
                 (assoc-in st [:links account-id] {:active active :pending nil})))))
    @action))

(defn- open-session!
  "Opens a session in `registry`, translating a busy reader pool into
  `{:error \"unavailable\"}`."
  [registry member account-id]
  (try
    (setup/open! registry member account-id)
    (catch clojure.lang.ExceptionInfo e
      (if (= ::store/busy (:type (ex-data e)))
        {:error "unavailable"}
        (throw e)))))

(defn- link-exists?
  "Checks whether `member` owns `account-id` without waiting on the store
  writer. Returns true, false, or `:unavailable` when readers are busy."
  [{:keys [store]} member account-id]
  (try
    (some? (store/read store (Duration/ofSeconds 2) #(connections/account % member account-id)))
    (catch clojure.lang.ExceptionInfo e
      (if (= ::store/busy (:type (ex-data e)))
        :unavailable
        (throw e)))))

(defn- with-stripe [{:keys [stripes]} account-id f]
  (let [^ReentrantLock lock (nth stripes (bit-and (hash account-id) (dec stripe-count)))]
    (.lock lock)
    (try
      (f)
      (finally
        (.unlock lock)))))

(defn- fail-chain! [{:keys [registry] :as s} account-id initial]
  (loop [job initial]
    (setup/fail! registry (:setup job) "swamp_unavailable")
    (when-let [next-job (advance! s account-id job)]
      (recur next-job))))

(defn start!
  "Opens a setup session for `member`'s link `account-id` and starts
  discovery asynchronously on the loopback Swamp MCP endpoint.

  Returns `{:setup ref :definition {:id :name} :expires-at instant}` at
  once without waiting for Swamp or the store writer, or `{:error e}`
  with `not_found`, `definition`, `busy` or `unavailable`.

  Opening a new session for a link supersedes its open session and queues
  only the latest session to start once any in-flight start for that link
  finishes or reaches its deadline. When the async start fails, the
  session ends atomically as `failed` with `swamp_unavailable` or
  `start_refused` and notifies its subscribers once."
  [{:keys [registry ^ExecutorService workers state] :as s} member account-id]
  (cond
    (not (and (string? member) (string? account-id)))
    {:error "not_found"}

    (:stopped? @state)
    {:error "unavailable"}

    :else
    (let [post-action (volatile! nil)
          result
          (with-stripe s account-id
            (fn []
              (if (:stopped? @state)
                {:error "unavailable"}
                (let [resolved (member-definition (:definitions registry) member)]
                  (if (= :ambiguous resolved)
                    (case (link-exists? registry member account-id)
                      true {:error "definition"}
                      false {:error "not_found"}
                      :unavailable {:error "unavailable"})
                    (let [{:keys [error setup definition] :as opened} (open-session! registry member account-id)]
                      (cond
                        error opened

                        (or (not (vector? resolved))
                            (not= [(:id definition) (:name definition) member] resolved))
                        (do (setup/fail! registry setup "start_refused")
                            {:error "definition"})

                        :else
                        (let [action (enqueue! s {:member     member
                                                  :account-id account-id
                                                  :setup      setup
                                                  :definition definition})]
                          (if (= :stopped (first action))
                            (do (setup/fail! registry setup "swamp_unavailable")
                                {:error "unavailable"})
                            (do (vreset! post-action action)
                                opened))))))))))]
      (when (= :run (first @post-action))
        (let [payload (second @post-action)]
          (try
            (.execute workers ^Runnable #(run-loop! s payload))
            (catch Exception _
              (fail-chain! s account-id payload)))))
      result)))

(defn stop!
  "Stops `starter`, aborts in-flight discovery starts, fails any open
  sessions they own as `swamp_unavailable`, and shuts down its HTTP
  client and executors."
  [{:keys [registry ^HttpClient http ^ScheduledExecutorService timer ^ExecutorService workers state]}]
  (let [[before] (swap-vals! state assoc :stopped? true :links {})]
    (doseq [{:keys [active pending]} (vals (:links before))]
      (abort! (:abort active))
      (setup/fail! registry (:setup active) "swamp_unavailable")
      (when pending
        (setup/fail! registry (:setup pending) "swamp_unavailable")))
    (.shutdownNow timer)
    (.shutdownNow workers)
    (.shutdownNow http)
    nil))
