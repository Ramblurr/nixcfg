(ns ts-broker.oauth-test
  (:require
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [org.httpkit.server :as server]
   [ts-broker.fake-google :as fake-google]
   [ts-broker.oauth :as oauth])
  (:import
   [java.io BufferedInputStream StringWriter]
   [java.net InetAddress ServerSocket Socket URI]
   [java.net.http HttpClient HttpClient$Version HttpRequest HttpResponse$BodyHandlers]
   [java.nio.charset StandardCharsets]
   [java.time Duration Instant]
   [java.util.concurrent CompletableFuture CountDownLatch ScheduledExecutorService ScheduledThreadPoolExecutor TimeUnit]))

(defn- start-server [handler]
  (let [srv (server/run-server handler {:ip "127.0.0.1" :port 0 :legacy-return-value? false})
        base (str "http://127.0.0.1:" (server/server-port srv))]
    {:server    srv
     :endpoints {:token (str base "/token") :revoke (str base "/revoke") :certs (str base "/certs")}
     :stop!     #(some-> (server/server-stop! srv {:timeout 1000}) deref)}))

(defn- elapsed-ms [t0]
  (/ (- (System/nanoTime) t0) 1e6))

(deftest slow-response-body-times-out-within-request-timeout
  (let [secret-val "GOCSPX-SLOW-BODY-SECRET-SENTINEL"
        refresh-val "fake-refresh-slow-body-sentinel"
        code-val "fake-code-slow-body-sentinel"
        stalled (start-server
                 (fn [req]
                   (server/as-channel
                    req
                    {:on-open (fn [ch]
                                (future
                                  (server/send! ch {:status  200
                                                    :headers {"Content-Type" "application/json"}
                                                    :body    "{"}
                                                false)
                                  (Thread/sleep 3000)
                                  (try (server/send! ch "}" true) (catch Exception _ nil))))})))
        c (oauth/client {:client-id       fake-google/client-id
                         :client-secret   (oauth/secret secret-val)
                         :origin          fake-google/origin
                         :request-timeout (Duration/ofMillis 200)
                         :endpoints       (:endpoints stalled)})]
    (try
      (testing "token exchange aborts stalled response body"
        (let [t0 (System/nanoTime)
              res (oauth/exchange c {:code code-val :verifier "v" :nonce "n" :now (Instant/now)})]
          (is (= {:outcome "exchange_failed"} res))
          (is (< (elapsed-ms t0) 1000))))

      (testing "refresh aborts stalled response body"
        (let [t0 (System/nanoTime)
              res (oauth/refresh c (oauth/secret refresh-val) (Instant/now))]
          (is (= {:outcome "unavailable"} res))
          (is (< (elapsed-ms t0) 1000))))

      (testing "revoke aborts stalled response body"
        (let [t0 (System/nanoTime)
              res (oauth/revoke c (oauth/secret refresh-val))]
          (is (= "transient" res))
          (is (< (elapsed-ms t0) 1000))))
      (finally
        ((:stop! stalled)))))

  (testing "cert fetch aborts stalled response body during exchange"
    (let [fg (fake-google/start!)
          stalled-certs (start-server
                         (fn [req]
                           (server/as-channel
                            req
                            {:on-open (fn [ch]
                                        (future
                                          (server/send! ch {:status  200
                                                            :headers {"Content-Type" "application/json"}
                                                            :body    "{\"fake-kid-1\":\""}
                                                        false)
                                          (Thread/sleep 3000)
                                          (try (server/send! ch "\"}" true) (catch Exception _ nil))))})))
          c (oauth/client {:client-id       fake-google/client-id
                           :client-secret   (oauth/secret fake-google/client-secret)
                           :origin          fake-google/origin
                           :request-timeout (Duration/ofMillis 200)
                           :endpoints       (assoc (:endpoints fg) :certs (:certs (:endpoints stalled-certs)))})
          verifier (oauth/random-token)
          nonce (oauth/random-token)
          auth-url (oauth/authorization-url c {:intent "add" :state (oauth/random-token)
                                               :nonce nonce :verifier verifier})
          cb (fake-google/consent! fg auth-url "sub-slow-certs")
          t0 (System/nanoTime)
          res (oauth/exchange c {:code (cb "code") :verifier verifier :nonce nonce :now (Instant/now)})]
      (try
        (is (= {:outcome "identity_invalid"} res))
        (is (< (elapsed-ms t0) 1000))
        (finally
          ((:stop! stalled-certs))
          (fake-google/stop! fg))))))

(deftest oversized-response-body-fails-closed
  (let [oversized-json (str "{\"pad\":\"" (apply str (repeat 70000 "a")) "\"}")
        oversized-certs (str "{\"k\":\"" (apply str (repeat 270000 "b")) "\"}")
        srv (start-server
             (fn [{:keys [uri]}]
               {:status  200
                :headers {"Content-Type" "application/json"}
                :body    (if (= "/certs" uri) oversized-certs oversized-json)}))
        fg (fake-google/start!)
        c (oauth/client {:client-id       fake-google/client-id
                         :client-secret   (oauth/secret fake-google/client-secret)
                         :origin          fake-google/origin
                         :request-timeout (Duration/ofSeconds 2)
                         :endpoints       (:endpoints srv)})
        c-certs (oauth/client {:client-id       fake-google/client-id
                               :client-secret   (oauth/secret fake-google/client-secret)
                               :origin          fake-google/origin
                               :request-timeout (Duration/ofSeconds 2)
                               :endpoints       (assoc (:endpoints fg) :certs (:certs (:endpoints srv)))})
        verifier (oauth/random-token)
        nonce (oauth/random-token)
        auth-url (oauth/authorization-url c-certs {:intent "add" :state (oauth/random-token)
                                                   :nonce nonce :verifier verifier})
        cb (fake-google/consent! fg auth-url "sub-big-certs")]
    (try
      (is (= {:outcome "exchange_failed"}
             (oauth/exchange c {:code "c" :verifier "v" :nonce "n" :now (Instant/now)})))
      (is (= {:outcome "unavailable"}
             (oauth/refresh c (oauth/secret "r") (Instant/now))))
      (is (= "transient"
             (oauth/revoke c (oauth/secret "r"))))
      (is (= {:outcome "identity_invalid"}
             (oauth/exchange c-certs {:code (cb "code") :verifier verifier :nonce nonce :now (Instant/now)})))
      (finally
        ((:stop! srv))
        (fake-google/stop! fg)))))

(deftest invalid-request-timeout-is-refused
  (doseq [bad [Duration/ZERO (Duration/ofMillis -1) 1000 nil]]
    (let [ex (try
               (oauth/client {:client-id       fake-google/client-id
                              :client-secret   (oauth/secret fake-google/client-secret)
                              :origin          fake-google/origin
                              :request-timeout bad})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
      (is (= :ts-broker.oauth/client (:type (ex-data ex))) (pr-str bad)))))

(deftest fast-response-with-cache-control-verifies-id-token
  (let [fg (fake-google/start!)
        c (oauth/client {:client-id       fake-google/client-id
                         :client-secret   (oauth/secret fake-google/client-secret)
                         :origin          fake-google/origin
                         :request-timeout (Duration/ofSeconds 2)
                         :endpoints       (:endpoints fg)})
        verifier (oauth/random-token)
        nonce (oauth/random-token)
        auth-url (oauth/authorization-url c {:intent "add" :state (oauth/random-token)
                                             :nonce nonce :verifier verifier})
        cb (fake-google/consent! fg auth-url "sub-ok")
        res (oauth/exchange c {:code (cb "code") :verifier verifier :nonce nonce :now (Instant/now)})]
    (try
      (is (= "exchanged" (:outcome res)))
      (is (= "sub-ok" (:subject res)))
      (is (oauth/secret? (:refresh-token res)))
      (is (not (str/includes? (json/generate-string (update res :refresh-token str))
                              (oauth/reveal (:refresh-token res)))))
      (finally
        (fake-google/stop! fg)))))

(defn- read-http-request! [^Socket sock]
  (let [in (BufferedInputStream. (.getInputStream sock))
        buf (byte-array 4096)
        sb (StringBuilder.)]
    (loop []
      (when-not (.contains (.toString sb) "\r\n\r\n")
        (let [n (.read in buf)]
          (when (pos? n)
            (.append sb (String. buf 0 n StandardCharsets/ISO_8859_1))
            (recur)))))
    (let [s (.toString sb)
          cl (some->> (re-find #"(?i)content-length:\s*(\d+)" s) second parse-long)
          hdr-end (+ (.indexOf s "\r\n\r\n") 4)
          have (- (count s) hdr-end)]
      (when (and cl (< have cl))
        (loop [rem (- cl have)]
          (when (pos? rem)
            (let [n (.read in buf 0 (min rem (alength buf)))]
              (when (pos? n)
                (recur (- rem n))))))))
    in))

(defn- write-stalled-chunked-headers! [^Socket sock]
  (let [out (.getOutputStream sock)]
    (.write out (.getBytes "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nTransfer-Encoding: chunked\r\n\r\n1\r\n{\r\n"
                           StandardCharsets/US_ASCII))
    (.flush out)))

(defn- await-peer-eof! [^Socket sock ^BufferedInputStream in wait-ms]
  (.setSoTimeout sock (int wait-ms))
  (try
    (loop []
      (let [b (.read in)]
        (if (neg? b)
          true
          (recur))))
    (catch java.net.SocketTimeoutException _
      false)
    (catch Exception _
      true)))

(defn- start-raw-peer
  "Starts a loopback TCP server that accepts connections, runs `on-request`
  with `{:socket :in}`, and records when each accepted peer socket closes."
  [on-request & {:keys [wait-eof-ms] :or {wait-eof-ms 3000}}]
  (let [ss (ServerSocket. 0 32 (InetAddress/getByName "127.0.0.1"))
        port (.getLocalPort ss)
        base (str "http://127.0.0.1:" port)
        stopped? (atom false)
        sockets (atom #{})
        conns (atom [])
        open-count (atom 0)
        opened-latch (atom (CountDownLatch. 1))
        closed-latch (atom (CountDownLatch. 1))
        workers (atom [])
        accept-loop
        (future
          (loop []
            (when-not @stopped?
              (when-let [^Socket sock (try (.accept ss) (catch Exception _ nil))]
                (swap! sockets conj sock)
                (swap! open-count inc)
                (let [conn-opened (CountDownLatch. 1)
                      conn-closed (CountDownLatch. 1)
                      entry {:opened    conn-opened
                             :closed    conn-closed
                             :closed-ns (atom nil)
                             :eof?      (atom false)}]
                  (swap! conns conj entry)
                  (swap! workers conj
                         (future
                           (try
                             (with-open [^Socket s sock]
                               (let [in (read-http-request! s)]
                                 (.countDown conn-opened)
                                 (.countDown ^CountDownLatch @opened-latch)
                                 (on-request {:socket s :in in})
                                 (let [eof? (await-peer-eof! s in wait-eof-ms)]
                                   (reset! (:eof? entry) eof?)
                                   (when eof?
                                     (reset! (:closed-ns entry) (System/nanoTime))
                                     (.countDown conn-closed)
                                     (.countDown ^CountDownLatch @closed-latch)))))
                             (catch Exception _
                               (reset! (:closed-ns entry) (System/nanoTime))
                               (.countDown conn-closed)
                               (.countDown ^CountDownLatch @closed-latch))
                             (finally
                               (swap! sockets disj sock)
                               (swap! open-count dec))))))
                (recur)))))]
    {:base       base
     :endpoints  {:token (str base "/token") :revoke (str base "/revoke") :certs (str base "/certs")}
     :conns      conns
     :open-count open-count
     :reset-latches! (fn []
                       (reset! opened-latch (CountDownLatch. 1))
                       (reset! closed-latch (CountDownLatch. 1)))
     :await-open!  (fn [ms] (.await ^CountDownLatch @opened-latch ms TimeUnit/MILLISECONDS))
     :await-close! (fn [ms] (.await ^CountDownLatch @closed-latch ms TimeUnit/MILLISECONDS))
     :stop!      (fn []
                   (reset! stopped? true)
                   (try (.close ss) (catch Exception _ nil))
                   (doseq [^Socket s @sockets]
                     (try (.close s) (catch Exception _ nil)))
                   (deref accept-loop 2000 nil)
                   (doseq [w @workers]
                     (deref w 2000 nil)))}))

(defn- leak-check [sentinels & values]
  (let [blob (str/join "\n" (map pr-str values))]
    (filterv #(str/includes? blob %) sentinels)))

(defn- run-on-thread [f]
  (let [res-p (promise)
        t (Thread.
           (fn []
             (let [out (StringWriter.)
                   err (StringWriter.)]
               (try
                 (let [t0 (System/nanoTime)
                       value (binding [*out* out *err* err] (f))]
                   (deliver res-p {:value        value
                                   :elapsed-ms   (elapsed-ms t0)
                                   :interrupted? (.isInterrupted (Thread/currentThread))
                                   :out          (str out)
                                   :err          (str err)}))
                 (catch Throwable e
                   (deliver res-p {:error        e
                                   :interrupted? (.isInterrupted (Thread/currentThread))
                                   :out          (str out)
                                   :err          (str err)}))))))]
    (.start t)
    {:thread t :result res-p}))

(deftest delayed-headers-and-body-close-loopback-peer-within-deadline
  (let [secret-val "GOCSPX-LOOPBACK-DEADLINE-SECRET"
        code-val "fake-code-loopback-deadline"
        refresh-val "fake-refresh-loopback-deadline"
        sentinels [secret-val code-val refresh-val]]
    (doseq [[label on-request]
            [["delayed headers" (fn [_] nil)]
             ["delayed body" (fn [{:keys [socket]}] (write-stalled-chunked-headers! socket))]]]
      (testing label
        (let [peer (start-raw-peer on-request :wait-eof-ms 2500)
              c (oauth/client {:client-id       fake-google/client-id
                               :client-secret   (oauth/secret secret-val)
                               :origin          fake-google/origin
                               :request-timeout (Duration/ofMillis 600)
                               :endpoints       (:endpoints peer)})]
          (try
            (doseq [[op call expected]
                    [["exchange" #(oauth/exchange c {:code code-val :verifier "v" :nonce "n" :now (Instant/now)})
                      {:outcome "exchange_failed"}]
                     ["refresh" #(oauth/refresh c (oauth/secret refresh-val) (Instant/now))
                      {:outcome "unavailable"}]
                     ["revoke" #(oauth/revoke c (oauth/secret refresh-val))
                      "transient"]]]
              ((:reset-latches! peer))
              (let [t0 (System/nanoTime)
                    {:keys [result]} (run-on-thread call)
                    {:keys [value elapsed-ms interrupted? out err]} (deref result 2500 ::hung)
                    closed? ((:await-close! peer) 900)
                    last-conn (peek @(:conns peer))
                    peer-ms (some-> @(:closed-ns last-conn) (- t0) (/ 1e6))]
                (testing op
                  (is (= expected value))
                  (is (false? interrupted?))
                  (is (< elapsed-ms 1000))
                  (is (true? closed?) "loopback peer closed after deadline")
                  (is (and peer-ms (< peer-ms 1200)) "peer closed promptly rather than staying open past 1.5s")
                  (is (= [] (leak-check sentinels value out err))))))
            (finally
              ((:stop! peer)))))))))

(deftest interrupted-caller-aborts-exchange-closes-peer-and-preserves-interrupt-flag
  (let [secret-val "GOCSPX-INTERRUPT-SECRET-SENTINEL"
        code-val "fake-code-interrupt-sentinel"
        refresh-val "fake-refresh-interrupt-sentinel"
        sentinels [secret-val code-val refresh-val]]
    (testing "pre-interrupted caller opens no connection and preserves interrupt flag"
      (let [peer (start-raw-peer (fn [{:keys [socket]}]
                                   (Thread/sleep 200)
                                   (try (write-stalled-chunked-headers! socket) (catch Exception _ nil)))
                                 :wait-eof-ms 2000)
            c (oauth/client {:client-id       fake-google/client-id
                             :client-secret   (oauth/secret secret-val)
                             :origin          fake-google/origin
                             :request-timeout (Duration/ofMillis 600)
                             :endpoints       (:endpoints peer)})]
        (try
          (let [{:keys [result]} (run-on-thread
                                  (fn []
                                    (.interrupt (Thread/currentThread))
                                    (oauth/exchange c {:code code-val :verifier "v" :nonce "n" :now (Instant/now)})))
                {:keys [value elapsed-ms interrupted? out err]} (deref result 2000 ::hung)]
            (is (= {:outcome "exchange_failed"} value))
            (is (true? interrupted?))
            (is (< elapsed-ms 300))
            (Thread/sleep 100)
            (is (zero? (count @(:conns peer))) "pre-interrupted call never opens a peer socket")
            (is (= [] (leak-check sentinels value out err))))
          (finally
            ((:stop! peer))))))

    (testing "interrupted during delayed headers aborts exchange before late headers leave peer open"
      (let [peer (start-raw-peer (fn [{:keys [socket]}]
                                   (Thread/sleep 200)
                                   (try (write-stalled-chunked-headers! socket) (catch Exception _ nil)))
                                 :wait-eof-ms 2000)
            c (oauth/client {:client-id       fake-google/client-id
                             :client-secret   (oauth/secret secret-val)
                             :origin          fake-google/origin
                             :request-timeout (Duration/ofMillis 600)
                             :endpoints       (:endpoints peer)})]
        (try
          (doseq [[op call expected]
                  [["exchange" #(oauth/exchange c {:code code-val :verifier "v" :nonce "n" :now (Instant/now)})
                    {:outcome "exchange_failed"}]
                   ["refresh" #(oauth/refresh c (oauth/secret refresh-val) (Instant/now))
                    {:outcome "unavailable"}]
                   ["revoke" #(oauth/revoke c (oauth/secret refresh-val))
                    "transient"]]]
            ((:reset-latches! peer))
            (let [t0 (System/nanoTime)
                  {:keys [thread result]} (run-on-thread call)]
              (is (true? ((:await-open! peer) 1000)) (str op " reached loopback peer"))
              (Thread/sleep 50)
              (.interrupt ^Thread thread)
              (let [{:keys [value elapsed-ms interrupted? out err]} (deref result 2000 ::hung)
                    closed? ((:await-close! peer) 1500)
                    last-conn (peek @(:conns peer))
                    peer-ms (some-> @(:closed-ns last-conn) (- t0) (/ 1e6))]
                (testing op
                  (is (= expected value))
                  (is (true? interrupted?) "caller interrupt flag preserved")
                  (is (< elapsed-ms 400))
                  (is (true? closed?) "loopback peer closed rather than remaining open past 1.5s")
                  (is (and peer-ms (< peer-ms 500)))
                  (is (= [] (leak-check sentinels value out err)))))))
          (finally
            ((:stop! peer))))))

    (testing "interrupted during delayed body aborts read, closes peer, and preserves interrupt flag"
      (let [peer (start-raw-peer (fn [{:keys [socket]}] (write-stalled-chunked-headers! socket))
                                 :wait-eof-ms 2500)
            c (oauth/client {:client-id       fake-google/client-id
                             :client-secret   (oauth/secret secret-val)
                             :origin          fake-google/origin
                             :request-timeout (Duration/ofSeconds 5)
                             :endpoints       (:endpoints peer)})]
        (try
          (let [t0 (System/nanoTime)
                {:keys [thread result]} (run-on-thread
                                         #(oauth/exchange c {:code code-val :verifier "v" :nonce "n" :now (Instant/now)}))]
            (is (true? ((:await-open! peer) 1000)))
            (Thread/sleep 80)
            (.interrupt ^Thread thread)
            (let [{:keys [value elapsed-ms interrupted? out err]} (deref result 2000 ::hung)
                  closed? ((:await-close! peer) 1500)
                  last-conn (peek @(:conns peer))
                  peer-ms (some-> @(:closed-ns last-conn) (- t0) (/ 1e6))]
              (is (= {:outcome "exchange_failed"} value))
              (is (true? interrupted?))
              (is (< elapsed-ms 500))
              (is (true? closed?))
              (is (and peer-ms (< peer-ms 600)))
              (is (= [] (leak-check sentinels value out err)))))
          (finally
            ((:stop! peer))))))))

(deftest deterministic-get-vs-watchdog-race-aborts-and-closes-completed-bodies
  (testing ".get timeout beating a parked watchdog aborts the in-flight exchange and closes peer"
    (let [send-headers (CountDownLatch. 1)
          sched-entered (CountDownLatch. 1)
          release-sched (CountDownLatch. 1)
          peer (start-raw-peer (fn [{:keys [socket]}]
                                 (when (.await send-headers 2 TimeUnit/SECONDS)
                                   (try (write-stalled-chunked-headers! socket) (catch Exception _ nil))))
                               :wait-eof-ms 2500)
          c (oauth/client {:client-id       fake-google/client-id
                           :client-secret   (oauth/secret fake-google/client-secret)
                           :origin          fake-google/origin
                           :request-timeout (Duration/ofMillis 150)
                           :endpoints       (:endpoints peer)})
          req (-> (HttpRequest/newBuilder (URI. (:token (:endpoints peer))))
                  (.version HttpClient$Version/HTTP_1_1)
                  (.timeout (Duration/ofSeconds 5))
                  (.GET)
                  (.build))
          sched ^ScheduledExecutorService @@#'oauth/timeout-scheduler]
      (try
        (.execute sched ^Runnable (fn []
                                    (.countDown sched-entered)
                                    (.await release-sched 5 TimeUnit/SECONDS)))
        (is (true? (.await sched-entered 2 TimeUnit/SECONDS)) "watchdog scheduler parked")
        (let [t0 (System/nanoTime)
              res (#'oauth/send-bounded c req 65536)
              caller-ms (elapsed-ms t0)]
          (.countDown send-headers)
          (let [closed? ((:await-close! peer) 1500)
                last-conn (peek @(:conns peer))
                peer-ms (some-> @(:closed-ns last-conn) (- t0) (/ 1e6))]
            (is (nil? res))
            (is (< caller-ms 500))
            (is (true? closed?) "peer closed even though .get cancelled the parked watchdog")
            (is (and peer-ms (< peer-ms 600)))))
        (finally
          (.countDown send-headers)
          (.countDown release-sched)
          ((:stop! peer))))))

  (testing "abort closes an already-completed CompletableFuture response body when stream was not yet taken"
    (let [peer (start-raw-peer (fn [{:keys [socket]}] (write-stalled-chunked-headers! socket))
                               :wait-eof-ms 2500)
          c (oauth/client {:client-id       fake-google/client-id
                           :client-secret   (oauth/secret fake-google/client-secret)
                           :origin          fake-google/origin
                           :request-timeout (Duration/ofSeconds 5)
                           :endpoints       (:endpoints peer)})
          req (-> (HttpRequest/newBuilder (URI. (:token (:endpoints peer))))
                  (.version HttpClient$Version/HTTP_1_1)
                  (.timeout (Duration/ofSeconds 5))
                  (.GET)
                  (.build))]
      (try
        (let [cf (.sendAsync ^HttpClient (:http c) req (HttpResponse$BodyHandlers/ofInputStream))
              _ (.get cf 2 TimeUnit/SECONDS)
              handle (atom {:aborted? false :cf cf :stream nil})
              t0 (System/nanoTime)]
          (#'oauth/abort! handle)
          (let [closed? ((:await-close! peer) 1500)
                last-conn (peek @(:conns peer))
                peer-ms (some-> @(:closed-ns last-conn) (- t0) (/ 1e6))]
            (is (true? closed?) "already-completed response body closed on abort")
            (is (and peer-ms (< peer-ms 500)))))
        (finally
          ((:stop! peer))))))

  (testing "late completion after abort closes the late response body and peer"
    (let [peer (start-raw-peer (fn [{:keys [socket]}] (write-stalled-chunked-headers! socket))
                               :wait-eof-ms 2500)
          c (oauth/client {:client-id       fake-google/client-id
                           :client-secret   (oauth/secret fake-google/client-secret)
                           :origin          fake-google/origin
                           :request-timeout (Duration/ofSeconds 5)
                           :endpoints       (:endpoints peer)})
          req (-> (HttpRequest/newBuilder (URI. (:token (:endpoints peer))))
                  (.version HttpClient$Version/HTTP_1_1)
                  (.timeout (Duration/ofSeconds 5))
                  (.GET)
                  (.build))]
      (try
        (let [real-resp (.get (.sendAsync ^HttpClient (:http c) req (HttpResponse$BodyHandlers/ofInputStream))
                              2 TimeUnit/SECONDS)
              late-cf (CompletableFuture.)
              handle (atom {:aborted? false :cf nil :stream nil})]
          (#'oauth/track-exchange! handle late-cf)
          (swap! handle assoc :aborted? true)
          (let [t0 (System/nanoTime)]
            (.complete late-cf real-resp)
            (let [closed? ((:await-close! peer) 1500)
                  last-conn (peek @(:conns peer))
                  peer-ms (some-> @(:closed-ns last-conn) (- t0) (/ 1e6))]
              (is (true? closed?) "late response body closed once completion fires after abort")
              (is (and peer-ms (< peer-ms 500))))))
        (finally
          ((:stop! peer)))))))

(deftest bounded-cleanup-and-success-control-leave-no-open-peers-or-queued-watchdogs
  (let [secret-val "GOCSPX-CLEANUP-CONTROL-SECRET"
        refresh-val "fake-refresh-cleanup"
        sentinels [secret-val refresh-val]
        delayed-peer (start-raw-peer (fn [{:keys [socket]}]
                                       (Thread/sleep 120)
                                       (try (write-stalled-chunked-headers! socket) (catch Exception _ nil)))
                                     :wait-eof-ms 2000)
        fg (fake-google/start!)
        c-bad (oauth/client {:client-id       fake-google/client-id
                             :client-secret   (oauth/secret secret-val)
                             :origin          fake-google/origin
                             :request-timeout (Duration/ofMillis 250)
                             :endpoints       (:endpoints delayed-peer)})
        c-ok (oauth/client {:client-id       fake-google/client-id
                            :client-secret   (oauth/secret fake-google/client-secret)
                            :origin          fake-google/origin
                            :request-timeout (Duration/ofSeconds 5)
                            :endpoints       (:endpoints fg)})]
    (try
      (dotimes [_ 4]
        (is (= {:outcome "unavailable"} (oauth/refresh c-bad (oauth/secret refresh-val) (Instant/now)))))
      (dotimes [_ 4]
        ((:reset-latches! delayed-peer))
        (let [{:keys [thread result]} (run-on-thread
                                       #(oauth/revoke c-bad (oauth/secret refresh-val)))]
          (is (true? ((:await-open! delayed-peer) 1000)))
          (Thread/sleep 20)
          (.interrupt ^Thread thread)
          (let [{:keys [value interrupted? out err]} (deref result 2000 ::hung)]
            (is (= "transient" value))
            (is (true? interrupted?))
            (is (= [] (leak-check sentinels value out err))))))
      (let [deadline (+ (System/nanoTime) (* 1500 1000000))]
        (while (and (pos? @(:open-count delayed-peer)) (< (System/nanoTime) deadline))
          (Thread/sleep 20)))
      (is (= {:opened 8 :still-open 0}
             {:opened (count @(:conns delayed-peer)) :still-open @(:open-count delayed-peer)})
          "all aborted loopback peers closed")

      (testing "success control completes cleanly and removes cancelled watchdogs"
        (let [out (StringWriter.)
              err (StringWriter.)
              verifier (oauth/random-token)
              nonce (oauth/random-token)
              auth-url (oauth/authorization-url c-ok {:intent "add" :state (oauth/random-token)
                                                      :nonce nonce :verifier verifier})
              cb (fake-google/consent! fg auth-url "sub-control")
              [exch refreshed revoked]
              (binding [*out* out *err* err]
                (let [exch (oauth/exchange c-ok {:code (cb "code") :verifier verifier :nonce nonce :now (Instant/now)})
                      refreshed (oauth/refresh c-ok (:refresh-token exch) (Instant/now))
                      revoked (oauth/revoke c-ok (:refresh-token exch))]
                  [exch refreshed revoked]))
              sched @@#'oauth/timeout-scheduler
              control-sentinels [fake-google/client-secret
                                 (cb "code")
                                 (oauth/reveal (:refresh-token exch))
                                 (oauth/reveal (:access-token refreshed))]]
          (is (= {:outcome "exchanged" :subject "sub-control"}
                 (select-keys exch [:outcome :subject])))
          (is (= "ok" (:outcome refreshed)))
          (is (oauth/secret? (:access-token refreshed)))
          (is (= "ok" revoked))
          (is (false? (.isInterrupted (Thread/currentThread))))
          (is (= [] (leak-check control-sentinels exch refreshed revoked (str out) (str err))))
          (is (instance? ScheduledThreadPoolExecutor sched))
          (when (instance? ScheduledThreadPoolExecutor sched)
            (is (zero? (.size (.getQueue ^ScheduledThreadPoolExecutor sched)))
                "cancelled watchdog tasks do not accumulate in scheduler queue"))))
      (finally
        ((:stop! delayed-peer))
        (fake-google/stop! fg)))))
