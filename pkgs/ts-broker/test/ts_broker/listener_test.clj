(ns ts-broker.listener-test
  (:require
   [babashka.fs :as fs]
   [cheshire.core :as json]
   [clojure.test :refer [deftest is use-fixtures]]
   [ts-broker.listener :as listener])
  (:import
   [java.io BufferedReader InputStreamReader StringWriter]
   [java.net StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels SocketChannel]
   [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:dynamic *dir* nil)

(defn- with-dir [f]
  (let [dir (fs/create-temp-dir {:prefix "ts-broker-listener"})
        err *err*]
    (alter-var-root #'*err* (constantly (StringWriter.)))
    (try
      (binding [*dir* dir]
        (f))
      (finally
        (alter-var-root #'*err* (constantly err))
        (fs/delete-tree dir)))))

(use-fixtures :each with-dir)

(defn- connect ^SocketChannel [server]
  (doto (SocketChannel/open StandardProtocolFamily/UNIX)
    (.connect (UnixDomainSocketAddress/of (str (:path server))))))

(defn- start-delayed!
  "Starts a listener at `l.sock` whose connections signal `accepted`,
  wait for `lookup` to stand in for a slow peer lookup, then answer the
  result of `read`."
  [^CountDownLatch accepted ^CountDownLatch lookup read timeout-ms]
  (listener/start! (str (fs/path *dir* "l.sock"))
                   {:name            "test"
                    :read-timeout-ms timeout-ms
                    :max-line        1024
                    :max-connections 2
                    :serve           (fn [conn]
                                       (listener/peer-user (:channel conn))
                                       (.countDown accepted)
                                       (.await lookup)
                                       (let [got (read conn)]
                                         (listener/answer! conn (cond
                                                                  (bytes? got) {:line (String. ^bytes got "UTF-8")}
                                                                  (string? got) {:line got}
                                                                  :else {:status (name got)}))))}))

(defn- read-answer [^SocketChannel ch]
  (some-> (.readLine (BufferedReader. (InputStreamReader. (Channels/newInputStream ch) "UTF-8")))
          (json/parse-string true)))

(defn- send-quietly! [^SocketChannel ch ^String s]
  (try
    (.write ch (ByteBuffer/wrap (.getBytes s "UTF-8")))
    (catch java.io.IOException _ nil)))

(defn- served-after-lookup
  "Connects, waits for accept, holds the lookup for `lookup-ms`, writes
  one line after `send-after-lookup-ms` (or before releasing lookup when
  nil), and returns the parsed JSON answer."
  [read timeout-ms lookup-ms send-after-lookup-ms]
  (let [accepted (CountDownLatch. 1)
        lookup (CountDownLatch. 1)
        server (start-delayed! accepted lookup read timeout-ms)]
    (try
      (with-open [ch (connect server)]
        (is (.await accepted 2000 TimeUnit/MILLISECONDS) "the connection is accepted")
        (Thread/sleep (long lookup-ms))
        (if (nil? send-after-lookup-ms)
          (do (send-quietly! ch "{\"op\":\"report\"}\n")
              (.countDown lookup))
          (do (.countDown lookup)
              (Thread/sleep (long send-after-lookup-ms))
              (send-quietly! ch "{\"op\":\"report\"}\n")))
        (read-answer ch))
      (finally
        (.countDown lookup)
        (listener/stop! server)))))

(deftest a-frame-deadline-counts-from-accept
  (is (= {:status "timeout"} (served-after-lookup listener/next-frame! 200 350 nil))
      "a frame already buffered after a lookup longer than the budget is still timed out")
  (is (= {:status "timeout"} (served-after-lookup listener/next-frame! 350 200 250))
      "time spent in lookup comes out of the remaining read budget")
  (is (= {:line "{\"op\":\"report\"}"} (served-after-lookup listener/next-frame! 5000 200 nil))
      "a frame sent within the remaining budget is read after a slow lookup"))

(deftest a-line-deadline-counts-per-line
  (is (= {:line "{\"op\":\"report\"}"} (served-after-lookup listener/next-line! 200 350 nil))
      "decide and the connector socket time each line from its read"))

(defn- client-outcome
  "Reads once from `ch` within `ms` and returns `:eof`, `:reset`,
  `[:bytes n]`, or `:timeout`."
  [^SocketChannel ch ms]
  (let [read (future
               (try
                 (let [n (.read ch (ByteBuffer/allocate 1))]
                   (if (= -1 n) :eof [:bytes n]))
                 (catch java.net.SocketException _ :reset)))]
    (deref read ms :timeout)))

(deftest stop-closes-an-accepted-connection-with-eof
  (let [accepted (CountDownLatch. 1)
        path (str (fs/path *dir* "accepted.sock"))
        server (listener/start! path
                                {:name            "test"
                                 :read-timeout-ms 5000
                                 :max-line        1024
                                 :max-connections 2
                                 :serve           (fn [conn]
                                                    (.countDown accepted)
                                                    (listener/next-line! conn))})
        ch (connect server)]
    (try
      (is (.await accepted 2000 TimeUnit/MILLISECONDS))
      (listener/stop! server)
      (is (not (fs/exists? path)))
      (is (= :eof (client-outcome ch 2000)) "an accepted connection sees a clean EOF on stop")
      (finally
        (.close ch)
        (listener/stop! server)))))

(deftest stop-closes-accepted-readers-without-echoing-or-hanging
  (let [path (str (fs/path *dir* "race.sock"))
        answered (atom 0)
        outcomes
        (vec
         (for [i (range 200)
               :let [entered (CountDownLatch. 2)
                     go (CountDownLatch. 1)
                     server (listener/start! path
                                             {:name            "test"
                                              :read-timeout-ms 5000
                                              :max-line        1024
                                              :max-connections 2
                                              :serve           (fn [conn]
                                                                 (.countDown entered)
                                                                 (.await go)
                                                                 (let [line (listener/next-line! conn)]
                                                                   (swap! answered inc)
                                                                   (listener/answer! conn line)))})
                     clients (vec (repeatedly 2 #(connect server)))]]
           (try
             (.await entered 2000 TimeUnit/MILLISECONDS)
             (let [stopper (future
                             (loop [k 0] (when (< k i) (recur (unchecked-inc k))))
                             (listener/stop! server))]
               (.countDown go)
               @stopper)
             (mapv #(client-outcome % 2000) clients)
             (finally
               (.countDown go)
               (run! #(.close ^SocketChannel %) clients)
               (listener/stop! server)))))]
    (is (zero? @answered) "next-line! throws instead of returning nil on stop")
    (is (every? #(= [:eof :eof] %) outcomes)
        (str "unexpected outcomes: " (pr-str (remove #(= [:eof :eof] %) outcomes))))))

(deftest stop-ends-clients-in-the-backlog-and-a-restart-serves
  (let [path (str (fs/path *dir* "l.sock"))
        opts {:name "test" :read-timeout-ms 5000 :max-line 1024 :max-connections 2
              :serve (fn [conn] (listener/answer! conn (listener/next-line! conn)))}
        server (listener/start! path opts)
        clients (vec (repeatedly 16 #(connect server)))]
    (listener/stop! server)
    (try
      (is (not (fs/exists? path)))
      (let [outcomes (mapv #(client-outcome % 2000) clients)]
        (is (every? #{:eof :reset} outcomes)
            (str "accepted, refused and never-accepted clients all end by EOF or reset; got "
                 (pr-str outcomes))))
      (let [restarted (listener/start! path opts)]
        (try
          (with-open [ch (connect restarted)]
            (.write ch (ByteBuffer/wrap (.getBytes "again\n" "UTF-8")))
            (is (= "again" (read-answer ch))))
          (finally
            (listener/stop! restarted))))
      (finally
        (run! #(.close ^SocketChannel %) clients)))))
