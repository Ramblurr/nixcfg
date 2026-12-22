(ns ts-broker.listener-test
  (:require
   [babashka.fs :as fs]
   [babashka.process :as process]
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [ts-broker.listener :as listener])
  (:import
   [java.io BufferedReader ByteArrayOutputStream InputStreamReader StringWriter]
   [java.net StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels ServerSocketChannel SocketChannel]
   [java.nio.file Files LinkOption Path]
   [java.nio.file.attribute FileAttribute]
   [java.time Instant]
   [java.util.concurrent CountDownLatch ScheduledExecutorService Semaphore ThreadPoolExecutor TimeUnit]))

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
             (is (.await entered 2000 TimeUnit/MILLISECONDS))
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

(defn- read-all [^SocketChannel ch]
  (let [in (Channels/newInputStream ch)
        out (ByteArrayOutputStream.)]
    (try (.transferTo in out) (catch java.io.IOException _ nil))
    (.toString out "UTF-8")))

(defn- await-uninterruptibly! [^CountDownLatch l ms]
  (let [end (+ (System/nanoTime) (* (long ms) 1000000))]
    (loop []
      (let [left (- end (System/nanoTime))]
        (when (pos? left)
          (when-not (try (.await l left TimeUnit/NANOSECONDS)
                         (catch InterruptedException _ false))
            (recur)))))))

(defn- await-until! [pred ms]
  (let [end (+ (System/nanoTime) (* (long ms) 1000000))]
    (loop []
      (cond
        (pred) true
        (>= (System/nanoTime) end) false
        :else (do (Thread/sleep 10)
                  (recur))))))

(deftest stop-signals-drain-timeout-when-worker-remains-and-drains-on-retry
  (let [path (str (fs/path *dir* "drain-fail.sock"))
        entered (CountDownLatch. 1)
        release (CountDownLatch. 1)
        server (listener/start! path {:name            "test"
                                      :read-timeout-ms 5000
                                      :max-line        1024
                                      :max-connections 2
                                      :stop-timeout-ms 50
                                      :serve           (fn [_]
                                                         (.countDown entered)
                                                         (await-uninterruptibly! release 5000))})]
    (try
      (with-open [_ch (connect server)]
        (is (.await entered 2000 TimeUnit/MILLISECONDS))
        (let [ex (try
                   (listener/stop! server)
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
          (is (some? ex) "stop! throws when a worker does not drain within stop-timeout-ms")
          (is (= ::listener/drain-timeout (:type (ex-data ex))))
          (is (false? (:workers-terminated? (ex-data ex))))
          (is (not (.isTerminated ^ThreadPoolExecutor (:workers server)))))
        (.countDown release)
        (is (nil? (listener/stop! server {:stop-timeout-ms 2000}))
            "retrying stop! after releasing the worker drains cleanly")
        (is (.isTerminated ^ThreadPoolExecutor (:workers server)))
        (is (.isTerminated ^ScheduledExecutorService (:timer server)))
        (is (not (fs/exists? path))))
      (finally
        (.countDown release)
        (try (listener/stop! server {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

(deftest watchdog-uses-remaining-monotonic-time-from-accept
  (let [p1 (str (fs/path *dir* "rem-watch.sock"))
        s1 (listener/start! p1 {:name                  "rem"
                                :serve                 (fn [conn] (listener/next-frame! conn))
                                :clock                 (fn [] (Thread/sleep 150) (Instant/now))
                                :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                                :read-timeout-ms       200
                                :connection-timeout-ms 200
                                :max-line              4096
                                :max-connections       2})]
    (try
      (let [t0 (System/nanoTime)
            ans (with-open [ch (connect s1)] (read-all ch))
            elapsed (/ (- (System/nanoTime) t0) 1e6)]
        (is (= {:decision "deny" :reason "timeout"} (json/parse-string ans true)))
        (is (<= 175 elapsed 290) (str "watchdog must use remaining time, not full 200ms again; elapsed ms: " elapsed)))
      (finally
        (listener/stop! s1))))

  (let [p2 (str (fs/path *dir* "over-accept.sock"))
        served (atom 0)
        s2 (listener/start! p2 {:name                  "over"
                                :serve                 (fn [_] (swap! served inc))
                                :clock                 (fn [] (Thread/sleep 230) (Instant/now))
                                :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                                :read-timeout-ms       150
                                :connection-timeout-ms 150
                                :max-line              4096
                                :max-connections       2})]
    (try
      (let [ans (with-open [ch (connect s2)] (read-all ch))]
        (is (= {:decision "deny" :reason "timeout"} (json/parse-string ans true)))
        (is (zero? @served) "expired accept never dispatches a worker")
        (is (= 2 (.availablePermits ^Semaphore (:slots s2))))
        (is (= 4 (.availablePermits ^Semaphore (:worker-slots s2)))))
      (finally
        (listener/stop! s2)))))

(deftest write-encoded-enforces-budget-at-io-boundary-and-strict-done-transition
  (let [real-write @#'listener/write-channel!]
    (let [p (str (fs/path *dir* "delayed-wd.sock"))
          write-ret (promise)
          phase-after (promise)
          s (listener/start! p {:name                  "delayed"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 500))
                                                         (Thread/sleep 30)
                                                         (let [ok (listener/write-encoded!
                                                                   conn
                                                                   (listener/encode-line {"decision" "allow" "bearer" "ya29.LATE-BEARER"})
                                                                   (constantly true))]
                                                           (deliver write-ret ok)
                                                           (deliver phase-after (:phase @(:state conn)))))
                                :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                                :read-timeout-ms       120
                                :connection-timeout-ms 120
                                :max-line              4096
                                :max-connections       2})]
      (try
        (with-redefs [listener/write-channel! (fn [conn data allow?]
                                                (Thread/sleep 180)
                                                (real-write conn data allow?))]
          (let [raw (with-open [ch (connect s)]
                      (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
                      (read-all ch))]
            (is (= "" raw) "delayed watchdog + I/O boundary check writes no late bearer")
            (is (false? (deref write-ret 2000 ::none)))
            (is (= :timed-out (deref phase-after 2000 ::none)))))
        (finally
          (listener/stop! s))))

    (let [p (str (fs/path *dir* "stalled-buf.sock"))
          write-ret (promise)
          write-elapsed (promise)
          big-payload (byte-array (* 2 1024 1024) (byte 97))
          s (listener/start! p {:name                  "stalled"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 600))
                                                         (let [t0 (System/nanoTime)
                                                               ok (listener/write-encoded! conn big-payload (constantly true))]
                                                           (deliver write-elapsed (/ (- (System/nanoTime) t0) 1e6))
                                                           (deliver write-ret ok)))
                                :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                                :read-timeout-ms       150
                                :connection-timeout-ms 150
                                :max-line              4096
                                :max-connections       2})]
      (try
        (with-open [ch (connect s)]
          (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
          (is (false? (deref write-ret 2000 ::hung)) "stalled socket write returns false at budget")
          (let [elapsed (deref write-elapsed 2000 9999)]
            (is (< elapsed 350) (str "stalled write aborted at monotonic budget, not delayed watchdog; ms: " elapsed))))
        (finally
          (listener/stop! s))))

    (let [p (str (fs/path *dir* "late-done.sock"))
          write-ret (promise)
          phase-after (promise)
          s (listener/start! p {:name                  "late-done"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 500))
                                                         (let [ok (listener/write-encoded!
                                                                   conn
                                                                   (listener/encode-line {"decision" "allow" "bearer" "ya29.LATE"})
                                                                   (constantly true))]
                                                           (deliver write-ret ok)
                                                           (deliver phase-after (:phase @(:state conn)))))
                                :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                                :read-timeout-ms       100
                                :connection-timeout-ms 100
                                :max-line              4096
                                :max-connections       2})]
      (try
        (with-redefs [listener/write-channel! (fn [_ _ _]
                                                (await-uninterruptibly! (CountDownLatch. 1) 180)
                                                true)]
          (with-open [ch (connect s)]
            (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
            (read-all ch))
          (is (false? (deref write-ret 2000 ::none)) "late completion after deadline never claims success")
          (is (= :timed-out (deref phase-after 2000 ::none))))
        (finally
          (listener/stop! s))))

    (let [p (str (fs/path *dir* "lost-race.sock"))
          write-ret (promise)
          phase-after (promise)
          s (listener/start! p {:name                  "lost-race"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (let [ok (listener/write-encoded!
                                                                   conn
                                                                   (listener/encode-line {"decision" "allow" "bearer" "ya29.LOST"})
                                                                   (constantly true))]
                                                           (deliver write-ret ok)
                                                           (deliver phase-after (:phase @(:state conn)))))
                                :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                                :read-timeout-ms       100
                                :connection-timeout-ms 100
                                :max-line              4096
                                :max-connections       2})]
      (try
        (with-redefs [listener/write-channel! (fn [_ _ _]
                                                (await-uninterruptibly! (CountDownLatch. 1) 180)
                                                true)]
          (with-open [ch (connect s)]
            (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
            (read-all ch))
          (is (false? (deref write-ret 2000 ::none)) "losing writing->done to watchdog never claims success")
          (is (= :timed-out (deref phase-after 2000 ::none))))
        (finally
          (listener/stop! s))))))

(defn- run-write-with-callback
  "Runs one budgeted `write-encoded!` request with `allow-fn` and
  optional delayed watchdog, returning the client bytes, `write-encoded!`
  result, phase immediately after `write-encoded!`, and total `allow?`
  invocations."
  [sock-name {:keys [budget-ms delay-watchdog-ms payload allow-fn]}]
  (let [p (str (fs/path *dir* sock-name))
        calls (atom 0)
        write-ret (promise)
        phase-after (promise)
        s (listener/start! p {:name                  "cb-deadline"
                              :serve                 (fn [conn]
                                                       (listener/next-frame! conn)
                                                       (when delay-watchdog-ms
                                                         (.execute ^ScheduledExecutorService (:timer conn)
                                                                   #(Thread/sleep (long delay-watchdog-ms))))
                                                       (let [ok (listener/write-encoded!
                                                                 conn
                                                                 payload
                                                                 (fn []
                                                                   (let [n (swap! calls inc)]
                                                                     (allow-fn n conn))))]
                                                         (deliver write-ret ok)
                                                         (deliver phase-after (:phase @(:state conn)))))
                              :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                              :read-timeout-ms       budget-ms
                              :connection-timeout-ms budget-ms
                              :max-line              4096
                              :max-connections       2})]
    (try
      (let [raw (with-open [ch (connect s)]
                  (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
                  (read-all ch))]
        {:raw       raw
         :write-ret (deref write-ret 2000 ::none)
         :phase     (deref phase-after 2000 ::none)
         :calls     @calls})
      (finally
        (listener/stop! s)))))

(deftest write-encoded-writes-no-bytes-when-pre-write-callback-expires-with-delayed-watchdog
  (let [payload (listener/encode-line {"decision" "allow" "bearer" "ya29.LATE-PREWRITE"})
        baseline (run-write-with-callback "prewrite-probe.sock"
                                          {:budget-ms 500
                                           :payload   payload
                                           :allow-fn  (fn [_ _] true)})
        total-calls (:calls baseline)]
    (is (true? (:write-ret baseline)))
    (is (>= total-calls 2) "write-encoded! checks allow? before writing and at completion")
    (doseq [k (range 1 total-calls)]
      (let [res (run-write-with-callback (str "prewrite-delay-" k ".sock")
                                         {:budget-ms         100
                                          :delay-watchdog-ms 500
                                          :payload           payload
                                          :allow-fn          (fn [n _]
                                                               (when (= n k)
                                                                 (await-uninterruptibly! (CountDownLatch. 1) 180))
                                                               true)})]
        (is (= {:raw "" :write-ret false}
               (select-keys res [:raw :write-ret]))
            (str "pre-write callback expiry at call " k "/" total-calls " must write no bytes and return false"))
        (is (not (#{:writing :done} (:phase res)))
            (str "pre-write callback expiry at call " k "/" total-calls " must not stay in :writing or :done"))))))

(deftest write-encoded-returns-false-when-completion-callback-expires-with-delayed-watchdog
  (let [payload (listener/encode-line {"decision" "allow" "bearer" "ya29.LATE-COMPLETE"})
        baseline (run-write-with-callback "complete-probe.sock"
                                          {:budget-ms 500
                                           :payload   payload
                                           :allow-fn  (fn [_ _] true)})
        final-call (:calls baseline)
        res (run-write-with-callback "complete-delay.sock"
                                     {:budget-ms         100
                                      :delay-watchdog-ms 500
                                      :payload           payload
                                      :allow-fn          (fn [n _]
                                                           (when (= n final-call)
                                                             (await-uninterruptibly! (CountDownLatch. 1) 180))
                                                           true)})]
    (is (true? (:write-ret baseline)))
    (is (= {:write-ret false :phase :timed-out}
           (select-keys res [:write-ret :phase]))
        "completion callback expiry must never report success or :done")))

(deftest write-encoded-preserves-nonblocking-bounds-when-callback-delays-during-stalled-write
  (let [p (str (fs/path *dir* "stalled-cb-delay.sock"))
        big-payload (byte-array (* 2 1024 1024) (byte 97))
        calls (atom 0)
        delayed? (atom false)
        write-ret (promise)
        write-elapsed (promise)
        phase-after (promise)
        s (listener/start! p {:name                  "stalled-cb"
                              :serve                 (fn [conn]
                                                       (listener/next-frame! conn)
                                                       (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 900))
                                                       (let [t0 (System/nanoTime)
                                                             ok (listener/write-encoded!
                                                                 conn
                                                                 big-payload
                                                                 (fn []
                                                                   (let [n (swap! calls inc)]
                                                                     (when (and (>= n 3) (compare-and-set! delayed? false true))
                                                                       (await-uninterruptibly! (CountDownLatch. 1) 200))
                                                                     true)))]
                                                         (deliver write-elapsed (/ (- (System/nanoTime) t0) 1e6))
                                                         (deliver write-ret ok)
                                                         (deliver phase-after (:phase @(:state conn)))))
                              :on-timeout            (fn [_] {"decision" "deny" "reason" "timeout"})
                              :read-timeout-ms       150
                              :connection-timeout-ms 150
                              :max-line              4096
                              :max-connections       2})]
    (try
      (with-open [ch (connect s)]
        (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
        (is (false? (deref write-ret 2000 ::hung))
            "callback expiry during a stalled nonblocking write must abort and return false")
        (is (= :timed-out (deref phase-after 2000 ::none)))
        (is (true? @delayed?) "stalled send buffer reached the post-partial-write callback")
        (let [elapsed (deref write-elapsed 2000 9999)]
          (is (< elapsed 280)
              (str "post-callback expiry must abort immediately without entering a stale selector wait; ms: " elapsed))))
      (finally
        (listener/stop! s)))))

(deftest write-encoded-aborts-when-listener-stops-during-callback
  (let [payload (listener/encode-line {"decision" "allow" "bearer" "ya29.STOP-DURING-CB"})
        baseline (run-write-with-callback "stop-probe.sock"
                                          {:budget-ms 500
                                           :payload   payload
                                           :allow-fn  (fn [_ _] true)})
        total-calls (:calls baseline)
        pre-write (run-write-with-callback "stop-prewrite.sock"
                                           {:budget-ms 500
                                            :payload   payload
                                            :allow-fn  (fn [n conn]
                                                         (when (= n (dec total-calls))
                                                           (reset! (:stopping conn) true))
                                                         true)})
        completion (run-write-with-callback "stop-complete.sock"
                                            {:budget-ms 500
                                             :payload   payload
                                             :allow-fn  (fn [n conn]
                                                          (when (= n total-calls)
                                                            (reset! (:stopping conn) true))
                                                          true)})]
    (is (= {:raw "" :write-ret false}
           (select-keys pre-write [:raw :write-ret]))
        "stop during pre-write callback writes no bytes and returns false")
    (is (false? (:write-ret completion)) "stop during completion callback never claims success")
    (is (not= :done (:phase completion)))))

(deftest write-encoded-outcome-distinguishes-frame-written-not-started-and-unknown
  (let [payload (listener/encode-line {"decision" "allow" "bearer" "ya29.OUTCOME-TEST"})]
    (let [p (str (fs/path *dir* "outcome-ok.sock"))
          outcome (promise)
          s (listener/start! p {:name                  "outcome-ok"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (deliver outcome (listener/write-encoded-outcome! conn payload (constantly true))))
                                :read-timeout-ms       500
                                :connection-timeout-ms 500
                                :max-line              4096
                                :max-connections       2})]
      (try
        (let [raw (with-open [ch (connect s)]
                    (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
                    (read-all ch))]
          (is (= :frame-written (deref outcome 2000 ::none)))
          (is (= {:decision "allow" :bearer "ya29.OUTCOME-TEST"} (json/parse-string raw true))))
        (finally
          (listener/stop! s))))

    (let [p (str (fs/path *dir* "outcome-prewrite.sock"))
          outcome (promise)
          calls (atom 0)
          s (listener/start! p {:name                  "outcome-prewrite"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 500))
                                                         (deliver outcome
                                                                  (listener/write-encoded-outcome!
                                                                   conn
                                                                   payload
                                                                   (fn []
                                                                     (when (= 2 (swap! calls inc))
                                                                       (await-uninterruptibly! (CountDownLatch. 1) 180))
                                                                     true))))
                                :read-timeout-ms       100
                                :connection-timeout-ms 100
                                :max-line              4096
                                :max-connections       2})]
      (try
        (let [raw (with-open [ch (connect s)]
                    (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
                    (read-all ch))]
          (is (= "" raw))
          (is (= :not-started (deref outcome 2000 ::none))))
        (finally
          (listener/stop! s))))

    (let [p (str (fs/path *dir* "outcome-complete.sock"))
          outcome (promise)
          calls (atom 0)
          s (listener/start! p {:name                  "outcome-complete"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (.execute ^ScheduledExecutorService (:timer conn) #(Thread/sleep 500))
                                                         (deliver outcome
                                                                  (listener/write-encoded-outcome!
                                                                   conn
                                                                   payload
                                                                   (fn []
                                                                     (when (= 3 (swap! calls inc))
                                                                       (await-uninterruptibly! (CountDownLatch. 1) 180))
                                                                     true))))
                                :read-timeout-ms       100
                                :connection-timeout-ms 100
                                :max-line              4096
                                :max-connections       2})]
      (try
        (with-open [ch (connect s)]
          (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
          (read-all ch))
        (is (= :unknown (deref outcome 2000 ::none)))
        (finally
          (listener/stop! s))))

    (let [p (str (fs/path *dir* "outcome-disconnect.sock"))
          outcome (promise)
          received (CountDownLatch. 1)
          proceed (CountDownLatch. 1)
          s (listener/start! p {:name                  "outcome-disconnect"
                                :serve                 (fn [conn]
                                                         (listener/next-frame! conn)
                                                         (.countDown received)
                                                         (.await proceed 2 TimeUnit/SECONDS)
                                                         (deliver outcome (listener/write-encoded-outcome! conn payload (constantly true))))
                                :read-timeout-ms       2000
                                :connection-timeout-ms 2000
                                :max-line              4096
                                :max-connections       2})]
      (try
        (let [ch (connect s)]
          (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"x\"}\n" "UTF-8")))
          (is (.await received 2 TimeUnit/SECONDS))
          (.close ch)
          (Thread/sleep 30)
          (.countDown proceed))
        (is (= :unknown (deref outcome 2000 ::none))
            "failed socket write after peer disconnect reports :unknown, never :not-started")
        (finally
          (.countDown proceed)
          (listener/stop! s))))))

(deftest expire-releases-slot-and-closes-independently-of-on-expire
  (let [p (str (fs/path *dir* "expire-order.sock"))
        on-expire-entered (CountDownLatch. 1)
        on-expire-release (CountDownLatch. 1)
        s (listener/start! p {:name                  "expire-order"
                              :serve                 (fn [conn] (listener/next-frame! conn))
                              :on-expire             (fn [_]
                                                       (.countDown on-expire-entered)
                                                       (await-uninterruptibly! on-expire-release 5000))
                              :read-timeout-ms       120
                              :connection-timeout-ms 120
                              :max-line              4096
                              :max-connections       1})]
    (try
      (let [started (System/nanoTime)
            raw (with-open [ch (connect s)]
                  (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                  (read-all ch))
            elapsed (/ (- (System/nanoTime) started) 1e6)]
        (is (= "" raw))
        (is (<= 90 elapsed 450) (str "client closed at budget even while on-expire is blocked; ms: " elapsed))
        (is (.await on-expire-entered 1 TimeUnit/SECONDS))
        (is (= 1 (.availablePermits ^java.util.concurrent.Semaphore (:slots s)))
            "live admission permit is already released before on-expire returns")
        (is (empty? @(:open s))))
      (finally
        (.countDown on-expire-release)
        (listener/stop! s)))))

(deftest blocked-on-expire-and-saturated-completions-never-stall-other-expiries-and-drain-on-stop
  (let [p (str (fs/path *dir* "expire-isolation.sock"))
        entered (CountDownLatch. 1)
        release (CountDownLatch. 1)
        callback-threads (atom [])
        completed (atom 0)
        s (listener/start! p {:name                  "iso"
                              :serve                 (fn [conn] (listener/next-frame! conn))
                              :on-expire             (fn [_]
                                                       (swap! callback-threads conj (.getName (Thread/currentThread)))
                                                       (.countDown entered)
                                                       (await-uninterruptibly! release 5000)
                                                       (swap! completed inc))
                              :busy-answer           {"decision" "deny" "reason" "busy"}
                              :read-timeout-ms       120
                              :connection-timeout-ms 120
                              :max-line              4096
                              :max-connections       2
                              :max-workers           4
                              :max-completions       1
                              :stop-timeout-ms       60})]
    (try
      (is (= 3 (:completion-capacity s)))
      (let [started (System/nanoTime)
            c1 (future (with-open [ch (connect s)]
                         (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                         (read-all ch)))
            c2 (future (with-open [ch (connect s)]
                         (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                         (read-all ch)))
            r1 (deref c1 600 ::still-open)
            r2 (deref c2 600 ::still-open)
            elapsed (/ (- (System/nanoTime) started) 1e6)]
        (is (= ["" ""] [r1 r2])
            "a blocked on-expire callback never stalls another active connection's expiry")
        (is (<= 90 elapsed 500) (str "both channels expired on time; ms: " elapsed))
        (is (.await entered 1 TimeUnit/SECONDS))
        (is (every? #(and (.contains ^String % "-expire-")
                          (not (.contains ^String % "-timer-")))
                    @callback-threads)
            (str "on-expire ran off the timer thread; threads: " (pr-str @callback-threads)))
        (is (= 2 (.availablePermits ^Semaphore (:slots s))))
        (is (empty? @(:open s))))
      (let [started (System/nanoTime)
            r3 (with-open [ch (connect s)]
                 (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
                 (read-all ch))
            elapsed (/ (- (System/nanoTime) started) 1e6)]
        (is (= "" r3) "third admitted connection fills final bounded completion reservation")
        (is (<= 90 elapsed 450) (str "third admitted expiry elapsed ms: " elapsed)))
      (dotimes [_ 3]
        (let [started (System/nanoTime)
              raw (with-open [ch (connect s)]
                    (send-quietly! ch "{\"op\":")
                    (read-all ch))
              elapsed (/ (- (System/nanoTime) started) 1e6)]
          (is (= {:decision "deny" :reason "busy"} (json/parse-string raw true))
              "saturated completion capacity fails closed as busy instead of dropping callbacks")
          (is (< elapsed 300) (str "busy refusal elapsed ms: " elapsed))))
      (is (<= (.getPoolSize ^ThreadPoolExecutor (:completions s)) 1)
          "completion pool thread count stays within :max-completions")
      (is (= 2 (.availablePermits ^Semaphore (:slots s))))
      (is (= 0 (.availablePermits ^Semaphore (:completion-slots s))))
      (let [ex (try
                 (listener/stop! s {:stop-timeout-ms 60})
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
        (is (= ::listener/drain-timeout (:type (ex-data ex)))
            "stop! throws ::drain-timeout while blocked expiry completion remains")
        (is (false? (:completions-terminated? (ex-data ex)))))
      (let [stop-started (CountDownLatch. 1)
            interrupted-stop (promise)
            t (doto (Thread.
                     (fn []
                       (.countDown stop-started)
                       (let [ex (try
                                  (listener/stop! s {:stop-timeout-ms 2000})
                                  nil
                                  (catch clojure.lang.ExceptionInfo e e))]
                         (deliver interrupted-stop {:ex ex :flag (.isInterrupted (Thread/currentThread))}))))
                (.start))]
        (is (.await stop-started 1 TimeUnit/SECONDS))
        (Thread/sleep 30)
        (.interrupt t)
        (.join t 2000)
        (let [{:keys [ex flag]} (deref interrupted-stop 2000 nil)]
          (is (= ::listener/drain-timeout (:type (ex-data ex)))
              "interrupted stop! throws ::drain-timeout without discarding queued callbacks")
          (is (true? (:interrupted? (ex-data ex))))
          (is (false? (:completions-terminated? (ex-data ex))))
          (is (true? flag))))
      (.countDown release)
      (is (nil? (listener/stop! s {:stop-timeout-ms 2000}))
          "retrying stop! after releasing blocked completion drains all queued callbacks cleanly")
      (is (= 3 @completed) "every admitted expired connection ran on-expire with zero drops")
      (is (= 2 (.availablePermits ^Semaphore (:slots s))))
      (is (= 4 (.availablePermits ^Semaphore (:worker-slots s))))
      (is (= 3 (.availablePermits ^Semaphore (:completion-slots s))))
      (is (.isTerminated ^ThreadPoolExecutor (:completions s)))
      (is (.isTerminated ^ThreadPoolExecutor (:workers s)))
      (is (.isTerminated ^ScheduledExecutorService (:timer s)))
      (finally
        (.countDown release)
        (try (listener/stop! s {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

(deftest complete-write-detaches-channel-and-slot-before-stalled-outcome-callback
  (let [p (str (fs/path *dir* "detach-write.sock"))
        stall-1-entered (CountDownLatch. 1)
        stall-2-entered (CountDownLatch. 1)
        release (CountDownLatch. 1)
        calls (atom 0)
        outcomes (atom [])
        s (listener/start! p {:name                  "detach"
                              :serve                 (fn [conn]
                                                       (listener/next-frame! conn)
                                                       (let [n (swap! calls inc)]
                                                         (listener/write-encoded-outcome!
                                                          conn
                                                          (listener/encode-line {"n" n})
                                                          (constantly true)
                                                          (fn [outcome]
                                                            (swap! outcomes conj [n outcome])
                                                            (case n
                                                              1 (do (.countDown stall-1-entered)
                                                                    (await-uninterruptibly! release 5000))
                                                              2 (do (.countDown stall-2-entered)
                                                                    (await-uninterruptibly! release 5000))
                                                              nil)))))
                              :busy-answer           {"decision" "deny" "reason" "busy"}
                              :read-timeout-ms       200
                              :connection-timeout-ms 200
                              :max-line              4096
                              :max-connections       1
                              :max-workers           2
                              :stop-timeout-ms       60})]
    (try
      (let [r1 (with-open [ch (connect s)]
                 (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"1\"}\n" "UTF-8")))
                 (read-all ch))]
        (is (= {:n 1} (json/parse-string r1 true))
            "complete write closes channel with EOF before stalled outcome callback finishes")
        (is (.await stall-1-entered 1 TimeUnit/SECONDS))
        (is (= 1 (.availablePermits ^Semaphore (:slots s)))
            "admission permit released immediately on complete write")
        (is (empty? @(:open s)))
        (is (= 1 (.availablePermits ^Semaphore (:worker-slots s)))
            "one bounded worker permit remains held by stalled outcome callback"))
      (Thread/sleep 230)
      (let [r2 (with-open [ch (connect s)]
                 (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":\"2\"}\n" "UTF-8")))
                 (read-all ch))]
        (is (= {:n 2} (json/parse-string r2 true))
            "healthy replacement succeeds past original deadline before stalled callback is released")
        (is (.await stall-2-entered 1 TimeUnit/SECONDS))
        (is (= 1 (.availablePermits ^Semaphore (:slots s))))
        (is (= 0 (.availablePermits ^Semaphore (:worker-slots s)))))
      (let [busy (with-open [ch (connect s)]
                   (send-quietly! ch "{\"op\":\"3\"}\n")
                   (read-all ch))]
        (is (= {:decision "deny" :reason "busy"} (json/parse-string busy true))
            "saturating bounded workers with stalled callbacks fails closed as busy")
        (is (<= (.getPoolSize ^ThreadPoolExecutor (:workers s)) 2)))
      (let [ex (try
                 (listener/stop! s {:stop-timeout-ms 60})
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
        (is (= ::listener/drain-timeout (:type (ex-data ex)))
            "stop! throws ::drain-timeout while stalled outcome callbacks hold workers")
        (is (false? (:workers-terminated? (ex-data ex)))))
      (.countDown release)
      (is (nil? (listener/stop! s {:stop-timeout-ms 2000}))
          "retrying stop! after releasing stalled callbacks drains cleanly")
      (is (= 1 (.availablePermits ^Semaphore (:slots s)))
          "admission permit was released exactly once per connection, never double-released on worker exit")
      (is (= 2 (.availablePermits ^Semaphore (:worker-slots s))))
      (is (= [[1 :frame-written] [2 :frame-written]] @outcomes))
      (finally
        (.countDown release)
        (try (listener/stop! s {:stop-timeout-ms 2000}) (catch Exception _ nil))))))

(defn- create-stale-socket! [path]
  (with-open [_srv (doto (ServerSocketChannel/open StandardProtocolFamily/UNIX)
                     (.bind (UnixDomainSocketAddress/of ^String (str path))))])
  path)

(deftest start-refuses-non-sockets-and-active-listeners-and-recovers-stale-sockets
  (let [opts {:name "safe" :read-timeout-ms 1000 :max-line 1024 :max-connections 2
              :serve (fn [conn] (listener/answer! conn {:echo (listener/next-line! conn)}))}
        nf (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])
        no-attrs (into-array FileAttribute [])]
    (testing "regular file is refused without unlinking or modifying contents"
      (let [p (str (fs/path *dir* "regular.txt"))]
        (spit p "keep-me")
        (let [ex (try (listener/start! p opts) nil (catch clojure.lang.ExceptionInfo e e))]
          (is (= ::listener/unsafe-socket-path (:type (ex-data ex))))
          (is (Files/isRegularFile (Path/of p (into-array String [])) nf))
          (is (= "keep-me" (slurp p))))))

    (testing "symlinks (to regular file, to stale socket, and dangling) are refused without unlinking"
      (let [target-reg (fs/path *dir* "target.txt")
            target-stale (create-stale-socket! (fs/path *dir* "target-stale.sock"))
            sym-reg (fs/path *dir* "sym-reg.sock")
            sym-stale (fs/path *dir* "sym-stale.sock")
            sym-dangling (fs/path *dir* "sym-dangling.sock")]
        (spit (str target-reg) "target-data")
        (Files/createSymbolicLink sym-reg target-reg no-attrs)
        (Files/createSymbolicLink sym-stale target-stale no-attrs)
        (Files/createSymbolicLink sym-dangling (fs/path *dir* "nonexistent") no-attrs)
        (doseq [sym [sym-reg sym-stale sym-dangling]]
          (let [ex (try (listener/start! (str sym) opts) nil (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::listener/unsafe-socket-path (:type (ex-data ex))) (str sym))
            (is (Files/isSymbolicLink sym) (str "symlink preserved: " sym))))
        (is (= "target-data" (slurp (str target-reg))))
        (is (Files/exists target-stale nf))))

    (testing "directory and FIFO are refused without unlinking"
      (let [sub (fs/path *dir* "dir.sock")
            fifo (fs/path *dir* "pipe.sock")]
        (fs/create-dir sub)
        @(process/process ["mkfifo" (str fifo)])
        (doseq [p [sub fifo]]
          (let [ex (try (listener/start! (str p) opts) nil (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::listener/unsafe-socket-path (:type (ex-data ex))) (str p))
            (is (Files/exists p nf) (str "non-socket preserved: " p))))))

    (testing "active listener is preserved and refuses a second bind"
      (let [p (str (fs/path *dir* "active.sock"))
            first-srv (listener/start! p opts)]
        (try
          (let [ex (try (listener/start! p opts) nil (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::listener/socket-in-use (:type (ex-data ex)))))
          (with-open [ch (connect first-srv)]
            (.write ch (ByteBuffer/wrap (.getBytes "ping\n" "UTF-8")))
            (is (= {:echo "ping"} (read-answer ch))
                "original active listener still answers after refused second bind"))
          (finally
            (listener/stop! first-srv)))))

    (testing "stale unix socket recovers cleanly"
      (let [p (str (create-stale-socket! (fs/path *dir* "stale.sock")))
            srv (listener/start! p opts)]
        (try
          (with-open [ch (connect srv)]
            (.write ch (ByteBuffer/wrap (.getBytes "recovered\n" "UTF-8")))
            (is (= {:echo "recovered"} (read-answer ch))))
          (finally
            (listener/stop! srv)))
        (is (not (fs/exists? p)))))))

(deftest stop-and-failed-cleanup-never-remove-unrelated-path
  (let [opts {:name "owned" :read-timeout-ms 1000 :max-line 1024 :max-connections 1
              :serve (fn [conn] (listener/answer! conn {:ok (listener/next-line! conn)}))}
        p (str (fs/path *dir* "owned.sock"))
        path (Path/of p (into-array String []))
        nf (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])]
    (testing "stop! does not remove a regular file that replaced the socket path"
      (let [srv (listener/start! p opts)]
        (Files/deleteIfExists path)
        (spit p "replacement-file")
        (listener/stop! srv)
        (is (Files/isRegularFile path nf))
        (is (= "replacement-file" (slurp p)))
        (Files/deleteIfExists path)))

    (testing "stop! does not remove a newer listener's socket at the same path"
      (let [srv1 (listener/start! p opts)
            _ (Files/deleteIfExists path)
            srv2 (listener/start! p opts)]
        (try
          (listener/stop! srv1)
          (is (Files/exists path nf) "newer listener's socket survives older listener's stop!")
          (with-open [ch (connect srv2)]
            (.write ch (ByteBuffer/wrap (.getBytes "alive\n" "UTF-8")))
            (is (= {:ok "alive"} (read-answer ch))))
          (finally
            (listener/stop! srv2)))))

    (testing "delete-owned-socket! with nil key or mismatched key leaves regular file untouched"
      (spit p "unrelated")
      (listener/delete-owned-socket! path nil)
      (listener/delete-owned-socket! path :wrong-key)
      (is (= "unrelated" (slurp p))))

    (testing "cleanup-stale-socket! removes only verified stale sockets and preserves everything else"
      (let [stale (create-stale-socket! (fs/path *dir* "cleanup-stale.sock"))
            live-path (str (fs/path *dir* "cleanup-live.sock"))
            reg (fs/path *dir* "cleanup-reg.txt")
            sub (fs/path *dir* "cleanup-dir")
            sym (fs/path *dir* "cleanup-sym.sock")
            live-srv (listener/start! live-path (assoc opts :max-connections 2))]
        (try
          (spit (str reg) "keep-cleanup")
          (fs/create-dir sub)
          (Files/createSymbolicLink sym reg (into-array FileAttribute []))
          (is (= :removed (listener/cleanup-stale-socket! stale)))
          (is (not (Files/exists stale nf)))
          (is (= :absent (listener/cleanup-stale-socket! stale)))
          (is (= :preserved (listener/cleanup-stale-socket! (Path/of live-path (into-array String [])))))
          (is (= :preserved (listener/cleanup-stale-socket! reg)))
          (is (= :preserved (listener/cleanup-stale-socket! sub)))
          (is (= :preserved (listener/cleanup-stale-socket! sym)))
          (is (= "keep-cleanup" (slurp (str reg))))
          (is (Files/isDirectory sub nf))
          (is (Files/isSymbolicLink sym))
          (with-open [ch (connect live-srv)]
            (.write ch (ByteBuffer/wrap (.getBytes "still-live\n" "UTF-8")))
            (is (= {:ok "still-live"} (read-answer ch))))
          (finally
            (listener/stop! live-srv)))))))

(deftest reserve-admission-transfers-ownership-to-accept-and-settles-via-on-expire-and-on-close
  (let [permits (Semaphore. 2)
        make-res (fn []
                   (when (.tryAcquire permits)
                     (let [state (atom :reserved)]
                       {:take!    #(when (compare-and-set! state :reserved :owned)
                                     permits)
                        :release! #(when (compare-and-set! state :reserved :released)
                                     (.release permits)
                                     true)})))
        make-owner (fn [res]
                     (let [taken ((:take! res))]
                       (atom {:settled? false :slots taken})))
        settle-owner! (fn [owner kind]
                        (let [[before _] (swap-vals! owner
                                                     #(if (:settled? %)
                                                        %
                                                        {:settled? true :kind kind :slots nil}))]
                          (when-not (:settled? before)
                            (when-let [^Semaphore s (:slots before)]
                              (.release s))
                            kind)))
        settled (atom [])
        hold-expire (atom nil)
        p (str (fs/path *dir* "reserve-adm.sock"))
        s (listener/start! p {:name                  "adm"
                              :reserve-admission     make-res
                              :on-accept             #(assoc % :owner (make-owner (:admission-reservation %)))
                              :busy-answer           {"decision" "deny" "reason" "busy"}
                              :on-expire             (fn [{:keys [owner]}]
                                                       (if-let [hold-fn @hold-expire]
                                                         (hold-fn owner)
                                                         (when-let [k (settle-owner! owner :expired)]
                                                           (swap! settled conj k))))
                              :on-close              (fn [{:keys [owner]}]
                                                       (when-let [k (settle-owner! owner :closed)]
                                                         (swap! settled conj k)))
                              :read-timeout-ms       120
                              :connection-timeout-ms 120
                              :max-line              4096
                              :max-connections       2
                              :max-workers           4
                              :max-completions       1
                              :serve                 (fn [{:keys [owner] :as conn}]
                                                       (let [frame (listener/next-frame! conn)]
                                                         (when (bytes? frame)
                                                           (when-let [k (settle-owner! owner :served)]
                                                             (swap! settled conj k))
                                                           (listener/answer! conn {:ok true}))))})]
    (try
      (testing "complete write settles via serve and never invokes on-close or on-expire"
        (with-open [ch (connect s)]
          (.write ch (ByteBuffer/wrap (.getBytes "hi\n" "UTF-8")))
          (is (= {:ok true} (read-answer ch))))
        (is (= 2 (.availablePermits permits)))
        (is (= [:served] @settled)))

      (testing "expired connection settles via on-expire on completion pool"
        (with-open [ch (connect s)]
          (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
          (is (= "" (read-all ch))))
        (await-until! #(and (= 2 (.availablePermits permits))
                            (= 2 (.availablePermits ^Semaphore (:slots s)))
                            (= 4 (.availablePermits ^Semaphore (:worker-slots s)))
                            (= 3 (.availablePermits ^Semaphore (:completion-slots s)))
                            (= [:served :expired] @settled))
                      1000)
        (is (= 2 (.availablePermits permits)))
        (is (= 2 (.availablePermits ^Semaphore (:slots s))))
        (is (= 4 (.availablePermits ^Semaphore (:worker-slots s))))
        (is (= 3 (.availablePermits ^Semaphore (:completion-slots s))))
        (is (= [:served :expired] @settled)))

      (testing "held owner reservation stays held across on-expire exit and saturates admission before accept"
        (let [held-owners (atom [])]
          (reset! hold-expire #(swap! held-owners conj %))
          (dotimes [_ 2]
            (with-open [ch (connect s)]
              (.write ch (ByteBuffer/wrap (.getBytes "{\"op\":" "UTF-8")))
              (is (= "" (read-all ch)))))
          (await-until! #(and (= 2 (count @held-owners))
                              (= 2 (.availablePermits ^Semaphore (:slots s)))
                              (= 4 (.availablePermits ^Semaphore (:worker-slots s)))
                              (= 3 (.availablePermits ^Semaphore (:completion-slots s))))
                        1000)
          (is (= 2 (count @held-owners)))
          (is (= 0 (.availablePermits permits))
              "listener completion cleanup never steals an owner-held reservation")
          (is (= {:decision "deny" :reason "busy"}
                 (with-open [ch (connect s)]
                   (read-answer ch)))
              "saturated admission reservation fails closed as busy before admission")
          (is (= 2 (.availablePermits ^Semaphore (:slots s))))
          (is (= 4 (.availablePermits ^Semaphore (:worker-slots s))))
          (is (= 3 (.availablePermits ^Semaphore (:completion-slots s))))
          (doseq [o @held-owners]
            (settle-owner! o :released))
          (reset! hold-expire nil)))

      (testing "idle open connections closed by stop! settle via on-close before stop! returns"
        (let [idle-1 (connect s)
              idle-2 (connect s)]
          (try
            (loop [n 100]
              (when (and (pos? n) (pos? (.availablePermits permits)))
                (Thread/sleep 10)
                (recur (dec n))))
            (is (= 0 (.availablePermits permits)))
            (listener/stop! s)
            (is (= 2 (.availablePermits permits)))
            (is (= [:served :expired :closed :closed] @settled))
            (finally
              (.close idle-1)
              (.close idle-2)))))
      (finally
        (try (listener/stop! s) (catch Exception _ nil)))))

  (testing "pre-accept failure releases raw admission reservation without invoking on-close and keeps serving"
    (let [permits (Semaphore. 1)
          on-close-calls (atom 0)
          fail-first? (atom true)
          p (str (fs/path *dir* "reserve-pre-accept-fail.sock"))
          s (listener/start! p {:name                  "pre-fail"
                                :reserve-admission     (fn []
                                                         (when (.tryAcquire permits)
                                                           (let [st (atom :reserved)]
                                                             {:release! #(when (compare-and-set! st :reserved :released)
                                                                           (.release permits)
                                                                           true)})))
                                :on-accept             (fn [conn]
                                                         (if (compare-and-set! fail-first? true false)
                                                           (throw (ex-info "boom" {}))
                                                           conn))
                                :on-close              (fn [{:keys [admission-reservation]}]
                                                         (swap! on-close-calls inc)
                                                         (when admission-reservation
                                                           ((:release! admission-reservation))))
                                :read-timeout-ms       200
                                :connection-timeout-ms 200
                                :max-line              1024
                                :max-connections       1
                                :serve                 (fn [conn]
                                                         (let [frame (listener/next-frame! conn)]
                                                           (when (bytes? frame)
                                                             (when-let [res (:admission-reservation conn)]
                                                               ((:release! res)))
                                                             (listener/answer! conn {:ok true}))))})]
      (try
        (with-open [ch (connect s)]
          (is (= "" (read-all ch))))
        (await-until! #(and (= 1 (.availablePermits permits))
                            (= 1 (.availablePermits ^Semaphore (:slots s)))
                            (= (:max-workers s) (.availablePermits ^Semaphore (:worker-slots s)))
                            (= (:completion-capacity s) (.availablePermits ^Semaphore (:completion-slots s))))
                      1000)
        (is (= 1 (.availablePermits permits)))
        (is (= 1 (.availablePermits ^Semaphore (:slots s))))
        (is (= (:max-workers s) (.availablePermits ^Semaphore (:worker-slots s))))
        (is (= (:completion-capacity s) (.availablePermits ^Semaphore (:completion-slots s))))
        (is (zero? @on-close-calls))
        (with-open [ch (connect s)]
          (.write ch (ByteBuffer/wrap (.getBytes "ok\n" "UTF-8")))
          (is (= {:ok true} (read-answer ch))))
        (is (= 1 (.availablePermits permits)))
        (finally
          (listener/stop! s)))))

  (testing "blocked on-close during stop! signals drain-timeout and preserves queued close callbacks until retry"
    (let [entered (CountDownLatch. 1)
          release (CountDownLatch. 1)
          closed (atom 0)
          p (str (fs/path *dir* "close-drain-retry.sock"))
          s (listener/start! p {:name                  "close-drain"
                                :on-close              (fn [_]
                                                         (.countDown entered)
                                                         (await-uninterruptibly! release 5000)
                                                         (swap! closed inc))
                                :read-timeout-ms       2000
                                :connection-timeout-ms 2000
                                :max-line              1024
                                :max-connections       2
                                :max-workers           2
                                :max-completions       1
                                :stop-timeout-ms       60
                                :serve                 (fn [conn] (listener/next-frame! conn))})
          c1 (connect s)
          c2 (connect s)]
      (try
        (loop [n 100]
          (when (and (pos? n) (< (count @(:open s)) 2))
            (Thread/sleep 10)
            (recur (dec n))))
        (let [ex (try (listener/stop! s {:stop-timeout-ms 60}) nil
                      (catch clojure.lang.ExceptionInfo e e))]
          (is (.await entered 2 TimeUnit/SECONDS))
          (is (= ::listener/drain-timeout (:type (ex-data ex))))
          (is (true? (:workers-terminated? (ex-data ex))))
          (is (false? (:completions-terminated? (ex-data ex)))))
        (.countDown release)
        (is (nil? (listener/stop! s {:stop-timeout-ms 2000})))
        (is (= 2 @closed))
        (finally
          (.countDown release)
          (.close c1)
          (.close c2)
          (try (listener/stop! s {:stop-timeout-ms 2000}) (catch Exception _ nil)))))))
