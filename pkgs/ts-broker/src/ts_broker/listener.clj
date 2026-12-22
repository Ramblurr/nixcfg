(ns ts-broker.listener
  "A bounded unix socket listener for line protocols.

  The listener binds a socket file with mode 0660, serves at most a fixed
  number of connections at once and closes the others at once. Each
  request line must arrive whole within the read timeout and fit the line
  limit. [[stop!]] closes the open connections and removes the socket
  file, so a new listener can start on the same path."
  (:require
   [cheshire.core :as json])
  (:import
   [java.io BufferedInputStream ByteArrayOutputStream InputStream OutputStream]
   [java.net StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio.channels Channels ClosedChannelException ServerSocketChannel SocketChannel]
   [java.nio.charset StandardCharsets]
   [java.nio.file Files Path]
   [java.nio.file.attribute PosixFilePermissions]
   [java.util.concurrent Executors ScheduledExecutorService Semaphore TimeUnit]
   [jdk.net ExtendedSocketOptions]))

(defn log!
  "Prints `message` on stderr after the listener's name."
  [{:keys [name]} & message]
  (binding [*out* *err*]
    (apply println (str name ":") message)))

(def ^:private principal-re #"UnixDomainPrincipal\[user=([^,\]\s]+), group=([^,\]\s]+)\]")

(defn principal-user
  "Returns the user of the text of a `UnixDomainPrincipal`, or nil when the
  text has another shape. Babashka refuses the principal's `user` method."
  [s]
  (second (re-matches principal-re (str s))))

(defn peer-user
  "Returns the user name of the peer process of `ch` from `SO_PEERCRED`,
  or nil when it cannot be read."
  [^SocketChannel ch]
  (try
    (principal-user (.getOption ch ExtendedSocketOptions/SO_PEERCRED))
    (catch Exception _ nil)))

(defn- read-line!
  [^InputStream in limit]
  (let [buf (ByteArrayOutputStream.)]
    (loop []
      (let [b (.read in)]
        (cond
          (= -1 b) (when (pos? (.size buf)) ::unterminated)
          (= 10 b) (.toByteArray buf)
          (>= (.size buf) limit) ::too-long
          :else (do (.write buf b) (recur)))))))

(defn- close-channel!
  [^SocketChannel ch]
  (try (.shutdownOutput ch) (catch Exception _ nil))
  (try (.shutdownInput ch) (catch Exception _ nil))
  (try (.close ch) (catch Exception _ nil)))

(defn next-line!
  "Returns the next request line of `conn` without its newline, nil at the
  end of the stream, `::unterminated` when the stream ends inside a line,
  or `::too-long` once the line passes the limit. Closes the connection
  when the line does not arrive within the read timeout."
  [{:keys [^SocketChannel channel in ^ScheduledExecutorService timer read-timeout-ms max-line stopped]}]
  (let [timed-out (volatile! false)
        deadline (.schedule timer
                            ^Runnable #(do (vreset! timed-out true)
                                           (close-channel! channel))
                            (long read-timeout-ms) TimeUnit/MILLISECONDS)]
    (try
      (let [line (read-line! in max-line)]
        (when (or @timed-out (and stopped @stopped))
          (throw (ClosedChannelException.)))
        (if (bytes? line) (String. ^bytes line StandardCharsets/UTF_8) line))
      (finally
        (.cancel deadline false)))))

(defn next-frame!
  "Returns the bytes of the one line of `conn` without its newline, or
  the outcomes of [[next-line!]]. The read timeout counts from the
  connection's accept, so time spent before this call, such as reading
  the peer, comes out of it. When the line does not arrive in time,
  stops reading and returns `::timeout`; the connection stays open for an
  answer."
  [{:keys [^SocketChannel channel in ^ScheduledExecutorService timer read-timeout-ms max-line accepted-at stopped]}]
  (let [left-ns (- (* (long read-timeout-ms) 1000000) (- (System/nanoTime) accepted-at))
        late (volatile! false)]
    (if-not (pos? left-ns)
      ::timeout
      (let [deadline (.schedule timer
                                ^Runnable #(do (vreset! late true)
                                               (try (.shutdownInput channel) (catch Exception _ nil)))
                                (long left-ns) TimeUnit/NANOSECONDS)]
        (try
          (let [frame (read-line! in max-line)]
            (when (and stopped @stopped)
              (throw (ClosedChannelException.)))
            (if @late ::timeout frame))
          (finally
            (.cancel deadline false)))))))

(defn answer!
  "Writes `response` to `conn` as one JSON line."
  [{:keys [^OutputStream out]} response]
  (.write out (.getBytes (str (json/generate-string response) "\n") StandardCharsets/UTF_8))
  (.flush out))

(defn- serve-connection [{:keys [serve] :as listener} ^SocketChannel ch accepted-at]
  (try
    (with-open [ch ch
                in (BufferedInputStream. (Channels/newInputStream ch))
                out (Channels/newOutputStream ch)]
      (serve (assoc listener :channel ch :in in :out out :accepted-at accepted-at)))
    (catch Exception e
      (log! listener "connection closed:" (.getSimpleName (class e))))))

(defn- accept-loop [{:keys [^Semaphore slots open stopped] :as listener} ^ServerSocketChannel channel]
  (loop []
    (when-let [ch (try (.accept channel) (catch Exception _ nil))]
      (cond
        @stopped
        (close-channel! ch)

        (.tryAcquire slots)
        (let [accepted-at (System/nanoTime)]
          (swap! open conj ch)
          (try
            (future
              (try
                (serve-connection listener ch accepted-at)
                (finally
                  (swap! open disj ch)
                  (.release slots))))
            (catch Throwable t
              (swap! open disj ch)
              (.release slots)
              (.close ch)
              (throw t))))

        :else
        (with-open [ch ch]
          (log! listener "refused a connection: too many open")
          (when-let [response (:busy-answer listener)]
            (try
              (answer! {:out (Channels/newOutputStream ch)} response)
              (catch Exception _ nil)))))
      (recur))))

(defn start!
  "Listens on the unix socket at `path` and calls `serve` with each
  connection on its own thread. Replaces a stale socket file and sets the
  file's mode to 0660. Returns a listener for [[stop!]].

  `serve` takes a connection for [[next-line!]] and [[answer!]], with
  `:channel` and the options below. The listener closes the connection
  when `serve` returns.

  | key                | description |
  |--------------------|-------------|
  | `:name`            | Name in log lines and the accept thread |
  | `:serve`           | Function of one connection |
  | `:read-timeout-ms` | Time for one request line to arrive, counted from accept by [[next-frame!]] |
  | `:max-line`        | Longest request line in bytes |
  | `:max-connections` | Connections served at once |
  | `:busy-answer`     | Response written to a connection over the limit before it closes, or nil |"
  [path {:keys [name max-connections] :as opts}]
  (let [p (Path/of path (into-array String []))
        _ (Files/deleteIfExists p)
        channel (doto (ServerSocketChannel/open StandardProtocolFamily/UNIX)
                  (.bind (UnixDomainSocketAddress/of p)))
        listener (assoc opts
                        :timer (Executors/newSingleThreadScheduledExecutor)
                        :slots (Semaphore. max-connections)
                        :open (atom #{})
                        :stopped (atom false))]
    (Files/setPosixFilePermissions p (PosixFilePermissions/fromString "rw-rw----"))
    (assoc listener
           :channel channel
           :path    p
           :thread  (doto (Thread. #(accept-loop listener channel) (str "ts-broker-" name))
                      (.setDaemon true)
                      (.start)))))

(defn stop!
  "Stops accepting, closes the open connections and removes the socket
  file."
  [{:keys [^ServerSocketChannel channel ^Path path ^ScheduledExecutorService timer open stopped ^Thread thread]}]
  (reset! stopped true)
  (.close channel)
  (.join thread 1000)
  (doseq [^SocketChannel ch @open]
    (close-channel! ch))
  (.shutdownNow timer)
  (Files/deleteIfExists path)
  nil)
