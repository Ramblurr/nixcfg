(ns ts-broker.listener
  "A bounded unix socket listener for line protocols.

  The listener binds a socket file with mode 0660, serves at most
  `:max-connections` live connections at once on a bounded worker pool
  of `:max-workers` threads, and refuses excess connections at once
  without queueing. Each request line must arrive whole within the read
  timeout and fit the line limit. When `:connection-timeout-ms` is set,
  one monotonic accept budget covers dispatch, peer lookup, reading,
  handling, serialization, writing and channel close. Expired
  connections release their live connection permit once at expiry or
  after a complete budgeted write while uninterruptible leftover work or
  stalled delivery bookkeeping holds its worker thread until exit; if
  repeated leftovers saturate all `:max-workers` threads, new
  connections fail closed as busy rather than spawning unbounded
  workers. Expiry callbacks (`:on-expire` and `:on-timeout`) run on a
  separate bounded completion pool so blocked callbacks or logging
  cannot stall the shared deadline timer. Before admitting a connection
  on a listener with expiry callbacks, the accept loop reserves one
  bounded completion slot matching the completion pool's queue capacity;
  if saturated, new connections fail closed as busy rather than
  admitting work whose expiry callback could be dropped. Completed
  writes and unexpired exits release their completion reservation
  immediately; expired connections transfer their reservation to the
  completion task until it finishes. [[stop!]] stops accepting, closes
  open connections, drains timers and workers, then gracefully drains
  all queued and running expiry completions without discarding queued
  callbacks, and removes the socket file; it throws `::drain-timeout` if
  active or queued work remains so callers do not tear down shared
  resources before draining."
  (:require
   [cheshire.core :as json])
  (:import
   [java.io BufferedInputStream ByteArrayOutputStream InputStream OutputStream]
   [java.net ConnectException StandardProtocolFamily UnixDomainSocketAddress]
   [java.nio ByteBuffer]
   [java.nio.channels Channels ClosedChannelException SelectionKey Selector ServerSocketChannel SocketChannel]
   [java.nio.charset StandardCharsets]
   [java.nio.file Files LinkOption NoSuchFileException Path]
   [java.nio.file.attribute BasicFileAttributes PosixFilePermissions]
   [java.util.concurrent ArrayBlockingQueue ScheduledExecutorService ScheduledFuture ScheduledThreadPoolExecutor Semaphore ThreadFactory ThreadPoolExecutor TimeUnit]
   [java.util.concurrent.atomic AtomicInteger]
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

(defn- close-channel! [^SocketChannel ch]
  (try (.shutdownOutput ch) (catch Exception _ nil))
  (try (.shutdownInput ch) (catch Exception _ nil))
  (try (.close ch) (catch Exception _ nil)))

(defn encode-line
  "Encodes `response` as one UTF-8 JSON line with its trailing newline.
  Returns `response` unchanged when it is already a byte array."
  ^bytes [response]
  (if (bytes? response)
    response
    (.getBytes (str (json/generate-string response) "\n") StandardCharsets/UTF_8)))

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

(defn remaining-ns
  "Returns the monotonic nanoseconds left before `conn`'s connection
  deadline, or nil when the listener sets no `:connection-timeout-ms`."
  [{:keys [deadline-ns]}]
  (when (some? deadline-ns)
    (- (long deadline-ns) (System/nanoTime))))

(defn stopped?
  "Returns true when `conn`'s listener is stopping."
  [{:keys [stopping]}]
  (boolean (and stopping @stopping)))

(defn- budget-expired? [conn]
  (when-let [left (remaining-ns conn)]
    (not (pos? (long left)))))

(defn expired?
  "Returns true when `conn`'s monotonic budget has elapsed or its state
  is `:timed-out` or `:stopped`."
  [{:keys [state] :as conn}]
  (boolean (or (budget-expired? conn)
               (stopped? conn)
               (and state (#{:timed-out :stopped} (:phase @state))))))

(defn- transition!
  "Atomically moves `conn`'s phase from a member of `allowed` to `to`
  when `allow?` returns truthy. Returns the previous phase, or nil."
  [{:keys [state]} allowed to allow?]
  (let [prev (volatile! nil)]
    (swap! state (fn [{:keys [phase] :as s}]
                   (if (and (contains? allowed phase) (allow?))
                     (do (vreset! prev phase) (assoc s :phase to))
                     (do (vreset! prev nil) s))))
    @prev))

(defn- release-slot! [{:keys [slot-released open channel ^Semaphore slots]}]
  (when (compare-and-set! slot-released false true)
    (swap! open disj channel)
    (.release slots)))

(defn- release-worker-slot! [{:keys [worker-released ^Semaphore worker-slots]}]
  (when (compare-and-set! worker-released false true)
    (.release worker-slots)))

(defn- worker-start! [{:keys [state]} ^Thread t]
  (locking state
    (let [started (volatile! false)]
      (swap! state (fn [{:keys [worker-state] :as s}]
                     (if (= :queued worker-state)
                       (do (vreset! started true)
                           (assoc s :worker-state :running :worker-thread t))
                       (do (vreset! started false) s))))
      @started)))

(defn- abort-queued-worker! [{:keys [state ^ThreadPoolExecutor workers] :as conn}]
  (let [aborted (volatile! false)
        runnable (volatile! nil)]
    (locking state
      (swap! state (fn [{:keys [worker-state] :as s}]
                     (if (= :queued worker-state)
                       (do (vreset! aborted true)
                           (vreset! runnable (:runnable s))
                           (assoc s :worker-state :aborted))
                       (do (vreset! aborted false) s)))))
    (when @aborted
      (when-let [^Runnable r @runnable]
        (.remove workers r))
      (release-worker-slot! conn)
      true)))

(defn- interrupt-worker! [{:keys [state]}]
  (locking state
    (let [{:keys [worker-state ^Thread worker-thread]} @state]
      (when (and (= :running worker-state) worker-thread)
        (.interrupt worker-thread)))))

(defn- worker-finish! [{:keys [state ^ThreadPoolExecutor workers] :as conn}]
  (locking state
    (swap! state assoc :worker-state :done :worker-thread nil)
    (when-not (.isShutdown workers)
      (Thread/interrupted)))
  (release-worker-slot! conn))

(defn- cancel-timers! [{:keys [state]}]
  (let [{:keys [^ScheduledFuture watchdog]} @state]
    (when watchdog (.cancel watchdog false))))

(defn- detach-connection! [{:keys [^SocketChannel channel] :as conn}]
  (cancel-timers! conn)
  (close-channel! channel)
  (release-slot! conn))

(defn write-nonblocking!
  "Attempts one nonblocking write of pre-encoded `data` to `ch`. Returns
  `:frame-written` when every byte is handed to the local socket send
  buffer, or `:unknown` on partial write, backpressure, or I/O error."
  [^SocketChannel ch ^bytes data]
  (try
    (.configureBlocking ch false)
    (let [buf (ByteBuffer/wrap data)]
      (.write ch buf)
      (if (.hasRemaining buf) :unknown :frame-written))
    (catch Exception _
      :unknown)))

(defn- release-admission! [{:keys [admission-reservation]}]
  (when-let [release! (:release! admission-reservation)]
    (release!)))

(defn- release-dispatched-completion! [{:keys [state ^Semaphore completion-slots]}]
  (when completion-slots
    (let [[before after]
          (swap-vals! state
                      (fn [s]
                        (if (= :dispatched (:completion s))
                          (assoc s :completion :released)
                          s)))]
      (when (and (= :dispatched (:completion before))
                 (= :released (:completion after)))
        (.release completion-slots)))))

(defn- run-close-completion!
  [{:keys [on-close] :as conn} prev]
  (try
    (when on-close
      (try
        (on-close (assoc conn :closed-phase prev))
        (catch Throwable _ nil)))
    (finally
      (release-dispatched-completion! conn))))

(defn- dispatch-close-completion!
  [{:keys [^ThreadPoolExecutor completions] :as conn} prev]
  (try
    (.execute completions
              ^Runnable #(run-close-completion! conn prev))
    (catch Throwable t
      (release-dispatched-completion! conn)
      (throw t))))

(defn- close-unexpired!
  "Atomically closes an unexpired `conn` to `:closed`, transferring any
  reserved completion slot to `:on-close` on the bounded completion pool
  or releasing it when no `:on-close` callback is set."
  [{:keys [state ^Semaphore completion-slots completions on-close] :as conn}]
  (let [[before after]
        (swap-vals! state
                    (fn [{:keys [phase completion] :as s}]
                      (if (contains? #{:done :timed-out :closed} phase)
                        s
                        (let [dispatch? (boolean (and completions on-close))]
                          (cond-> (assoc s :phase :closed)
                            (and (= :reserved completion) dispatch?) (assoc :completion :dispatched)
                            (and (= :reserved completion) (not dispatch?)) (assoc :completion :released))))))]
    (when (and (not= :closed (:phase before))
               (= :closed (:phase after)))
      (let [dispatch? (= :dispatched (:completion after))]
        (when (and completion-slots
                   (= :reserved (:completion before))
                   (= :released (:completion after)))
          (.release completion-slots))
        (when dispatch?
          (dispatch-close-completion! conn (:phase before)))))))

(defn- complete-write!
  "Atomically moves `conn` from `:writing` to `:done` when `allow?`
  returns truthy, releasing any reserved completion permit once because
  a `:done` connection can never expire or close unexpired."
  [{:keys [state ^Semaphore completion-slots]} allow?]
  (let [[before after]
        (swap-vals! state
                    (fn [{:keys [phase completion] :as s}]
                      (if (and (= :writing phase) (allow?))
                        (cond-> (assoc s :phase :done)
                          (= :reserved completion) (assoc :completion :released))
                        s)))]
    (when (and (= :writing (:phase before))
               (= :done (:phase after)))
      (when (and completion-slots
                 (= :reserved (:completion before))
                 (= :released (:completion after)))
        (.release completion-slots))
      true)))

(defn- claim-expiry!
  [{:keys [state completions on-timeout on-expire] :as conn}]
  (let [[before after]
        (swap-vals! state
                    (fn [{:keys [phase completion] :as s}]
                      (if (and (contains? #{:queued :open :authorizing :encoding :refusing :writing} phase)
                               (not (stopped? conn)))
                        (let [run-timeout? (boolean (and on-timeout
                                                         (contains? #{:queued :open :authorizing :encoding} phase)))
                              dispatch? (boolean (and completions (or run-timeout? on-expire)))]
                          (cond-> (assoc s :phase :timed-out)
                            (and (= :reserved completion) dispatch?) (assoc :completion :dispatched)
                            (and (= :reserved completion) (not dispatch?)) (assoc :completion :released)))
                        s)))]
    (when (and (not= :timed-out (:phase before))
               (= :timed-out (:phase after)))
      (let [prev (:phase before)]
        {:prev                prev
         :run-timeout?        (boolean (and on-timeout
                                            (contains? #{:queued :open :authorizing :encoding} prev)))
         :dispatch?           (= :dispatched (:completion after))
         :release-completion? (and (= :reserved (:completion before))
                                   (= :released (:completion after)))}))))

(defn- run-expiry-completion!
  [{:keys [^SocketChannel channel on-timeout on-expire timeout-written] :as conn} prev run-timeout? interrupt-worker?]
  (try
    (when run-timeout?
      (try
        (try
          (when-let [response (on-timeout (assoc conn :timed-out-phase prev))]
            (write-nonblocking! channel (encode-line response)))
          (catch Throwable _ nil))
        (finally
          (close-channel! channel)
          (when timeout-written (deliver timeout-written true))
          (when interrupt-worker?
            (interrupt-worker! conn)))))
    (when on-expire
      (try
        (on-expire (assoc conn :timed-out-phase prev))
        (catch Throwable _ nil)))
    (finally
      (release-dispatched-completion! conn))))

(defn- dispatch-expiry-completion!
  [{:keys [^ThreadPoolExecutor completions ^SocketChannel channel timeout-written] :as conn}
   prev run-timeout? interrupt-worker?]
  (try
    (.execute completions
              ^Runnable #(run-expiry-completion! conn prev run-timeout? interrupt-worker?))
    (catch Throwable t
      (when run-timeout?
        (close-channel! channel)
        (when timeout-written (deliver timeout-written true))
        (when interrupt-worker?
          (interrupt-worker! conn)))
      (release-dispatched-completion! conn)
      (throw t))))

(defn- expire-connection!
  [{:keys [^SocketChannel channel ^Semaphore completion-slots timeout-written] :as conn} interrupt-worker?]
  (when-let [{:keys [prev run-timeout? dispatch? release-completion?]} (claim-expiry! conn)]
    (let [aborted? (abort-queued-worker! conn)
          should-interrupt? (and (not aborted?) interrupt-worker?)]
      (release-slot! conn)
      (when (and release-completion? completion-slots)
        (.release completion-slots))
      (if run-timeout?
        (try (.shutdownInput channel) (catch Exception _ nil))
        (do (close-channel! channel)
            (when timeout-written (deliver timeout-written true))
            (when should-interrupt?
              (interrupt-worker! conn))))
      (when dispatch?
        (dispatch-expiry-completion! conn prev run-timeout? (and run-timeout? should-interrupt?)))
      true)))

(defn expire!
  "Ends `conn` as timed out when it has not already written or closed.
  Idempotent across the handler thread and the deadline watchdog."
  [conn]
  (expire-connection! conn false))

(defn- claim! [conn allowed to]
  (transition! conn allowed to #(not (or (budget-expired? conn) (stopped? conn)))))

(defn claim-refusal!
  "Claims pre-authorize refusal ownership on `conn` before auditing or
  answering. Returns truthy when claimed, or nil if expired or stopped."
  [conn]
  (claim! conn #{:open} :refusing))

(defn claim-authorize!
  "Claims authorization ownership on `conn` before calling into the
  authorization core. Returns truthy when claimed, or nil if expired or
  stopped."
  [conn]
  (claim! conn #{:open} :authorizing))

(defn claim-encode!
  "Moves `conn` from authorization to response encoding. Returns truthy
  when claimed, or nil if expired or stopped."
  [conn]
  (claim! conn #{:authorizing} :encoding))

(defn- budget-ok? [conn]
  (and (not (stopped? conn))
       (not (budget-expired? conn))))

(defn- transition-budget-ok? [conn allow?]
  (and (budget-ok? conn)
       (allow?)
       (budget-ok? conn)))

(defn- write-remaining-ns [conn allow?]
  (when (and (budget-ok? conn)
             (= :writing (:phase @(:state conn)))
             (allow?)
             (not (stopped? conn))
             (= :writing (:phase @(:state conn))))
    (let [left-ns (remaining-ns conn)]
      (when (and (some? left-ns) (pos? (long left-ns)))
        (long left-ns)))))

(defn- write-channel!
  [{:keys [^SocketChannel channel] :as conn} ^bytes data allow?]
  (let [buf (ByteBuffer/wrap data)
        sel-v (volatile! nil)]
    (if-not (and (budget-ok? conn) (= :writing (:phase @(:state conn))))
      false
      (try
        (.configureBlocking channel false)
        (loop []
          (cond
            (not (.hasRemaining buf))
            true

            (not (write-remaining-ns conn allow?))
            false

            :else
            (do
              (swap! (:state conn) assoc :write-attempted true)
              (let [n (.write channel buf)]
                (cond
                  (not (.hasRemaining buf))
                  true

                  (pos? n)
                  (recur)

                  :else
                  (if-let [left-ns (write-remaining-ns conn allow?)]
                    (let [^Selector sel (or @sel-v
                                            (let [s (Selector/open)]
                                              (.register channel s SelectionKey/OP_WRITE)
                                              (vreset! sel-v s)))]
                      (.select sel (long (max 1 (quot (+ (long left-ns) 999999) 1000000))))
                      (.clear (.selectedKeys sel))
                      (recur))
                    false))))))
        (catch Exception _
          false)
        (finally
          (when-let [^Selector sel @sel-v]
            (try (.close sel) (catch Exception _ nil))))))))

(defn write-encoded-outcome!
  "Writes pre-encoded `data` to `conn` while its monotonic budget holds
  and `allow?` returns truthy, distinguishing local delivery outcomes:

  - `:frame-written`: every byte was handed to the local kernel socket
    send buffer and the local `:writing -> :done` transition succeeded
    within budget while `allow?` held.
  - `:not-started`: no socket write was attempted because the deadline
    elapsed, shutdown intervened, `allow?` returned falsy, or the phase
    already left writable states before any write call.
  - `:unknown`: a socket write was attempted and then failed, stalled,
    wrote partially, or lost `:writing -> :done`.

  On a budgeted connection (`:connection-timeout-ms`), detaches the
  connection (cancels timers, closes the channel, and releases the
  admission permit once) before invoking `on-outcome`, so stalled
  bookkeeping cannot hold the socket or admission slot."
  ([conn ^bytes data] (write-encoded-outcome! conn data (constantly true) nil))
  ([conn ^bytes data allow?] (write-encoded-outcome! conn data allow? nil))
  ([{:keys [^OutputStream out state deadline-ns] :as conn} ^bytes data allow? on-outcome]
   (if (and state deadline-ns)
     (if (transition! conn #{:open :authorizing :encoding :refusing} :writing
                      #(transition-budget-ok? conn allow?))
       (let [wrote? (try
                      (write-channel! conn data allow?)
                      (catch InterruptedException _
                        (.interrupt (Thread/currentThread))
                        false))
             done? (and wrote?
                        (boolean
                         (complete-write! conn #(transition-budget-ok? conn allow?))))]
         (if done?
           (do (detach-connection! conn)
               (when on-outcome (on-outcome :frame-written))
               :frame-written)
           (let [outcome (if (or wrote? (boolean (:write-attempted @state))) :unknown :not-started)]
             (detach-connection! conn)
             (when (budget-expired? conn)
               (expire-connection! conn false))
             (when on-outcome (on-outcome outcome))
             outcome)))
       (do (if (and (:on-timeout conn) (= :timed-out (:phase @state)))
             (do (cancel-timers! conn)
                 (release-slot! conn))
             (detach-connection! conn))
           (when on-outcome (on-outcome :not-started))
           :not-started))
     (do (.write out data)
         (.flush out)
         (when on-outcome (on-outcome :frame-written))
         :frame-written))))

(defn write-encoded!
  "Writes pre-encoded `data` to `conn` while its monotonic budget holds
  and `allow?` returns truthy.

  On a budgeted connection (`:connection-timeout-ms`), checks listener
  stop state, remaining monotonic time, and `allow?`, then re-checks
  stop state, phase, and remaining monotonic time after `allow?` returns
  before entering `:writing`, immediately before each nonblocking write
  or selector wait, and when claiming `:writing -> :done`. Returns true
  only when [[write-encoded-outcome!]] returns `:frame-written`."
  ([conn ^bytes data] (write-encoded! conn data (constantly true)))
  ([conn ^bytes data allow?]
   (= :frame-written (write-encoded-outcome! conn data allow?))))

(defn next-line!
  "Returns the next request line of `conn` without its newline, nil at the
  end of the stream, `::unterminated` when the stream ends inside a line,
  or `::too-long` once the line passes the limit. Closes the connection
  when the line does not arrive within the read timeout."
  [{:keys [^SocketChannel channel in ^ScheduledExecutorService timer read-timeout-ms max-line] :as conn}]
  (when (stopped? conn)
    (throw (ClosedChannelException.)))
  (let [timed-out (volatile! false)
        deadline (.schedule timer
                            ^Runnable #(do (vreset! timed-out true)
                                           (close-channel! channel))
                            (long read-timeout-ms) TimeUnit/MILLISECONDS)]
    (try
      (let [line (read-line! in max-line)]
        (when (or @timed-out (stopped? conn))
          (throw (ClosedChannelException.)))
        (if (bytes? line) (String. ^bytes line StandardCharsets/UTF_8) line))
      (finally
        (.cancel deadline false)))))

(defn next-frame!
  "Returns the bytes of the one line of `conn` without its newline, or
  the outcomes of [[next-line!]]. The read timeout counts from the
  connection's accept, so time spent before this call, such as dispatch
  or reading the peer, comes out of it. When the line does not arrive in
  time, stops reading and returns `::timeout`; the connection stays open
  for an answer unless a connection-wide `:connection-timeout-ms`
  watchdog closes it."
  [{:keys [^SocketChannel channel in ^ScheduledExecutorService timer read-timeout-ms max-line accepted-at deadline-ns] :as conn}]
  (when (stopped? conn)
    (throw (ClosedChannelException.)))
  (let [read-left (- (* (long read-timeout-ms) 1000000) (- (System/nanoTime) (long accepted-at)))
        conn-left (remaining-ns conn)
        left-ns (if (some? conn-left) (min read-left (long conn-left)) read-left)]
    (if-not (pos? left-ns)
      ::timeout
      (if (and (some? deadline-ns) (<= (long conn-left) read-left))
        (let [frame (read-line! in max-line)]
          (when (stopped? conn)
            (throw (ClosedChannelException.)))
          (if (expired? conn) ::timeout frame))
        (let [late (volatile! false)
              deadline (.schedule timer
                                  ^Runnable #(do (vreset! late true)
                                                 (try (.shutdownInput channel) (catch Exception _ nil)))
                                  (long left-ns) TimeUnit/NANOSECONDS)]
          (try
            (let [frame (read-line! in max-line)]
              (when (stopped? conn)
                (throw (ClosedChannelException.)))
              (if (or @late (expired? conn)) ::timeout frame))
            (finally
              (.cancel deadline false))))))))

(defn answer!
  "Writes `response` to `conn` as one JSON line. On a connection with
  `:connection-timeout-ms`, encodes before claiming the wire and returns
  false without writing when the deadline has elapsed."
  [conn response]
  (write-encoded! conn (encode-line response)))

(defn- serve-connection [{:keys [serve ^SocketChannel channel state timeout-written] :as conn}]
  (try
    (with-open [ch channel
                in (BufferedInputStream. (Channels/newInputStream ch))
                out (Channels/newOutputStream ch)]
      (try
        (serve (assoc conn :channel ch :in in :out out))
        (finally
          (when (and state (= :timed-out (:phase @state)) timeout-written)
            (let [interrupted? (Thread/interrupted)]
              (try
                (deref timeout-written 200 nil)
                (finally
                  (when interrupted?
                    (.interrupt (Thread/currentThread))))))))))
    (catch Exception e
      (when-not (or (stopped? conn)
                    (and state (#{:timed-out :stopped} (:phase @state))))
        (log! conn "connection closed:" (.getSimpleName (class e)))))))

(defn- run-connection [conn]
  (if (claim! conn #{:queued} :open)
    (serve-connection conn)
    (when (budget-expired? conn)
      (expire-connection! conn false))))

(defn- run-worker! [conn]
  (when (worker-start! conn (Thread/currentThread))
    (try
      (run-connection conn)
      (catch InterruptedException _ nil)
      (finally
        (close-unexpired! conn)
        (detach-connection! conn)
        (worker-finish! conn)))))

(defn- daemon-factory [prefix]
  (let [n (AtomicInteger. 0)]
    (reify ThreadFactory
      (newThread [_ r]
        (doto (Thread. r (str "ts-broker-" prefix "-" (.incrementAndGet n)))
          (.setDaemon true))))))

(defn- worker-pool [name max-workers]
  (ThreadPoolExecutor. (int max-workers)
                       (int max-workers)
                       0 TimeUnit/MILLISECONDS
                       (ArrayBlockingQueue. (max 16 (* 2 (int max-workers))))
                       (daemon-factory name)))

(defn- completion-pool [name max-completions capacity]
  (doto (ThreadPoolExecutor. (int max-completions)
                             (int max-completions)
                             2 TimeUnit/SECONDS
                             (ArrayBlockingQueue. (int capacity))
                             (daemon-factory (str name "-expire")))
    (.allowCoreThreadTimeOut true)))

(defn- make-timer [name]
  (doto (ScheduledThreadPoolExecutor. 1 (daemon-factory (str name "-timer")))
    (.setRemoveOnCancelPolicy true)))

(defn- busy-log-message [reason]
  (case reason
    :workers     "refused a connection: worker limit reached"
    :completions "refused a connection: expiry completion limit reached"
    :admission   "refused a connection: policy submission limit reached"
    "refused a connection: too many open"))

(defn- send-busy! [listener ^SocketChannel ch reason]
  (try
    (log! listener (busy-log-message reason))
    (if-let [on-busy (:on-busy listener)]
      (try (on-busy ch) (catch Exception _ nil))
      (when-let [busy (:busy-answer listener)]
        (try
          (when-let [response (if (fn? busy) (busy) busy)]
            (write-nonblocking! ch (encode-line response)))
          (catch Exception _ nil))))
    (finally
      (close-channel! ch))))

(defn- cleanup-unstarted! [{:keys [^SocketChannel channel state on-timeout] :as conn}]
  (cancel-timers! conn)
  (close-unexpired! conn)
  (when-not (and on-timeout (= :timed-out (:phase @state)))
    (close-channel! channel))
  (release-slot! conn)
  (release-worker-slot! conn))

(defn- abort-before-accept! [{:keys [^SocketChannel channel state ^Semaphore completion-slots] :as conn}]
  (release-admission! conn)
  (let [[before after]
        (swap-vals! state
                    (fn [{:keys [phase completion] :as s}]
                      (if (contains? #{:done :timed-out :closed} phase)
                        s
                        (cond-> (assoc s :phase :closed)
                          (= :reserved completion) (assoc :completion :released)))))]
    (when (and completion-slots
               (= :reserved (:completion before))
               (= :released (:completion after)))
      (.release completion-slots)))
  (close-channel! channel)
  (release-slot! conn)
  (release-worker-slot! conn))

(defn- accept-connection!
  [{:keys [open ^ScheduledExecutorService timer ^ThreadPoolExecutor workers completion-slots connection-timeout-ms on-accept]
    :as   listener}
   ^SocketChannel ch
   admission-reservation]
  (let [accepted-at (System/nanoTime)
        state (atom {:phase           :queued
                     :write-attempted false
                     :worker-state    :queued
                     :worker-thread   nil
                     :runnable        nil
                     :watchdog        nil
                     :completion      (if completion-slots :reserved :none)})
        base-conn (assoc listener
                         :channel               ch
                         :accepted-at           accepted-at
                         :state                 state
                         :admission-reservation admission-reservation
                         :timeout-written       (promise)
                         :slot-released         (atom false)
                         :worker-released       (atom false))
        conn-v (volatile! base-conn)
        accepted? (volatile! false)]
    (try
      (let [accepted-instant (when-let [clock (:clock listener)] (clock))
            deadline-ns (when connection-timeout-ms
                          (+ accepted-at (* (long connection-timeout-ms) 1000000)))
            base-conn (cond-> base-conn
                        accepted-instant (assoc :accepted-instant accepted-instant)
                        deadline-ns      (assoc :deadline-ns deadline-ns))
            _ (vreset! conn-v base-conn)
            conn (if on-accept
                   (on-accept base-conn)
                   base-conn)
            _ (do (vreset! conn-v conn)
                  (vreset! accepted? true))
            ^Runnable runnable #(run-worker! conn)]
        (swap! state assoc :runnable runnable)
        (swap! open conj ch)
        (let [left-ns (when deadline-ns (- (long deadline-ns) (System/nanoTime)))]
          (cond
            (stopped? listener)
            (cleanup-unstarted! conn)

            (and (some? left-ns) (not (pos? (long left-ns))))
            (do (abort-queued-worker! conn)
                (when-not (expire-connection! conn false)
                  (cleanup-unstarted! conn)))

            :else
            (do
              (when (some? left-ns)
                (try
                  (let [watchdog (.schedule timer ^Runnable #(expire-connection! conn true)
                                            (long left-ns) TimeUnit/NANOSECONDS)]
                    (swap! state assoc :watchdog watchdog))
                  (catch Exception _ nil)))
              (if (and (= :queued (:phase @state)) (not (stopped? listener)))
                (try
                  (.execute workers runnable)
                  (catch Throwable t
                    (cleanup-unstarted! conn)
                    (when-not (stopped? listener)
                      (throw t))))
                (cleanup-unstarted! conn))))))
      (catch Exception e
        (if @accepted?
          (cleanup-unstarted! @conn-v)
          (abort-before-accept! base-conn))
        (when-not (stopped? listener)
          (log! listener "accept failed:" (.getSimpleName (class e)))))
      (catch Throwable t
        (if @accepted?
          (cleanup-unstarted! @conn-v)
          (abort-before-accept! base-conn))
        (throw t)))))

(defn- try-admit! [{:keys [^Semaphore slots ^Semaphore worker-slots ^Semaphore completion-slots reserve-admission]}]
  (cond
    (not (.tryAcquire slots))
    {:admitted? false :reason :slots}

    (not (.tryAcquire worker-slots))
    (do (.release slots)
        {:admitted? false :reason :workers})

    (and completion-slots (not (.tryAcquire completion-slots)))
    (do (.release worker-slots)
        (.release slots)
        {:admitted? false :reason :completions})

    (nil? reserve-admission)
    {:admitted? true :reservation nil}

    :else
    (if-let [res (try (reserve-admission) (catch Throwable _ nil))]
      {:admitted? true :reservation res}
      (do (when completion-slots (.release completion-slots))
          (.release worker-slots)
          (.release slots)
          {:admitted? false :reason :admission}))))

(defn- accept-loop [listener ^ServerSocketChannel channel]
  (loop []
    (when-let [ch (try (.accept channel) (catch Exception _ nil))]
      (if (stopped? listener)
        (close-channel! ch)
        (let [{:keys [admitted? reservation reason]} (try-admit! listener)]
          (if admitted?
            (accept-connection! listener ch reservation)
            (send-busy! listener ch reason))))
      (recur))))

(def ^:private ^"[Ljava.nio.file.LinkOption;" nofollow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private posix-file-type-mask 0xf000)
(def ^:private posix-socket-type 0xc000)

(defn- path-info [^Path path]
  (try
    (let [mode (int (Files/getAttribute path "unix:mode" nofollow))
          attrs (Files/readAttributes path BasicFileAttributes nofollow)]
      {:socket?  (= posix-socket-type (bit-and mode posix-file-type-mask))
       :file-key (.fileKey attrs)})
    (catch NoSuchFileException _
      nil)))

(defn socket-identity
  "Returns the inode identity key of the unix socket at `path` without
  following symlinks, or nil when `path` is absent or not a unix socket."
  [^Path path]
  (let [info (path-info path)]
    (when (:socket? info)
      (:file-key info))))

(defn- probe-socket-state [^Path path]
  (try
    (with-open [ch (doto (SocketChannel/open StandardProtocolFamily/UNIX)
                     (.configureBlocking false))]
      (.connect ch (UnixDomainSocketAddress/of path))
      :active)
    (catch ConnectException _
      :stale)
    (catch NoSuchFileException _
      :absent)
    (catch Exception _
      :unsafe)))

(defn- unlink-stale-if-unchanged! [^Path path file-key]
  (let [current (path-info path)]
    (cond
      (nil? current) :absent
      (and (:socket? current) (= file-key (:file-key current)))
      (do (Files/deleteIfExists path)
          :removed)
      :else :changed)))

(defn cleanup-stale-socket!
  "Removes `path` only when it is a stale unix domain socket with no
  active listener. Never follows symlinks and preserves active sockets,
  regular files, directories, symlinks, and FIFOs. Returns `:removed`,
  `:absent`, or `:preserved`."
  [^Path path]
  (try
    (if-let [{:keys [socket? file-key]} (path-info path)]
      (if-not socket?
        :preserved
        (case (probe-socket-state path)
          :absent :absent
          :stale  (let [res (unlink-stale-if-unchanged! path file-key)]
                    (if (= :changed res) :preserved res))
          :preserved))
      :absent)
    (catch Exception _
      :preserved)))

(defn prepare-socket-path!
  "Prepares `path` for binding a unix domain socket. Leaves absent paths
  alone, unlinks a stale unix domain socket only after confirming no
  active listener answers and its inode identity still matches, and
  throws without unlinking for any non-socket (including regular files,
  symlinks, directories, and FIFOs) or active listener."
  [^Path path]
  (when-let [{:keys [socket? file-key]} (path-info path)]
    (when-not socket?
      (throw (ex-info (str "Refusing to replace non-socket path: " path)
                      {:type ::unsafe-socket-path :path (str path)})))
    (case (probe-socket-state path)
      :absent nil
      :active
      (throw (ex-info (str "Socket path is already in use: " path)
                      {:type ::socket-in-use :path (str path)}))
      :stale
      (when (= :changed (unlink-stale-if-unchanged! path file-key))
        (throw (ex-info (str "Refusing to replace changed socket path: " path)
                        {:type ::unsafe-socket-path :path (str path)})))
      (throw (ex-info (str "Refusing to replace unverified socket path: " path)
                      {:type ::unsafe-socket-path :path (str path)})))))

(defn delete-owned-socket!
  "Removes `path` only when it is still a unix socket with the same inode
  identity `socket-key` bound by this server. Never follows symlinks and
  never removes regular files, directories, symlinks, or another
  listener's socket."
  [^Path path socket-key]
  (when (and path socket-key)
    (try
      (let [info (path-info path)]
        (when (and (:socket? info) (= socket-key (:file-key info)))
          (Files/deleteIfExists path)))
      (catch Exception _ nil))))

(defn start!
  "Listens on the unix socket at `path` and calls `serve` with each
  connection on a bounded worker pool. Replaces a stale unix socket file
  and sets the file's mode to 0660; refuses non-sockets (including
  symlinks) and active listeners without unlinking. Returns a listener
  for [[stop!]].

  `serve` takes a connection for [[next-line!]], [[next-frame!]] and
  [[answer!]], with `:channel` and the options below. The listener closes
  the connection when `serve` returns.

  | key                      | description |
  |--------------------------|-------------|
  | `:name`                  | Name in log lines and worker thread names |
  | `:serve`                 | Function of one connection |
  | `:read-timeout-ms`       | Time for one request line to arrive, counted from accept by [[next-frame!]] |
  | `:max-line`              | Longest request line in bytes |
  | `:max-connections`       | Live connections served at once |
  | `:max-workers`           | Bounded worker pool threads (default `(* 2 max-connections)` when `:connection-timeout-ms` is set, else `max-connections`) |
  | `:max-completions`       | Bounded completion pool threads when `:on-expire`, `:on-timeout`, or `:on-close` is set (default `(max 2 (min 8 max-workers))`) |
  | `:busy-answer`           | Response or 0-arg function returning one written to a connection over the limit before it closes, or nil |
  | `:on-busy`               | Optional 1-arg function of the excess `SocketChannel` called instead of `:busy-answer` before closing |
  | `:reserve-admission`     | Optional 0-arg nonblocking reservation function returning `{:release! fn ...}` or nil before admission; passed to `:on-accept` as `:admission-reservation`, and released only if accept fails before `:on-accept` returns |
  | `:on-accept`             | Optional 1-arg function of the accepted connection map returning an updated connection map; always runs for admitted connections to establish sole reservation ownership |
  | `:clock`                 | Optional 0-arg function called at accept; its value is passed as `:accepted-instant` |
  | `:connection-timeout-ms` | Optional total monotonic budget from accept through write and close |
  | `:on-expire`             | Optional 1-arg function dispatched off the timer onto a bounded completion pool after releasing the slot, closing the channel, and interrupting the worker; never writes a frame |
  | `:on-close`              | Optional 1-arg function dispatched onto the bounded completion pool when an admitted connection closes without completing a write or expiring (such as shutdown before decision) |
  | `:on-timeout`            | Optional 1-arg function dispatched off the timer onto a bounded completion pool once on budget expiry before write; returns a response map or nil |
  | `:stop-timeout-ms`       | Milliseconds [[stop!]] waits for timers, workers, and completions to drain (default 5000) |"
  [path {:keys [name max-connections max-workers max-completions connection-timeout-ms on-expire on-close on-timeout stop-timeout-ms]
         :or   {stop-timeout-ms 5000}
         :as   opts}]
  (let [workers-count (int (or max-workers
                               (if connection-timeout-ms
                                 (* 2 (int max-connections))
                                 (int max-connections))))
        completions-count (when (or on-expire on-close on-timeout)
                            (int (or max-completions
                                     (max 2 (min 8 workers-count)))))
        completion-capacity (when completions-count
                              (max (int max-connections) (* 3 (int completions-count))))]
    (when (< workers-count (int max-connections))
      (throw (IllegalArgumentException. ":max-workers must be at least :max-connections")))
    (when (and completions-count (< completions-count 1))
      (throw (IllegalArgumentException. ":max-completions must be at least 1")))
    (let [p (Path/of path (into-array String []))
          _ (prepare-socket-path! p)
          channel (ServerSocketChannel/open StandardProtocolFamily/UNIX)
          socket-key (atom nil)]
      (try
        (.bind channel (UnixDomainSocketAddress/of p))
        (reset! socket-key (socket-identity p))
        (Files/setPosixFilePermissions p (PosixFilePermissions/fromString "rw-rw----"))
        (let [listener (cond-> (assoc opts
                                      :max-workers     workers-count
                                      :stop-timeout-ms stop-timeout-ms
                                      :stopping        (atom false)
                                      :timer           (make-timer name)
                                      :workers         (worker-pool name workers-count)
                                      :slots           (Semaphore. (int max-connections))
                                      :worker-slots    (Semaphore. workers-count)
                                      :open            (atom #{}))
                         completions-count (assoc :max-completions     completions-count
                                                  :completion-capacity completion-capacity
                                                  :completions         (completion-pool name completions-count completion-capacity)
                                                  :completion-slots    (Semaphore. (int completion-capacity))))
              thread (doto (Thread. #(accept-loop listener channel) (str "ts-broker-" name))
                       (.setDaemon true)
                       (.start))]
          (assoc listener
                 :channel    channel
                 :path       p
                 :socket-key @socket-key
                 :thread     thread))
        (catch Throwable t
          (try (.close channel) (catch Exception _ nil))
          (delete-owned-socket! p @socket-key)
          (throw t))))))

(defn- await-remaining-ns ^long [^long deadline-ns]
  (max 0 (- deadline-ns (System/nanoTime))))

(defn- drain-executor! [^ThreadPoolExecutor pool ^long deadline-ns ^long grace-ns]
  (when pool
    (.shutdown pool)
    (when-not (.isTerminated pool)
      (let [grace (min grace-ns (await-remaining-ns deadline-ns))]
        (when-not (and (pos? grace) (.awaitTermination pool grace TimeUnit/NANOSECONDS))
          (doseq [^Runnable r (.shutdownNow pool)]
            (.run r))
          (let [left (await-remaining-ns deadline-ns)]
            (when (pos? left)
              (.awaitTermination pool left TimeUnit/NANOSECONDS))))))))

(defn- drain-completions! [^ThreadPoolExecutor pool ^long deadline-ns]
  (when pool
    (.shutdown pool)
    (when-not (.isTerminated pool)
      (let [left (await-remaining-ns deadline-ns)]
        (when (pos? left)
          (.awaitTermination pool left TimeUnit/NANOSECONDS))))))

(defn- drain-state [name ^Thread thread ^ScheduledExecutorService timer ^ThreadPoolExecutor workers
                    ^ThreadPoolExecutor completions open]
  {:type                    ::drain-timeout
   :name                    name
   :accept-alive?           (boolean (and thread (.isAlive thread)))
   :timer-terminated?       (.isTerminated timer)
   :workers-terminated?     (.isTerminated workers)
   :completions-terminated? (or (nil? completions) (.isTerminated completions))
   :open-connections        (count @open)})

(defn stop!
  "Stops accepting, closes open connections, drains timers, worker
  threads, and expiry completions, and removes the owned socket file.
  Idempotent once drained.

  Throws `ex-info` with `:type ::drain-timeout` when the accept loop,
  timer, worker pool, or expiry completion pool does not finish within
  `:stop-timeout-ms` (or `:stop-timeout-ms` in `opts` on the 2-arity
  call), so callers cannot proceed to close shared resources such as the
  store as if drained. After blocked handlers or callbacks exit, calling
  [[stop!]] again completes the drain and returns nil."
  ([listener] (stop! listener nil))
  ([{:keys [name ^ServerSocketChannel channel ^Path path socket-key ^ScheduledExecutorService timer ^ThreadPoolExecutor workers
            ^ThreadPoolExecutor completions open ^Thread thread stopping stop-timeout-ms]}
    opts]
   (let [wait-ms (long (or (:stop-timeout-ms opts) stop-timeout-ms 5000))
         deadline-ns (+ (System/nanoTime) (* wait-ms 1000000))
         grace-ns (min (* 250 1000000) (quot (* wait-ms 1000000) 2))]
     (when stopping (reset! stopping true))
     (try (.close channel) (catch Exception _ nil))
     (try
       (when (and thread (.isAlive thread))
         (let [left-ms (quot (+ (await-remaining-ns deadline-ns) 999999) 1000000)]
           (when (pos? left-ms)
             (.join thread left-ms))))
       (.shutdownNow timer)
       (when-not (.isTerminated timer)
         (.awaitTermination timer (await-remaining-ns deadline-ns) TimeUnit/NANOSECONDS))
       (doseq [^SocketChannel ch @open]
         (close-channel! ch))
       (drain-executor! workers deadline-ns grace-ns)
       (doseq [^SocketChannel ch @open]
         (close-channel! ch))
       (when (and completions
                  (not (and thread (.isAlive thread)))
                  (.isTerminated timer)
                  (.isTerminated workers))
         (drain-completions! completions deadline-ns))
       (catch InterruptedException e
         (.interrupt (Thread/currentThread))
         (throw (ex-info (str name ": interrupted while draining active work")
                         (assoc (drain-state name thread timer workers completions open) :interrupted? true)
                         e))))
     (let [{:keys [accept-alive? timer-terminated? workers-terminated? completions-terminated?] :as state}
           (drain-state name thread timer workers completions open)]
       (when-not accept-alive?
         (delete-owned-socket! path socket-key))
       (when-not (and (not accept-alive?) timer-terminated? workers-terminated? completions-terminated?)
         (throw (ex-info (str name ": stop timed out with active work remaining") state)))
       nil))))
