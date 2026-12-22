(ns ts-broker.authorize-socket
  "The authorization socket of `connector-transport/1`: ts-egress asks for
  a bearer and Google calendar ID for one Calendar operation, and the
  broker answers one JSON line and closes.

  The server reads the peer user from `SO_PEERCRED` on accept and serves
  only `ts-egress`; another peer gets `peer` and the connection closes.
  At most 8 live connections run at once on a separate bounded worker
  pool (default 16 threads); a ninth live connection gets `busy` at once
  without queueing. Expired connections release their live connection
  permit once at the deadline while uninterruptible leftover work holds
  its worker thread until exit; if repeated leftovers saturate all
  `:max-workers` threads, or blocked expiry completions saturate bounded
  completion capacity, new connections fail closed with `busy` rather
  than spawning unbounded workers or dropping admitted expiry audits.

  One monotonic deadline, 2 seconds from accept, covers dispatch, the
  peer check, reading the one frame of at most 4 KiB, store checks, any
  token refresh, recheck, serialization, writing and closing. One
  request owner ([[ts-broker.authorize/open-request]]) chooses at most
  one immutable policy decision across early refusals, watchdog expiry
  before submission, and full authorization. Before decision submission,
  expiry chooses `timeout`; after submission, expiry closes without
  substituting a decision or rewriting policy. No new write starts after
  observed expiry, no second frame follows partial output, and no bearer
  is written before confirmed outer SQLite commit. Local delivery on the
  audit row is set to `not_started` only when no write was attempted,
  `frame_written` only on a complete on-time local write, and stays
  `unknown` otherwise. The watchdog never waits on SQLite. [[stop!]]
  drains timers, handlers, and in-flight authorization check reads while
  leaving a shared coordinator running; [[stop-runtime!]] also stops and
  drains the coordinator (including background token acquisition and
  rotating refresh commits) before closing the store. Log lines name no
  request content, bearer or Google ID."
  (:require
   [ts-broker.authorize :as authorize]
   [ts-broker.coordinator :as coordinator]
   [ts-broker.listener :as listener])
  (:import
   [java.nio ByteBuffer]
   [java.nio.channels SocketChannel]
   [java.nio.charset CodingErrorAction StandardCharsets]
   [java.time Instant]))

(defn- decode-utf8
  "Returns `frame` as a string, or nil when it is not valid UTF-8."
  [^bytes frame]
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap frame)))
    (catch Exception _ nil)))

(defn- budget-open? [conn clock ^Instant clock-deadline]
  (and (not (listener/expired? conn))
       (.isBefore ^Instant (clock) clock-deadline)))

(defn- attach-owner [env deadline-ms conn]
  (let [deadline (.plusMillis ^Instant (:accepted-instant conn) (long deadline-ms))
        owner (authorize/open-request env deadline
                                      {:remaining-ns       #(listener/remaining-ns conn)
                                       :policy-reservation (:admission-reservation conn)})]
    (assoc conn :owner owner :clock-deadline deadline)))

(defn- settle-owner! [owner phase settle-fn]
  (when owner
    (let [{:keys [status]} (settle-fn owner)]
      (when (and (not= :writing phase)
                 (#{:decided :already-submitted} status))
        (authorize/record-delivery! owner :not_started {:await? false})))))

(defn- on-expire
  "Handles monotonic deadline expiry without waiting on SQLite or writing
  to the socket. Before submission, claims `deny`/`timeout` on the single
  request owner using its pre-admission policy reservation; after
  submission, leaves the submitted policy untouched. Records
  `not_started` only when expiry happened before entering `:writing` and
  a policy submission exists."
  [{:keys [owner timed-out-phase]}]
  (settle-owner! owner timed-out-phase authorize/expire-request!))

(defn- on-close
  "Handles non-expiry terminal connection close (such as shutdown before
  decision or unframed I/O abort) without waiting on SQLite or writing to
  the socket. Before submission, claims one truthful denial
  (`unavailable`, or `timeout` if already expired) on the single request
  owner using its pre-admission policy reservation; after submission,
  leaves the submitted policy untouched. Records `not_started` only when
  close happened before entering `:writing` and a policy submission
  exists."
  [{:keys [owner closed-phase]}]
  (settle-owner! owner closed-phase authorize/shutdown-request!))

(defn- on-busy
  "Handles a pre-admission excess connection without waiting on SQLite or
  stealing admitted policy capacity, recording `frame_written` only on a
  complete nonblocking write when the busy audit was queued, and leaving
  `unknown` on partial write, backpressure, peer disconnect, or delivery
  overload."
  [env ^SocketChannel ch]
  (let [owner (authorize/open-request env nil)
        {:keys [answer persisted?]} (authorize/refuse-request! owner "busy" {:await? false})]
    (if (nil? answer)
      (when (not= false persisted?)
        (authorize/record-delivery! owner :not_started {:await? false}))
      (when (and (= :frame-written (listener/write-nonblocking! ch (listener/encode-line answer)))
                 (not= false persisted?))
        (authorize/record-delivery! owner :frame_written {:await? false})))))

(defn- record-not-started! [conn]
  (listener/expire! conn)
  (authorize/record-delivery! (:owner conn) :not_started {:await? false}))

(defn- deliver-answer!
  [{:keys [owner clock-deadline] :as conn} clock {:keys [answer]}]
  (let [allow-write? #(budget-open? conn clock clock-deadline)
        record! (fn [outcome]
                  (case outcome
                    :frame-written (authorize/record-delivery! owner :frame_written {:await? false})
                    :not-started   (authorize/record-delivery! owner :not_started {:await? false})
                    :unknown       nil))]
    (if (or (nil? answer) (not (allow-write?)))
      (record-not-started! conn)
      (let [payload (listener/encode-line answer)]
        (if-not (allow-write?)
          (record-not-started! conn)
          (when-not (= :frame-written
                       (listener/write-encoded-outcome! conn payload allow-write? record!))
            (listener/expire! conn)))))))

(defn- refuse-connection! [conn clock reason]
  (if (listener/claim-refusal! conn)
    (deliver-answer! conn clock (authorize/refuse-request! (:owner conn) reason))
    (listener/expire! conn)))

(defn- respond-authorized! [{:keys [owner] :as conn} clock line]
  (if (listener/claim-authorize! conn)
    (let [result (authorize/authorize-request! owner line)]
      (if (listener/claim-encode! conn)
        (deliver-answer! conn clock result)
        (record-not-started! conn)))
    (listener/expire! conn)))

(defn- serve-connection
  [{:keys [peer-user env clock-deadline] :as conn}]
  (let [clock (get-in env [:coordinator :clock])
        peer (listener/peer-user (:channel conn))]
    (cond
      (not (budget-open? conn clock clock-deadline))
      (listener/expire! conn)

      (not (and (string? peer) (= peer-user peer)))
      (if (listener/claim-refusal! conn)
        (do (listener/log! conn "refused peer" (pr-str peer))
            (deliver-answer! conn clock (authorize/refuse-request! (:owner conn) "peer")))
        (listener/expire! conn))

      :else
      (let [frame (listener/next-frame! conn)]
        (cond
          (or (= ::listener/timeout frame)
              (not (budget-open? conn clock clock-deadline)))
          (listener/expire! conn)

          (bytes? frame)
          (if-let [line (decode-utf8 frame)]
            (respond-authorized! conn clock line)
            (refuse-connection! conn clock "malformed"))

          :else
          (refuse-connection! conn clock "malformed"))))))

(defn start!
  "Listens on the unix socket at `path` and answers authorization requests
  through [[ts-broker.authorize/open-request]]. Replaces a stale socket
  file and sets its mode to 0660; the group comes from the setgid
  directory. Each connection carries one frame and gets at most one
  answer. Returns a server for [[stop!]].

  `env` is the environment map for [[ts-broker.authorize/open-request]].

  Options:

  | key                | description |
  |--------------------|-------------|
  | `:peer-user`       | The only user served (default `ts-egress`) |
  | `:deadline-ms`     | Total monotonic budget from accept in milliseconds (default 2000) |
  | `:max-line`        | Longest request line in bytes, without its newline (default 4096) |
  | `:max-connections` | Live connections served at once (default 8) |
  | `:max-workers`     | Bounded worker pool threads (default `(* 2 max-connections)`) |
  | `:max-completions` | Bounded expiry completion pool threads (default `(max 2 (min 8 max-workers))`) |
  | `:stop-timeout-ms` | Milliseconds [[stop!]] waits for handlers and completions to drain (default 5000) |"
  [env path {:keys [peer-user deadline-ms max-line max-connections max-workers max-completions stop-timeout-ms]
             :or   {peer-user       "ts-egress"
                    deadline-ms     2000
                    max-line        4096
                    max-connections 8
                    stop-timeout-ms 5000}}]
  (listener/start! path (cond-> {:name                  "authorize"
                                 :serve                 serve-connection
                                 :env                   env
                                 :peer-user             peer-user
                                 :reserve-admission     #(authorize/reserve-policy-submission! env)
                                 :on-accept             #(attach-owner env deadline-ms %)
                                 :on-busy               #(on-busy env %)
                                 :on-expire             on-expire
                                 :on-close              on-close
                                 :clock                 (get-in env [:coordinator :clock])
                                 :read-timeout-ms       deadline-ms
                                 :connection-timeout-ms deadline-ms
                                 :max-line              max-line
                                 :max-connections       max-connections
                                 :stop-timeout-ms       stop-timeout-ms}
                          max-workers (assoc :max-workers max-workers)
                          max-completions (assoc :max-completions max-completions))))

(defn- remaining-ms-until ^long [^long deadline-ns]
  (let [ns (- deadline-ns (System/nanoTime))]
    (if (pos? ns) (quot (+ ns 999999) 1000000) 0)))

(defn stop!
  "Stops accepting, closes open connections, drains timers, handlers, and
  in-flight authorization check reads, and removes the socket file.
  Idempotent once drained.

  Throws `::listener/drain-timeout` when active listener work or check
  reads remain, and may be retried after blocked handlers exit.

  Leaves the shared `coordinator` running so other components or
  subsequent socket servers may keep using it. Before calling
  [[ts-broker.store/stop!]], also drain the coordinator with
  [[ts-broker.coordinator/stop!]], or use [[stop-runtime!]] when stopping
  the socket and coordinator together."
  ([server] (stop! server nil))
  ([server opts]
   (let [wait-ms (long (or (:stop-timeout-ms opts) (:stop-timeout-ms server) 5000))
         deadline-ns (+ (System/nanoTime) (* (max 0 wait-ms) 1000000))]
     (listener/stop! server (assoc opts :stop-timeout-ms wait-ms))
     (when-let [st (get-in server [:env :store])]
       (case (authorize/drain-checks! st (remaining-ms-until deadline-ns))
         :drained nil
         :interrupted
         (throw (ex-info "authorize: interrupted while draining check reads"
                         {:type            ::listener/drain-timeout
                          :name            (:name server)
                          :checks-drained? false
                          :interrupted?    true}))
         :timeout
         (throw (ex-info "authorize: stop timed out with active check reads remaining"
                         {:type            ::listener/drain-timeout
                          :name            (:name server)
                          :checks-drained? false}))))
     nil)))

(defn stop-runtime!
  "Stops the authorization socket and its coordinator together as a safe
  drain boundary before [[ts-broker.store/stop!]].

  Marks the coordinator stopping first so no handler starts new OAuth
  work during teardown, drains the socket listener and check reads via
  [[stop!]], and then drains all outstanding coordinator work (including
  background token acquisition tasks, in-flight rotating refresh commits,
  and revocations) via [[ts-broker.coordinator/stop!]] without cancelling
  in-flight rotations.

  Throws `::listener/drain-timeout` or `::coordinator/drain-timeout` if
  work remains within `:stop-timeout-ms` (default 5000), leaving the
  store open so rotations commit and callers can retry [[stop-runtime!]]."
  ([server] (stop-runtime! server nil))
  ([server opts]
   (let [wait-ms (long (or (:stop-timeout-ms opts) (:stop-timeout-ms server) 5000))
         deadline-ns (+ (System/nanoTime) (* (max 0 wait-ms) 1000000))
         coord (get-in server [:env :coordinator])]
     (when coord
       (coordinator/begin-stop! coord))
     (stop! server (assoc opts :stop-timeout-ms (remaining-ms-until deadline-ns)))
     (when coord
       (coordinator/stop! coord {:stop-timeout-ms (remaining-ms-until deadline-ns)}))
     nil)))
