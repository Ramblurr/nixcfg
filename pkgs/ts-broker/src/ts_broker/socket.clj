(ns ts-broker.socket
  "The decide server: newline-delimited JSON over a unix socket.

  Each line holds one request object and gets one response line. A
  connection may carry several requests in sequence. A line must arrive
  whole within the read timeout, or the connection closes. A line longer
  than the limit, a line that holds more than one JSON value, a last line
  without its newline, or a request that
  [[ts-broker.domain/parse-request]] refuses is answered `malformed`
  without an audit row. An over-long or unterminated line also closes the
  connection. Connections beyond the limit close at once."
  (:require
   [cheshire.core :as json]
   [ts-broker.domain :as domain]
   [ts-broker.listener :as listener]
   [ts-broker.store :as store])
  (:import
   [java.io StringReader]))

(def ^:private malformed {:decision "deny" :reason "malformed"})

(defn- parse [line]
  (domain/parse-request
   (try
     (let [[m & more] (json/parsed-seq (StringReader. line) true)]
       (when (empty? more) m))
     (catch Exception _ nil))))

(defn- serve-connection
  "Answers each request line of `conn` until the peer closes it. Returns
  without an answer when the store fails, so the egress fails closed."
  [{:keys [store max-line] :as conn}]
  (loop []
    (let [line (listener/next-line! conn)]
      (cond
        (nil? line) nil
        (= ::listener/too-long line) (do (listener/log! conn "malformed request: line over" max-line "bytes")
                                         (listener/answer! conn malformed))
        (= ::listener/unterminated line) (do (listener/log! conn "malformed request: no newline at the end of the stream")
                                             (listener/answer! conn malformed))
        :else (do (if-let [request (parse line)]
                    (listener/answer! conn (store/write! store {:command :decide :request request}))
                    (do (listener/log! conn "malformed request of" (count line) "characters")
                        (listener/answer! conn malformed)))
                  (recur))))))

(defn start!
  "Listens on the unix socket at `path` and answers decide requests from
  `store`. Replaces a stale socket file. The socket file gets mode 0660 and
  the process's group. Returns a server for [[stop!]].

  Options:

  | key                | description |
  |--------------------|-------------|
  | `:read-timeout-ms` | Time for one request line to arrive (default 5000) |
  | `:max-line`        | Longest request line in bytes (default 65536) |
  | `:max-connections` | Connections served at once (default 32) |"
  [store path {:keys [read-timeout-ms max-line max-connections]
               :or   {read-timeout-ms 5000 max-line 65536 max-connections 32}}]
  (listener/start! path {:name            "decide"
                         :serve           serve-connection
                         :store           store
                         :read-timeout-ms read-timeout-ms
                         :max-line        max-line
                         :max-connections max-connections}))

(defn stop!
  "Closes the decide server and removes its socket file."
  [server]
  (listener/stop! server))
