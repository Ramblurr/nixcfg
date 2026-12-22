(ns ts-broker.connector
  "The read-only connector socket of `broker-connector-socket/1`: the
  household swamp server asks for a member's Google account status, links
  and selected calendars.

  The server reads the peer user from `SO_PEERCRED` on accept and serves
  only the configured Swamp user; another peer gets one `peer` error line
  and the connection closes. Each line holds one JSON request object and
  gets one response line. A line must arrive within the read timeout or
  the connection closes; a longer or unterminated line is answered
  `malformed` and the connection closes.

  A request names the Swamp definition and its member. The broker answers
  only when the (`id`, `name`) pair maps to that member in the reviewed
  definition table. Answers hold opaque IDs, labels, calendar names and
  access levels only: never a token, Google ID, email or URL. No request
  writes to the store. Log lines name no request content."
  (:require
   [cheshire.core :as json]
   [cheshire.factory :as factory]
   [ts-broker.connections :as connections]
   [ts-broker.listener :as listener]
   [ts-broker.store :as store])
  (:import
   [java.io StringReader]
   [java.time Duration]))

(def ^:private request-keys
  {"status"    #{"v" "op" "definition" "member"}
   "accounts"  #{"v" "op" "definition" "member"}
   "calendars" #{"v" "op" "definition" "member" "accountId"}})

(def ^:private strict-json
  (factory/make-json-factory (assoc factory/default-factory-options :strict-duplicate-detection true)))

(defn- error [e]
  {"v" 1 "ok" false "error" e})

(defn- parse
  "Returns the one JSON object of `line` with string keys, or nil."
  [line]
  (try
    (binding [factory/*json-factory* strict-json]
      (let [[m & more] (doall (json/parsed-seq (StringReader. line)))]
        (when (and (map? m) (empty? more)) m)))
    (catch Exception _ nil)))

(defn- shape-error
  "Returns the error of request `m` before its definition is checked, or
  nil: `version`, `unsupported` or `malformed`, in that order."
  [m]
  (let [ks (request-keys (m "op"))]
    (cond
      (not= 1 (m "v")) "version"
      (nil? ks) "unsupported"
      (not= ks (set (keys m))) "malformed"
      (not (and (string? (m "member")) (re-matches #"[a-z][a-z0-9-]{0,31}" (m "member")))) "malformed"
      (and (contains? m "accountId") (not (string? (m "accountId")))) "malformed")))

(defn- definition-of?
  "Returns true when `definition` is exactly `{id, name}` and maps to
  `member` in `definitions`, a set of `[id name member]`."
  [definitions definition member]
  (and (map? definition)
       (= #{"id" "name"} (set (keys definition)))
       (contains? definitions [(definition "id") (definition "name") member])))

(defn- status [configured? accounts]
  {"v"          1
   "ok"         true
   "configured" configured?
   "accounts"   (merge {"connected" 0 "reconnect_required" 0 "disabled" 0}
                       (frequencies (map :state accounts)))})

(defn- accounts [rows]
  {"v"        1
   "ok"       true
   "accounts" (mapv (fn [{:keys [account-id label state]}]
                      {"accountId" account-id "label" label "state" state})
                    rows)})

(defn- calendars [account-id {e :error rows :calendars}]
  (if e
    (error e)
    {"v"         1
     "ok"        true
     "accountId" account-id
     "calendars" (mapv (fn [{:keys [calendar-id name access]}]
                         {"calendarId" calendar-id "name" (or name "Unnamed calendar") "access" access})
                       rows)}))

(defn answer
  "Returns the response to request `line` from a peer the server serves.

  `read` calls a query of [[ts-broker.connections]] with a reader
  connection and the arguments. `:definitions` is the set of `[id name
  member]` from [[ts-broker.http/parse-members]]. `:configured?` is true
  when the Google OAuth client is present."
  [{:keys [definitions configured?]} read line]
  (if-let [m (parse line)]
    (let [member (m "member")]
      (or (some-> (shape-error m) error)
          (when-not (definition-of? definitions (m "definition") member)
            (error "definition"))
          (case (m "op")
            "status" (status configured? (read connections/member-accounts member))
            "accounts" (accounts (read connections/member-accounts member))
            "calendars" (calendars (m "accountId") (read connections/calendars member (m "accountId"))))))
    (error "malformed")))

(defn- reader
  "Returns a `read` function for [[answer]] that waits at most `wait` for
  a store reader."
  [store ^Duration wait]
  (fn [f & args]
    (store/read store wait #(apply f % args))))

(defn- serve-connection [{:keys [peer-user store read-wait] :as conn}]
  (let [peer (listener/peer-user (:channel conn))
        read (reader store read-wait)]
    (if (not= peer-user peer)
      (do (listener/log! conn "refused peer" (pr-str peer))
          (listener/answer! conn (error "peer")))
      (loop []
        (let [line (listener/next-line! conn)]
          (cond
            (nil? line) nil
            (#{::listener/too-long ::listener/unterminated} line) (listener/answer! conn (error "malformed"))
            :else (do (listener/answer! conn (try
                                               (answer conn read line)
                                               (catch Exception e
                                                 (listener/log! conn "store failed:" (.getSimpleName (class e)))
                                                 (error "unavailable"))))
                      (recur))))))))

(defn start!
  "Listens on the unix socket at `path` and answers connector requests
  from `store`. Replaces a stale socket file and sets its mode to 0660;
  the group comes from the setgid directory. Returns a server for
  [[stop!]].

  Options:

  | key                | description |
  |--------------------|-------------|
  | `:peer-user`       | The only user served (default `household-swamp`) |
  | `:definitions`     | Set of `[id name member]` from [[ts-broker.http/parse-members]] |
  | `:configured?`     | True when the Google OAuth client is present |
  | `:read-timeout-ms` | Time for one request line to arrive (default 5000) |
  | `:max-line`        | Longest request line in bytes (default 16384) |
  | `:max-connections` | Connections served at once (default 8) |
  | `:read-wait`       | Longest wait for a store reader, a `Duration` (default 2 s) |"
  [store path {:keys [peer-user definitions configured? read-timeout-ms max-line max-connections read-wait]
               :or   {peer-user       "household-swamp"
                      read-timeout-ms 5000
                      max-line        16384
                      max-connections 8
                      read-wait       (Duration/ofSeconds 2)}}]
  (listener/start! path {:name            "connector"
                         :serve           serve-connection
                         :store           store
                         :peer-user       peer-user
                         :definitions     definitions
                         :configured?     (boolean configured?)
                         :read-wait       read-wait
                         :read-timeout-ms read-timeout-ms
                         :max-line        max-line
                         :max-connections max-connections}))

(defn stop!
  "Closes the connector server and its connections, and removes its socket
  file."
  [server]
  (listener/stop! server))
