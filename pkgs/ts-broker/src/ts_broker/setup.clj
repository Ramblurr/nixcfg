(ns ts-broker.setup
  "Setup sessions and the setup socket of `setup-report/1`: the household
  swamp server reports every calendar of one member link, and the broker
  publishes them as picker candidates.

  A session binds a fresh `stp_` ref to one member, link and definition.
  It is `open` until a report consumes it or its two minutes pass. A
  report publishes every candidate at once (`reported`) or none
  (`failed`), and only one report per session counts. Opening a new
  session for a link ends the link's open one as `failed` with reason
  `superseded`. Sessions live in memory only.

  Candidates carry opaque `cal_` IDs minted by the store per link and
  Google calendar ID. No session, answer or picker state holds a Google
  calendar ID."
  (:require
   [cheshire.core :as json]
   [cheshire.factory :as factory]
   [clojure.string :as str]
   [ts-broker.connections :as connections]
   [ts-broker.google :as google]
   [ts-broker.listener :as listener]
   [ts-broker.store :as store])
  (:import
   [java.nio ByteBuffer]
   [java.nio.charset CodingErrorAction StandardCharsets]
   [java.time Duration Instant]
   [java.time.temporal ChronoUnit]
   [java.util Locale]
   [java.util.concurrent Executors ScheduledExecutorService TimeUnit]
   [java.util.concurrent.atomic AtomicLong]
   [java.util.concurrent.locks ReentrantLock]))

(def ^:private lock-stripes 64)
(def ^:private setup-id-re #"stp_[a-z2-7]{20,32}")

;; Sessions

(defn registry
  "Returns an empty session registry for [[open!]], [[report!]] and the
  other functions of this namespace. Stop it with [[stop!]].

  `store` holds the member links. `definitions` is the set of `[id name
  member]` from [[ts-broker.http/parse-members]].

  Options:

  | key             | description |
  |-----------------|-------------|
  | `:clock`        | Function that returns the current `Instant` (default `Instant/now`) |
  | `:ttl`          | Lifetime of a session, a `Duration` (default 2 minutes) |
  | `:retain`       | How long an ended session stays readable after its expiry, a `Duration` (default 10 minutes) |
  | `:max-sessions` | Sessions held at once (default 256) |"
  [store definitions {:keys [clock ttl retain max-sessions]
                      :or   {clock        #(Instant/now)
                             ttl          (Duration/ofMinutes 2)
                             retain       (Duration/ofMinutes 10)
                             max-sessions 256}}]
  {:store        store
   :definitions  definitions
   :clock        clock
   :ttl          ttl
   :retain       retain
   :max-sessions max-sessions
   :sessions     (atom {})
   :watchers     (atom {})
   :select-locks (vec (repeatedly lock-stripes #(ReentrantLock.)))
   :seq-counter  (AtomicLong. 0)
   :latest-seq   (atom {})
   :timer        (Executors/newSingleThreadScheduledExecutor)})

(defn- link-lock ^ReentrantLock [{:keys [select-locks]} account-id]
  (nth select-locks (bit-and (hash account-id) (dec (count select-locks)))))

(defn- with-link-lock [reg account-id f]
  (let [lock (link-lock reg account-id)]
    (.lock lock)
    (try
      (f)
      (finally
        (.unlock lock)))))

(defn stop!
  "Stops the expiry timer of `registry`."
  [{:keys [^ScheduledExecutorService timer]}]
  (.shutdownNow timer)
  nil)

(defn- expired? [{:keys [clock]} {:keys [state ^Instant expires-at]}]
  (and (= "open" state) (not (.isBefore ^Instant (clock) expires-at))))

(defn- open?
  "Returns true when `session` is open and no report holds it."
  [reg session]
  (and (= "open" (:state session)) (not (expired? reg session))))

(defn- state-of
  "Returns the state a caller sees. A session that a report holds while
  its candidates are minted still shows `open`."
  [reg session]
  (cond
    (expired? reg session) "expired"
    (= "claimed" (:state session)) "open"
    :else (:state session)))

(defn- ended? [reg session]
  (not= "open" (state-of reg session)))

(defn- view [reg {:keys [candidates failure] :as session}]
  (let [state (state-of reg session)]
    (cond-> {:state state}
      (= "reported" state) (assoc :candidates candidates)
      (= "failed" state) (assoc :failure failure))))

(defn- notify!
  "Calls each watcher of `setup` once with the view of `session`, its
  value when it ended, and drops them. A watcher that throws is logged by
  the exception's class and skipped."
  [{:keys [watchers] :as reg} setup session]
  (when (and session (ended? reg session))
    (let [[old] (swap-vals! watchers dissoc setup)
          v (view reg session)]
      (doseq [f (vals (get old setup))]
        (try
          (f v)
          (catch Exception e
            (binding [*out* *err*]
              (println "setup: subscriber failed:" (.getSimpleName (class e))))))))))

(defn- drop-watcher [watchers setup k]
  (let [left (dissoc (get watchers setup) k)]
    (if (empty? left) (dissoc watchers setup) (assoc watchers setup left))))

(defn- prune
  "Drops sessions that ended and whose expiry is more than `retain` ago,
  then the oldest ended ones while more than `max-sessions` - 1 remain."
  [{:keys [clock ^Duration retain max-sessions] :as reg} sessions]
  (let [horizon (.minus ^Instant (clock) retain)
        kept (into {} (remove (fn [[_ s]] (and (ended? reg s) (.isBefore ^Instant (:expires-at s) horizon))))
                   sessions)
        surplus (- (count kept) (dec max-sessions))]
    (if (pos? surplus)
      (apply dissoc kept (->> kept
                              (filter (fn [[_ s]] (ended? reg s)))
                              (sort-by (juxt (comp :expires-at val) #(long (or (:seq (val %)) 0))))
                              (take surplus)
                              (map key)))
      kept)))

(defn- schedule-expiry!
  "Notifies the watchers of `setup` once its expiry passes. Waits again
  while the session still shows `open`: the clock was behind the timer,
  or a report holds the session."
  [{:keys [^ScheduledExecutorService timer clock sessions] :as reg} setup ^Instant expires-at]
  (let [delay (max 100 (- (.toEpochMilli expires-at) (.toEpochMilli ^Instant (clock))))]
    (.schedule timer
               ^Runnable #(let [s (get @sessions setup)]
                            (if (= "open" (some->> s (state-of reg)))
                              (schedule-expiry! reg setup expires-at)
                              (notify! reg setup s)))
               (long delay) TimeUnit/MILLISECONDS)))

(defn- member-definition [{:keys [definitions]} member]
  (first (filter #(= member (nth % 2)) definitions)))

(defn open!
  "Opens a setup session for `member`'s link `account-id` and returns
  `{:setup ref :definition {:id :name} :expires-at instant}`, or `{:error
  e}`: `not_found` when the link is not the member's, `definition` when
  the member has no definition, `busy` when the registry is full of open
  sessions. Ends the link's open session as `failed` with reason
  `superseded`. The subscribers of a session it ends or drops hear the
  end once, even when it drops the session it ends. Reads the store, so
  call it off the store writer; throws when no store reader frees up
  within 2 seconds."
  [{:keys [store clock ^Duration ttl sessions max-sessions ^AtomicLong seq-counter latest-seq] :as reg} member account-id]
  (let [[id definition-name] (member-definition reg member)]
    (cond
      (nil? (store/read store (Duration/ofSeconds 2) #(connections/account % member account-id)))
      {:error "not_found"}

      (nil? id)
      {:error "definition"}

      :else
      (let [setup (google/mint-id "stp_")
            expires-at (.plus (.truncatedTo ^Instant (clock) ChronoUnit/SECONDS) ttl)
            ended (volatile! nil)
            inserted? (volatile! false)
            all (with-link-lock reg account-id
                  (fn []
                    (let [next-seq (.incrementAndGet seq-counter)
                          opened (fn [all]
                                   (let [prior (some (fn [[ref s]]
                                                       (when (and (= account-id (:account-id s)) (open? reg s))
                                                         ref))
                                                     all)
                                         marked (cond-> all
                                                  prior (update prior assoc :state "failed" :failure "superseded"))
                                         kept (prune reg marked)]
                                     (vreset! ended (cond-> (apply dissoc marked (keys kept))
                                                      prior (assoc prior (marked prior))))
                                     (if (< (count kept) max-sessions)
                                       (do (vreset! inserted? true)
                                           (assoc kept setup {:member     member
                                                              :account-id account-id
                                                              :definition id
                                                              :state      "open"
                                                              :seq        next-seq
                                                              :expires-at expires-at}))
                                       (do (vreset! inserted? false)
                                           kept))))
                          after (swap! sessions opened)]
                      (when @inserted?
                        (swap! latest-seq assoc account-id next-seq))
                      after)))]
        (doseq [[ref s] @ended]
          (notify! reg ref s))
        (if (contains? all setup)
          (do (schedule-expiry! reg setup expires-at)
              {:setup setup :definition {:id id :name definition-name} :expires-at expires-at})
          {:error "busy"})))))

(defn fail!
  "Ends `setup` as `failed` with `reason` while it is open, such as
  `swamp_unavailable` or `start_refused` when discovery did not start.
  Returns true when it ended the session."
  [{:keys [sessions] :as reg} setup reason]
  (let [[old new] (swap-vals! sessions (fn [all]
                                         (if (open? reg (get all setup))
                                           (update all setup assoc :state "failed" :failure reason)
                                           all)))
        was-open? (open? reg (get old setup))]
    (when was-open?
      (notify! reg setup (get new setup)))
    was-open?))

(defn session
  "Returns `member`'s session `setup` as `{:state s}`, plus `:candidates`
  `[{:calendar-id :name :access-role}]` when `reported` or `:failure`
  when `failed`, or nil when the session is not the member's (or, with
  `account-id`, not bound to that link). States are `open`, `reported`,
  `failed` and `expired`. `:name` is nil when the broker stores no name
  for the calendar."
  ([{:keys [sessions] :as reg} member setup]
   (let [s (get @sessions setup)]
     (when (= member (:member s))
       (view reg s))))
  ([{:keys [sessions] :as reg} member account-id setup]
   (let [s (get @sessions setup)]
     (when (and (= member (:member s))
                (= account-id (:account-id s)))
       (view reg s)))))

(defn- superseded-by-newer?
  "Returns true when a newer session was opened for the same link as `s`."
  [all latest setup s]
  (let [acct (:account-id s)
        seq-n (long (or (:seq s) 0))]
    (or (> (long (get latest acct 0)) seq-n)
        (boolean
         (some (fn [[ref other]]
                 (and (not= ref setup)
                      (= acct (:account-id other))
                      (> (long (or (:seq other) 0)) seq-n)))
               all)))))

(defn submission-session
  "Returns the picker submission binding of `setup` for `member`'s link
  `account-id`:

  | `:status`     | when |
  |---------------|------|
  | `:missing`    | `setup` is unknown or was pruned |
  | `:foreign`    | `setup` belongs to another member or another link |
  | `:superseded` | a newer setup session was opened for `account-id` |
  | `:reported`   | ready to commit; includes `:candidates` |
  | `:open`       | discovery has not reported yet |
  | `:failed`     | discovery failed; includes `:failure` |
  | `:expired`    | the session expired before reporting |"
  [{:keys [sessions latest-seq] :as reg} member account-id setup]
  (let [all @sessions
        latest (if latest-seq @latest-seq {})
        s (get all setup)]
    (cond
      (nil? s) {:status :missing}
      (not= [member account-id] [(:member s) (:account-id s)]) {:status :foreign}
      (superseded-by-newer? all latest setup s) {:status :superseded}
      :else (let [{:keys [state candidates failure]} (view reg s)]
              (case state
                "reported" {:status :reported :candidates candidates}
                "open" {:status :open}
                "failed" {:status :failed :failure failure}
                "expired" {:status :expired})))))

(defn selection-gate
  "Returns `{:resolve f :unlock! g}` for serializing a picker save on
  `member`'s link `account-id` with [[open!]]. Calling `f` acquires the
  link's lock and returns [[submission-session]] for `setup`; calling
  `g` releases the lock once when held by the caller's thread."
  [reg member account-id setup]
  (let [lock (link-lock reg account-id)
        held (atom false)]
    {:resolve (fn []
                (.lock lock)
                (reset! held true)
                (if (and (string? setup) (re-matches setup-id-re setup))
                  (submission-session reg member account-id setup)
                  {:status :missing}))
     :unlock! (fn []
                (when (compare-and-set! held true false)
                  (.unlock lock)))}))

(defn picker-state
  "Returns the picker's signals for a session view from [[session]]:
  `state`, and `candidates` by `cal_` ID with display names or the
  failure `reason`."
  [{:keys [state candidates failure]}]
  (cond-> {"state" state}
    (= "reported" state) (assoc "candidates" (mapv (fn [{:keys [calendar-id name access-role]}]
                                                     {"calendarId" calendar-id
                                                      "name"       (or name "Unnamed calendar")
                                                      "accessRole" access-role})
                                                   candidates))
    (= "failed" state) (assoc "reason" failure)))

(defn- subscribe-session!
  [{:keys [sessions watchers] :as reg} member account-id check-account? setup f]
  (let [s (get @sessions setup)]
    (when (and (= member (:member s))
               (or (not check-account?) (= account-id (:account-id s))))
      (let [k (Object.)
            cancel #(do (swap! watchers drop-watcher setup k) nil)]
        (swap! watchers assoc-in [setup k] f)
        (if-let [s (get @sessions setup)]
          (do (notify! reg setup s)
              cancel)
          (cancel))))))

(defn subscribe!
  "Calls `f` once with the view of `member`'s session `setup` when it
  leaves `open`, at once when it already has. With `account-id`, requires
  `setup` to be bound to that link too. Returns a function that cancels
  the subscription and may be called any number of times, or nil when the
  session is not the member's (or link's) or is no longer held. `f` runs
  on the thread that ends the session and must return quickly; an
  exception it throws reaches no other subscriber."
  ([reg member setup f]
   (subscribe-session! reg member nil false setup f))
  ([reg member account-id setup f]
   (subscribe-session! reg member account-id true setup f)))

(defn- refusal
  "Returns why session `s` is not open for the binding, or nil."
  [reg s {:keys [member account-id definition-id]}]
  (cond
    (not (and s (= [member account-id definition-id] [(:member s) (:account-id s) (:definition s)]))) "setup"
    (expired? reg s) "setup_expired"
    (not= "open" (:state s)) "setup"))

(defn authorize-setup
  "Returns why a `calendar.calendarList.list` authorization for session
  `setup` is refused, or nil while the session is open for `:member`,
  `:account-id` and definition `:definition-id`: `setup`, or
  `setup_expired` past its expiry. Member, link and definition are
  checked first, and only an open session expires."
  [{:keys [sessions] :as reg} {:keys [setup] :as bound}]
  (refusal reg (get @sessions setup) bound))

;; Reports

(def ^:private base-keys #{"v" "op" "definition" "member" "accountId" "setup" "complete"})

(def ^:private entry-keys #{"providerId" "summary" "accessRole"})

(def ^:private access-roles #{"owner" "writer" "reader" "freeBusyReader"})

(def ^:private max-calendars 500)

(defn- error [e]
  {"v" 1 "ok" false "error" e})

(def ^:private strict-json
  (factory/make-json-factory (assoc factory/default-factory-options :strict-duplicate-detection true)))

(defn- decode
  "Returns `frame` as a string, or nil when it is not UTF-8."
  [^bytes frame]
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap frame)))
    (catch Exception _ nil)))

(defn- parse
  "Returns the one JSON object of `frame` with string keys, or nil."
  [^bytes frame]
  (when-let [s (decode frame)]
    (try
      (binding [factory/*json-factory* strict-json]
        (let [[m & more] (doall (json/parsed-seq (java.io.StringReader. s)))]
          (when (and (map? m) (empty? more)) m)))
      (catch Exception _ nil))))

(defn- shape-error
  "Returns the error of report `m` that leaves every session unchanged,
  or nil: `version`, `unsupported` or `malformed`, in that order."
  [m]
  (let [complete (m "complete")]
    (cond
      (not= 1 (m "v")) "version"
      (not= "report" (m "op")) "unsupported"
      (not (boolean? complete)) "malformed"
      (not= (conj base-keys (if complete "calendars" "failure")) (set (keys m))) "malformed"
      (not (and (string? (m "member")) (re-matches #"[a-z][a-z0-9-]{0,31}" (m "member")))) "malformed"
      (not (and (string? (m "accountId")) (string? (m "setup")))) "malformed"
      (and complete (not (sequential? (m "calendars")))) "malformed"
      (and (not complete) (not (and (string? (m "failure")) (re-matches #"[a-z_]{1,32}" (m "failure"))))) "malformed")))

(defn- definition-id
  "Returns the ID of `definition` when it is exactly `{id, name}` and maps
  to `member` in `definitions`, else nil."
  [definitions definition member]
  (when (and (map? definition)
             (= #{"id" "name"} (set (keys definition)))
             (contains? definitions [(definition "id") (definition "name") member]))
    (definition "id")))

(def ^:private refused-types
  #{Character/CONTROL Character/FORMAT Character/SURROGATE})

(defn- text?
  "Returns true when `s` is 1 to 1024 characters, none a control, format
  or unpaired surrogate character."
  [s]
  (and (string? s)
       (<= 1 (.codePointCount ^String s 0 (count s)) 1024)
       (not-any? #(refused-types (Character/getType (int %))) (.toArray (.codePoints ^String s)))))

(defn- entry? [e]
  (and (map? e)
       (= entry-keys (set (keys e)))
       (text? (e "providerId"))
       (or (nil? (e "summary")) (text? (e "summary")))
       (contains? access-roles (e "accessRole"))))

(defn- calendars-error
  "Returns why the calendars of a complete report fail the session, or
  nil: `too_many` or `malformed`."
  [calendars]
  (cond
    (< max-calendars (count calendars)) "too_many"
    (not (every? entry? calendars)) "malformed"
    (not= (count calendars) (count (set (map #(get % "providerId") calendars)))) "malformed"))

(defn- lower [s]
  (.toLowerCase ^String s Locale/ROOT))

(defn- stored-name
  "Returns the name the broker keeps for `summary`, or nil when it is
  blank or names any calendar of the report, ignoring case."
  [provider-ids summary]
  (when (and summary
             (not (str/blank? summary))
             (not-any? #(str/includes? (lower summary) %) provider-ids))
    summary))

(defn- claim!
  "Takes `setup` from `open` to `claimed` when it is open for `bound`.
  Returns nil on success, else the error: `setup` or `setup_expired`."
  [{:keys [sessions] :as reg} setup bound]
  (let [refused (volatile! nil)]
    (swap! sessions (fn [all]
                      (if (vreset! refused (refusal reg (get all setup) bound))
                        all
                        (assoc-in all [setup :state] "claimed"))))
    @refused))

(defn- finish!
  "Ends claimed session `setup` with `outcome`, a map of `:state` and
  `:candidates` or `:failure`, and notifies its watchers."
  [{:keys [sessions] :as reg} setup outcome]
  (notify! reg setup (get (swap! sessions update setup merge outcome) setup)))

(defn- publish!
  "Mints the candidates of `calendars` for the claimed session and ends
  it. Returns the answer."
  [{:keys [store] :as reg} setup member account-id calendars]
  (let [provider-ids (mapv #(get % "providerId") calendars)
        lowered (mapv lower provider-ids)
        minted (try
                 (store/write! store {:command    :google/calendar-ids
                                      :member     member
                                      :account-id account-id
                                      :google-ids provider-ids})
                 (catch Exception e
                   (binding [*out* *err*]
                     (println "setup: store failed:" (.getSimpleName (class e))))
                   {:outcome "unavailable"}))]
    (case (:outcome minted)
      "ok" (let [ids (:calendar-ids minted)]
             (finish! reg setup {:state      "reported"
                                 :candidates (mapv (fn [c]
                                                     {:calendar-id (ids (c "providerId"))
                                                      :name        (stored-name lowered (c "summary"))
                                                      :access-role (c "accessRole")})
                                                   calendars)})
             {"v" 1 "ok" true "state" "reported" "count" (count calendars)})
      "not_found" (do (finish! reg setup {:state "failed" :failure "not_found"})
                      (error "setup"))
      (do (finish! reg setup {:state "failed" :failure "unavailable"})
          (error "unavailable")))))

(defn- consume!
  "Ends claimed session `setup` with the outcome of report `m` and returns
  the answer."
  [reg setup m]
  (let [calendars (m "calendars")]
    (if-not (m "complete")
      (do (finish! reg setup {:state "failed" :failure (m "failure")})
          {"v" 1 "ok" true "state" "failed"})
      (if-let [e (calendars-error calendars)]
        (do (finish! reg setup {:state "failed" :failure e})
            (error e))
        (publish! reg setup (m "member") (m "accountId") calendars)))))

(defn report!
  "Returns the answer to report `frame`, the bytes of one line without its
  newline, from the peer the setup socket serves. A report that names an
  open session consumes it whatever its outcome; one that names no open
  session of its member, link and definition changes nothing."
  [{:keys [definitions] :as reg} frame]
  (let [m (parse frame)
        id (when m (definition-id definitions (m "definition") (m "member")))]
    (or (when-not m (error "malformed"))
        (some-> (shape-error m) error)
        (when-not id (error "definition"))
        (some-> (claim! reg (m "setup") {:member (m "member") :account-id (m "accountId") :definition-id id})
                error)
        (consume! reg (m "setup") m))))

;; Socket

(defn- serve-connection [{:keys [peer-user registry] :as conn}]
  (let [peer (listener/peer-user (:channel conn))]
    (if (not= peer-user peer)
      (do (listener/log! conn "refused peer" (pr-str peer))
          (listener/answer! conn (error "peer")))
      (let [frame (listener/next-frame! conn)]
        (listener/answer! conn (cond
                                 (= ::listener/too-long frame) (error "too_large")
                                 (= ::listener/timeout frame) (error "timeout")
                                 (bytes? frame) (report! registry frame)
                                 :else (error "malformed")))))))

(defn start!
  "Listens on the unix socket at `path` and answers setup reports into
  `registry`. Replaces a stale socket file and sets its mode to 0660; the
  group comes from the setgid directory. Each connection carries one
  frame and gets one answer. Returns a server for [[stop-server!]].

  Options:

  | key                | description |
  |--------------------|-------------|
  | `:peer-user`       | The only user served (default `household-swamp`) |
  | `:read-timeout-ms` | Time from accept for the frame to arrive (default 10000) |
  | `:max-frame`       | Longest frame in bytes, with its newline (default 1048576) |
  | `:max-connections` | Connections served at once (default 2) |"
  [registry path {:keys [peer-user read-timeout-ms max-frame max-connections]
                  :or   {peer-user       "household-swamp"
                         read-timeout-ms 10000
                         max-frame       1048576
                         max-connections 2}}]
  (listener/start! path {:name            "setup"
                         :serve           serve-connection
                         :registry        registry
                         :peer-user       peer-user
                         :busy-answer     (error "unavailable")
                         :read-timeout-ms read-timeout-ms
                         :max-line        (dec max-frame)
                         :max-connections max-connections}))

(defn stop-server!
  "Closes the setup server and its connections, and removes its socket
  file."
  [server]
  (listener/stop! server))
