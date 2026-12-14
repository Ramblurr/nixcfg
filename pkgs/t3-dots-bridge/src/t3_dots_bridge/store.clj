(ns t3-dots-bridge.store
  "The phone's conversation history and the bridge's own state, in one SQLite file.

  `events` holds every conversation event the phone can see. An event keeps
  its `seq` for life; a change to it is stamped `changed`, a number from the
  same counter. It is the only source for `welcome`, `history_page` and replay. `kv` holds
  bridge state, such as the T3 read cursor and the T3 item to event id map.
  `outbox` holds the work the phone handed over and T3 has not taken yet, per
  chat and in order. `uploads` holds the files the phone uploaded. Files and
  voice notes live beside the database: the agent's named by event id, the
  phone's by upload id."
  (:require [babashka.fs :as fs]
            [babashka.sqlite :as sqlite]
            [cheshire.core :as json])
  (:import [java.io InputStream]
           [java.security MessageDigest]))

(def ^:private run-at-sql
  "When a run started, or was asked for when it never started, in ms since the epoch."
  "COALESCE(json_extract(data, '$.started-at'), json_extract(data, '$.requested-at'))")

(def ^:private unread-delegate-sql
  "The condition on table `subagents` of a delegated task whose child thread the bridge has not read
  since it ended."
  "thread IS NOT NULL AND json_extract(data, '$.origin') = 'delegated' AND json_extract(data, '$.\"read?\"') IS NOT 1")

(defn open!
  "Open or create the store in `state-dir`, creating missing directories with mode 0700. Return a store handle.

  Every function in this namespace serializes on the handle's `:lock`, so
  callers can share one handle between threads."
  [state-dir]
  (fs/create-dirs (fs/path state-dir "blobs") {:posix-file-permissions "rwx------"})
  (let [db (sqlite/open (str (fs/path state-dir "bridge.sqlite")) {})]
    (sqlite/query db "PRAGMA journal_mode=WAL")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS events (seq INTEGER PRIMARY KEY, id TEXT NOT NULL, chat TEXT NOT NULL, data TEXT NOT NULL, changed INTEGER)")
    (when-not (some #(= "changed" (:name %)) (sqlite/query db "PRAGMA table_info(events)"))
      (sqlite/execute! db "ALTER TABLE events ADD COLUMN changed INTEGER"))
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS events_id ON events(id)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS events_changed ON events(changed)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS events_chat ON events(chat, seq)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS kv (k TEXT PRIMARY KEY, v TEXT NOT NULL)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS outbox (n INTEGER PRIMARY KEY AUTOINCREMENT, chat TEXT NOT NULL, work TEXT NOT NULL)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS uploads (id TEXT PRIMARY KEY, size INTEGER NOT NULL, sha256 TEXT NOT NULL, t3 TEXT)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS runs (id TEXT PRIMARY KEY, thread TEXT NOT NULL, ordinal INTEGER NOT NULL, data TEXT NOT NULL)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS runs_thread ON runs(thread, ordinal)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS steps (id TEXT PRIMARY KEY, thread TEXT NOT NULL, run TEXT NOT NULL, at INTEGER NOT NULL, ordinal INTEGER NOT NULL, updated INTEGER NOT NULL, data TEXT NOT NULL)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS steps_thread ON steps(thread, at, ordinal, id)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS steps_run ON steps(run, at, ordinal, id)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS subagents (id TEXT PRIMARY KEY, run TEXT NOT NULL, thread TEXT, data TEXT NOT NULL)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS subagents_run ON subagents(run)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS subagents_thread ON subagents(thread)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS child_runs (run TEXT PRIMARY KEY, thread TEXT NOT NULL, task TEXT)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS child_runs_task ON child_runs(task)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS provider_turns (turn TEXT PRIMARY KEY, thread TEXT NOT NULL, run TEXT NOT NULL, at INTEGER, input INTEGER NOT NULL, output INTEGER NOT NULL, cached INTEGER NOT NULL, partial INTEGER NOT NULL)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS provider_turns_run ON provider_turns(run)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS provider_turns_thread ON provider_turns(thread, at)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS provider_turns_at ON provider_turns(at)")
    (sqlite/execute! db (str "CREATE INDEX IF NOT EXISTS runs_at ON runs(thread, " run-at-sql ")"))
    (sqlite/execute! db (str "CREATE INDEX IF NOT EXISTS subagents_unread ON subagents(json_extract(data, '$.at')) WHERE " unread-delegate-sql))
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS approvals (id TEXT PRIMARY KEY, thread TEXT NOT NULL, created INTEGER NOT NULL, pending INTEGER NOT NULL, data TEXT NOT NULL)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS approvals_thread ON approvals(thread, pending, created, id)")
    {:db db :lock (Object.) :after-commit (atom nil) :blob-dir (fs/path state-dir "blobs")}))

(defn close!
  "Close the database of `store`."
  [{:keys [db lock]}]
  (locking lock (sqlite/close! db)))

(defn transaction
  "Call `f` in one transaction while holding the store's lock, so no other
  store call interleaves. Return its value; roll back when it throws.

  A nested call joins the outer transaction. The thunks [[after-commit!]] gets
  inside run after the commit, in order, still under the lock."
  [{:keys [db lock after-commit]} f]
  (locking lock
    (if @after-commit
      (f)
      (let [[result thunks] (try
                              (reset! after-commit [])
                              (sqlite/with-transaction db [(f) @after-commit])
                              (finally (reset! after-commit nil)))]
        (doseq [thunk thunks] (thunk))
        result))))

(defn after-commit!
  "Call `thunk` once the current [[transaction]] commits, or now outside one."
  [{:keys [lock after-commit]} thunk]
  (locking lock
    (if @after-commit (swap! after-commit conj thunk) (thunk))))

(defn- decode [row] (json/parse-string (:data row) true))

(defn last-seq
  "Return the counter's current value: the highest `seq` or `changed`, or 0 for an empty store."
  [{:keys [db lock]}]
  (locking lock
    (:n (first (sqlite/query db "SELECT MAX((SELECT COALESCE(MAX(seq), 0) FROM events), (SELECT COALESCE(MAX(changed), 0) FROM events)) AS n")))))

(defn append!
  "Store `event`, which must carry `:id` and `:chat`, under the next number of
  the counter. Return it with its `:seq`."
  [{:keys [db] :as store} event]
  (transaction store
               (fn []
                 (let [event (assoc event :seq (inc (last-seq store)))]
                   (sqlite/execute! db ["INSERT INTO events (seq, id, chat, data) VALUES (?, ?, ?, ?)"
                                        (:seq event) (:id event) (:chat event) (json/generate-string event)])
                   event))))

(defn event
  "Return the stored event with `id`, or nil."
  [{:keys [db lock]} id]
  (locking lock
    (some-> (first (sqlite/query db ["SELECT data FROM events WHERE id = ?" id])) decode)))

(defn update-event!
  "Replace the stored event with `id` by `(apply f event args)`, keeping its
  `seq`, and stamp it changed with the next number of the counter. Return the
  new event, or nil."
  [{:keys [db] :as store} id f & args]
  (transaction store
               (fn []
                 (when-let [old (event store id)]
                   (let [new (assoc (apply f old args) :seq (:seq old))]
                     (sqlite/execute! db ["UPDATE events SET data = ?, changed = ? WHERE seq = ?"
                                          (json/generate-string new) (inc (last-seq store)) (:seq old)])
                     new)))))

(defn page
  "Return `[events has-more]`: up to `limit` events of `chat` before `before-seq`, oldest first.

  A nil `before-seq` returns the newest page."
  [{:keys [db lock]} chat before-seq limit]
  (locking lock
    (let [rows (sqlite/query db ["SELECT data FROM events WHERE chat = ? AND seq < ? ORDER BY seq DESC LIMIT ?"
                                 chat (or before-seq Long/MAX_VALUE) (inc limit)])]
      [(mapv decode (reverse (take limit rows))) (> (count rows) limit)])))

(defn since
  "Return up to `limit` events of every chat added or changed after `seq`, in
  `seq` order, or nil when more exist."
  [{:keys [db lock]} seq limit]
  (locking lock
    (let [rows (sqlite/query db ["SELECT data FROM events WHERE seq > ? OR changed > ? ORDER BY seq LIMIT ?" seq seq (inc limit)])]
      (when (<= (count rows) limit) (mapv decode rows)))))

(defn latest-phone-message
  "Return the newest message the phone sent in `chat`, the newest event with a `:client_id`, or nil."
  [{:keys [db lock]} chat]
  (locking lock
    (some-> (first (sqlite/query db ["SELECT data FROM events WHERE chat = ? AND json_extract(data, '$.type') = 'message' AND json_extract(data, '$.client_id') IS NOT NULL ORDER BY seq DESC LIMIT 1" chat]))
            decode)))

(defn kv
  "Return the value stored under `k`, or `default`."
  ([store k] (kv store k nil))
  ([{:keys [db lock]} k default]
   (locking lock
     (if-let [row (first (sqlite/query db ["SELECT v FROM kv WHERE k = ?" k]))]
       (json/parse-string (:v row) true)
       default))))

(defn kv-keys
  "Return the keys that start with `prefix`."
  [{:keys [db lock]} prefix]
  (locking lock
    (mapv :k (sqlite/query db ["SELECT k FROM kv WHERE substr(k, 1, ?) = ?" (count prefix) prefix]))))

(defn kv-put!
  "Store `v`, any JSON value, under `k`. A nil `v` removes `k`."
  [{:keys [db lock]} k v]
  (locking lock
    (if (nil? v)
      (sqlite/execute! db ["DELETE FROM kv WHERE k = ?" k])
      (sqlite/execute! db ["INSERT INTO kv (k, v) VALUES (?, ?) ON CONFLICT(k) DO UPDATE SET v = excluded.v" k (json/generate-string v)]))
    v))

(defn outbox-put!
  "Add `work`, any JSON value, to the end of the outbox of `chat`. Return its entry number `n`."
  [{:keys [db lock]} chat work]
  (locking lock
    (:last-insert-rowid (sqlite/execute! db ["INSERT INTO outbox (chat, work) VALUES (?, ?)" chat (json/generate-string work)]))))

(defn outbox-first
  "Return `{:n :work}` for the oldest work in the outbox of `chat`, or nil."
  [{:keys [db lock]} chat]
  (locking lock
    (some-> (first (sqlite/query db ["SELECT n, work FROM outbox WHERE chat = ? ORDER BY n LIMIT 1" chat]))
            (update :work json/parse-string true))))

(defn outbox-done!
  "Remove outbox entry `n`."
  [{:keys [db lock]} n]
  (locking lock
    (sqlite/execute! db ["DELETE FROM outbox WHERE n = ?" n])))

(defn write-blob!
  "Write `bytes` as the blob of event `id` with file `suffix`. Return the blob name."
  [{:keys [blob-dir]} id suffix bytes]
  (let [blob-name (str id suffix)]
    (fs/write-bytes (fs/path blob-dir blob-name) bytes)
    blob-name))

(defn blob-path
  "Return the path of blob `blob-name`, or nil when it is missing."
  [{:keys [blob-dir]} blob-name]
  (when blob-name
    (let [path (fs/path blob-dir (fs/file-name blob-name))]
      (when (fs/regular-file? path) path))))

(defn read-blob
  "Return the bytes of blob `blob-name`, or nil when it is missing."
  [store blob-name]
  (some-> (blob-path store blob-name) fs/read-all-bytes))

;; An upload is a file the phone sent before the message that carries it:
;; `{:id :size :sha256 :blob :t3}`. `:id` is the phone's, `:blob` the blob
;; holding the bytes, `:t3` T3's attachment for them once T3 has them, else nil.

(defn upload
  "Return upload `id`, or nil."
  [{:keys [db lock]} id]
  (locking lock
    (when-let [{:keys [size sha256 t3]} (first (sqlite/query db ["SELECT size, sha256, t3 FROM uploads WHERE id = ?" id]))]
      {:id id :size size :sha256 sha256 :blob (str "up-" id) :t3 (some-> t3 (json/parse-string true))})))

(defn- hex [^bytes bs]
  (apply str (map #(format "%02x" %) bs)))

(defn put-upload!
  "Store the bytes `in` yields as upload `id`, streaming them to disk. Return
  `[outcome upload]`: `:created`, `:same` when upload `id` already holds these
  bytes, or `:conflict` when it holds others, which it keeps."
  [{:keys [db blob-dir] :as store} id ^InputStream in]
  (let [part (fs/path blob-dir (str ".part-" (random-uuid)))
        digest (MessageDigest/getInstance "SHA-256")
        buf (byte-array 65536)]
    (try
      (with-open [out (java.io.FileOutputStream. (str part))]
        (loop []
          (let [n (.read in buf)]
            (when (pos? n)
              (.update digest buf 0 n)
              (.write out buf 0 n)
              (recur)))))
      (let [size (fs/size part)
            sha256 (hex (.digest digest))]
        (transaction store
                     (fn []
                       (if-let [old (upload store id)]
                         [(if (= [size sha256] [(:size old) (:sha256 old)]) :same :conflict) old]
                         (do (fs/move part (fs/path blob-dir (str "up-" id)) {:replace-existing true :atomic-move true})
                             (sqlite/execute! db ["INSERT INTO uploads (id, size, sha256) VALUES (?, ?, ?)" id size sha256])
                             [:created (upload store id)])))))
      (finally (fs/delete-if-exists part)))))

(defn upload-t3!
  "Keep `attachment`, T3's attachment for the bytes of upload `id`."
  [{:keys [db lock]} id attachment]
  (locking lock
    (sqlite/execute! db ["UPDATE uploads SET t3 = ? WHERE id = ?" (json/generate-string attachment) id])))

;; Activity: the runs of each followed T3 thread, their steps, subagents and token counts, as
;; `t3-dots-bridge.runs` keeps them. Each record is a JSON map; the columns are keys and sort keys.
;;
;; Steps and token counts are read by scope: `[:run id]`, the main thread's run `id`; `[:thread t]`,
;; every one of child thread `t`, a native subagent's; or `[:task t id original?]`, those of the runs of
;; child thread `t` that work on delegated task `id`. A follow-up to a delegated task runs in the same
;; child thread as the task, under a task of its own; `child_runs` maps each child run to its task, or
;; to none for a run of the thread's original task, which is `original?`.

(defn- scope-sql
  "Return `[where params]`, the SQL condition on table `steps` or `provider_turns` of `scope`."
  [[kind a b original?]]
  (case kind
    :run ["run = ?" [a]]
    :thread ["thread = ?" [a]]
    :task [(str "thread = ? AND (run IN (SELECT run FROM child_runs WHERE task = ?)"
                " OR (? AND run NOT IN (SELECT run FROM child_runs WHERE thread = ? AND task IS NOT NULL)))")
           [a b (if original? 1 0) a]]))

(defn run
  "Return run `id`, or nil."
  [{:keys [db lock]} id]
  (some-> (locking lock (first (sqlite/query db ["SELECT data FROM runs WHERE id = ?" id]))) decode))

(defn put-run!
  "Store `run`, a map with `:id`, `:thread` and `:ordinal`, in place of run `(:id run)`. Return it."
  [{:keys [db lock]} run]
  (locking lock
    (sqlite/execute! db ["INSERT INTO runs (id, thread, ordinal, data) VALUES (?, ?, ?, ?)
                          ON CONFLICT(id) DO UPDATE SET thread = excluded.thread, ordinal = excluded.ordinal, data = excluded.data"
                         (:id run) (:thread run) (:ordinal run) (json/generate-string run)])
    run))

(defn runs-page
  "Return up to `limit` runs of `thread` with an ordinal below `before`, nil for none, newest first."
  [{:keys [db lock]} thread before limit]
  (locking lock
    (mapv decode (sqlite/query db ["SELECT data FROM runs WHERE thread = ? AND ordinal < ? ORDER BY ordinal DESC LIMIT ?"
                                   thread (or before Long/MAX_VALUE) limit]))))

(defn untitled-runs
  "Return the runs of `thread` that ended after `since`, in ms since the epoch, and have no title
  from the model, newest first."
  [{:keys [db lock]} thread since]
  (locking lock
    (mapv decode (sqlite/query db ["SELECT data FROM runs WHERE thread = ? AND json_extract(data, '$.ended-at') > ?
                                    AND json_extract(data, '$.titled') IS NOT 'model' ORDER BY ordinal DESC"
                                   thread since]))))

(defn put-step!
  "Store `step`, a map with `:id`, of `run` in `thread`, sorted by `at` then `ordinal`, as T3 last
  updated it at `updated`, in ms since the epoch. A step stored from a later update stays. Return
  true when it changed."
  [{:keys [db lock]} thread run at ordinal updated step]
  (locking lock
    (let [data (json/generate-string step)
          old (first (sqlite/query db ["SELECT thread, run, at, ordinal, updated, data FROM steps WHERE id = ?" (:id step)]))]
      (when (and (not= old {:thread thread :run run :at at :ordinal ordinal :updated updated :data data})
                 (or (nil? old) (<= (:updated old) updated)))
        (sqlite/execute! db ["INSERT INTO steps (id, thread, run, at, ordinal, updated, data) VALUES (?, ?, ?, ?, ?, ?, ?)
                              ON CONFLICT(id) DO UPDATE SET thread = excluded.thread, run = excluded.run, at = excluded.at,
                              ordinal = excluded.ordinal, updated = excluded.updated, data = excluded.data"
                             (:id step) thread run at ordinal updated data])
        true))))

(defn steps-page
  "Return `[steps more?]`: the newest `limit` steps of `scope` that sort before `before`
  (`[at ordinal id]`, nil for none), oldest first. Each step has its sort key as `::key`."
  [{:keys [db lock]} scope before limit]
  (locking lock
    (let [[at ordinal id] (or before [Long/MAX_VALUE 0 ""])
          [where params] (scope-sql scope)
          rows (sqlite/query db (into [(str "SELECT data, at, ordinal, id FROM steps WHERE " where
                                            " AND (at, ordinal, id) < (?, ?, ?) ORDER BY at DESC, ordinal DESC, id DESC LIMIT ?")]
                                      (concat params [at ordinal id (inc limit)])))]
      [(mapv #(assoc (decode %) ::key [(:at %) (:ordinal %) (:id %)]) (reverse (take limit rows)))
       (> (count rows) limit)])))

(defn step-counts
  "Return `{:steps :failed}`, how many steps run `run` has in `thread` and how many failed."
  [{:keys [db lock]} thread run]
  (locking lock
    (first (sqlite/query db ["SELECT COUNT(*) AS steps, COALESCE(SUM(json_extract(data, '$.status') = 'failed'), 0) AS failed
                              FROM steps WHERE thread = ? AND run = ?" thread run]))))

(defn put-subagent!
  "Store `subagent`, a map with `:id`, `:run` and its `:child-thread` or nil, in place of subagent
  `(:id subagent)`."
  [{:keys [db lock]} subagent]
  (locking lock
    (sqlite/execute! db ["INSERT INTO subagents (id, run, thread, data) VALUES (?, ?, ?, ?)
                          ON CONFLICT(id) DO UPDATE SET run = excluded.run, thread = excluded.thread, data = excluded.data"
                         (:id subagent) (:run subagent) (:child-thread subagent) (json/generate-string subagent)])))

(defn subagent
  "Return subagent `id`, or nil."
  [{:keys [db lock]} id]
  (some-> (locking lock (first (sqlite/query db ["SELECT data FROM subagents WHERE id = ?" id]))) decode))

(defn subagents-of
  "Return the subagents of run `run`, the first launched first."
  [{:keys [db lock]} run]
  (mapv decode (locking lock (sqlite/query db ["SELECT data FROM subagents WHERE run = ? ORDER BY json_extract(data, '$.at'), id" run]))))

(defn subagents-in
  "Return the subagents whose child thread is `thread`, the first launched first: a delegated task,
  then its follow-ups."
  [{:keys [db lock]} thread]
  (locking lock
    (mapv decode (sqlite/query db ["SELECT data FROM subagents WHERE thread = ? ORDER BY json_extract(data, '$.at'), id" thread]))))

(defn unread-delegates
  "Return the ended delegated tasks launched after `since`, in ms since the epoch, whose child thread
  the bridge has not read since they ended."
  [{:keys [db lock]} since]
  (locking lock
    (mapv decode (sqlite/query db [(str "SELECT data FROM subagents WHERE " unread-delegate-sql
                                        " AND json_extract(data, '$.at') > ?
                                        AND json_extract(data, '$.status') IN ('completed', 'failed', 'stopped')")
                                   since]))))

(defn put-child-run!
  "Keep that run `run` of child thread `thread` works on delegated task `task`, or on the thread's
  original task when nil. A task once known stays."
  [{:keys [db lock]} thread run task]
  (locking lock
    (sqlite/execute! db ["INSERT INTO child_runs (run, thread, task) VALUES (?, ?, ?)
                          ON CONFLICT(run) DO UPDATE SET task = COALESCE(excluded.task, child_runs.task)"
                         run thread task])))

(defn child-run-task
  "Return the delegated task child run `run` works on, nil for the thread's original task or a run
  the store does not know."
  [{:keys [db lock]} run]
  (locking lock
    (:task (first (sqlite/query db ["SELECT task FROM child_runs WHERE run = ?" run])))))

(defn put-turn-usage!
  "Store the token counts of provider turn `turn` of `run` in `thread`, which started at `at`, in ms
  since the epoch."
  [{:keys [db lock]} {:keys [turn thread run at input output cached partial?]}]
  (locking lock
    (sqlite/execute! db ["INSERT INTO provider_turns (turn, thread, run, at, input, output, cached, partial) VALUES (?, ?, ?, ?, ?, ?, ?, ?)
                          ON CONFLICT(turn) DO UPDATE SET thread = excluded.thread, run = excluded.run, at = excluded.at,
                          input = excluded.input, output = excluded.output, cached = excluded.cached, partial = excluded.partial"
                         turn thread run at input output cached (if partial? 1 0)])))

(def ^:private usage-columns
  "SUM(input) AS input, SUM(output) AS output, SUM(cached) AS cached, MAX(partial) AS partial, COUNT(*) AS turns")

(defn- usage-row [{:keys [partial] :as row}]
  (-> row (dissoc :partial) (assoc :partial? (= 1 partial))))

(defn usage-sum
  "Return `{:input :output :cached :partial? :turns}` summed over the turns of `scope`."
  [{:keys [db lock]} scope]
  (let [[where params] (scope-sql scope)
        row (locking lock
              (first (sqlite/query db (into [(str "SELECT COALESCE(SUM(input), 0) AS input, COALESCE(SUM(output), 0) AS output,
                                                   COALESCE(SUM(cached), 0) AS cached, COALESCE(MAX(partial), 0) AS partial,
                                                   COUNT(*) AS turns FROM provider_turns WHERE " where)]
                                            params))))]
    (usage-row row)))

;; Usage windows: the turns of a thread and of its delegated tasks that started in a window, summed
;; per hour since the epoch and run, and the runs that started in it. Each read walks the window
;; through an index on its timestamp, so it costs what the window holds, not the thread's lifetime.

(def ^:private window-sql
  {:turns
   (str "SELECT g.hour, g.run, r.ordinal, json_extract(r.data, '$.origin') AS origin,
                g.input, g.output, g.cached, g.partial, g.turns
         FROM (SELECT at / 3600000 AS hour, run, " usage-columns "
               FROM provider_turns WHERE thread = ? AND at >= ? AND at < ? GROUP BY hour, run) g
         LEFT JOIN runs r ON r.id = g.run")
   ;; A child run works on the task `child_runs` names, else on the thread's original task, the first.
   :delegate-turns
   (str "SELECT d.hour, s.run, r.ordinal, " usage-columns "
         FROM (SELECT p.at / 3600000 AS hour, p.input, p.output, p.cached, p.partial,
                      COALESCE((SELECT c.task FROM child_runs c WHERE c.run = p.run AND c.task IS NOT NULL),
                               (SELECT o.id FROM subagents o WHERE o.thread = p.thread
                                ORDER BY json_extract(o.data, '$.at'), o.id LIMIT 1)) AS task
               FROM provider_turns p WHERE p.at >= ? AND p.at < ? AND p.thread != ?) d
         JOIN subagents s ON s.id = d.task
         JOIN runs r ON r.id = s.run
         WHERE r.thread = ? AND json_extract(s.data, '$.origin') = 'delegated'
         GROUP BY d.hour, s.run")
   :runs-started
   (str "SELECT " run-at-sql " / 3600000 AS hour, COUNT(*) AS runs FROM runs
         WHERE thread = ? AND " run-at-sql " >= ? AND " run-at-sql " < ? GROUP BY hour")
   ;; A delegated task launched before the window's end that is unread may have turns in it: it still
   ;; runs, or it changed during the window. The store keeps the subagents of the main thread only.
   :unread-delegate
   (str "SELECT DISTINCT run FROM subagents WHERE " unread-delegate-sql " AND json_extract(data, '$.at') < ?
         AND (json_extract(data, '$.status') NOT IN ('completed', 'failed', 'stopped') OR json_extract(data, '$.updated') >= ?)")})

(defn usage-window
  "Return the usage of thread `thread` from `from` to `to`, in ms since the epoch:

  - `:turns`, the thread's own turns that started in the window, summed per hour and run, each
    `{:hour :run :ordinal :origin :input :output :cached :partial? :turns}`, `:origin` that of the
    message that started the run;
  - `:delegate-turns`, the same of the turns of its runs' delegated tasks, per hour and the run
    that launched the task, without `:origin`;
  - `:runs-started`, a map of hour to how many of its runs started, or were asked for when they
    never started, in that hour;
  - `:unread-runs`, the set of runs with a delegated task that may have turns in the window and has
    not been read since it ended.

  An hour counts hours since the epoch."
  [{:keys [db lock]} thread from to]
  (let [{:keys [turns delegate-turns runs-started unread-delegate]}
        (locking lock
          {:turns (sqlite/query db [(:turns window-sql) thread from to])
           :delegate-turns (sqlite/query db [(:delegate-turns window-sql) from to thread thread])
           :runs-started (sqlite/query db [(:runs-started window-sql) thread from to])
           :unread-delegate (sqlite/query db [(:unread-delegate window-sql) to from])})]
    {:turns (mapv usage-row turns)
     :delegate-turns (mapv usage-row delegate-turns)
     :runs-started (into {} (map (juxt :hour :runs)) runs-started)
     :unread-runs (set (map :run unread-delegate))}))

;; Approvals: the requests for the user's approval in each followed T3 thread, as
;; `t3-dots-bridge.approvals` keeps them, a JSON map each, sorted by when T3 made them.

(defn approval
  "Return approval `id`, or nil."
  [{:keys [db lock]} id]
  (locking lock
    (some-> (first (sqlite/query db ["SELECT data FROM approvals WHERE id = ?" id])) decode)))

(defn put-approval!
  "Store `approval`, a map with `:id`, `:status` and `:created-at`, of `thread` in place of approval
  `(:id approval)`."
  [{:keys [db lock]} thread {:keys [id status created-at] :as approval}]
  (locking lock
    (sqlite/execute! db ["INSERT INTO approvals (id, thread, created, pending, data) VALUES (?, ?, ?, ?, ?)
                          ON CONFLICT(id) DO UPDATE SET thread = excluded.thread, created = excluded.created,
                          pending = excluded.pending, data = excluded.data"
                         id thread (or created-at 0) (if (= "pending" status) 1 0) (json/generate-string approval)])))

(defn approvals
  "Return up to `limit` approvals of `thread`, pending or not as `pending?` says, that sort before
  `before` (`[created id]`, nil for none), newest first. Each has its sort key as `::key`."
  [{:keys [db lock]} thread pending? before limit]
  (locking lock
    (let [[created id] (or before [Long/MAX_VALUE ""])]
      (mapv #(assoc (decode %) ::key [(:created %) (:id %)])
            (sqlite/query db ["SELECT data, created, id FROM approvals WHERE thread = ? AND pending = ? AND (created, id) < (?, ?)
                               ORDER BY created DESC, id DESC LIMIT ?"
                              thread (if pending? 1 0) created id limit])))))
