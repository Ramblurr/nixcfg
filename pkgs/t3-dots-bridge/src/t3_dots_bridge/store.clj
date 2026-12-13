(ns t3-dots-bridge.store
  "The phone's conversation history and the bridge's own state, in one SQLite file.

  `events` holds every conversation event the phone can see, numbered by `seq`.
  It is the only source for `welcome`, `history_page` and replay. `kv` holds
  bridge state, such as the T3 read cursor and the T3 item to event id map.
  `outbox` holds the work the phone handed over and T3 has not taken yet, per
  chat and in order. Files and voice notes live beside the database, named by
  event id."
  (:require [babashka.fs :as fs]
            [babashka.sqlite :as sqlite]
            [cheshire.core :as json]))

(defn open!
  "Open or create the store in `state-dir`. Return a store handle.

  Every function in this namespace serializes on the handle's `:lock`, so
  callers can share one handle between threads."
  [state-dir]
  (fs/create-dirs (fs/path state-dir "blobs"))
  (let [db (sqlite/open (str (fs/path state-dir "bridge.sqlite")) {})]
    (sqlite/query db "PRAGMA journal_mode=WAL")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS events (seq INTEGER PRIMARY KEY, id TEXT NOT NULL, chat TEXT NOT NULL, data TEXT NOT NULL)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS events_id ON events(id)")
    (sqlite/execute! db "CREATE INDEX IF NOT EXISTS events_chat ON events(chat, seq)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS kv (k TEXT PRIMARY KEY, v TEXT NOT NULL)")
    (sqlite/execute! db "CREATE TABLE IF NOT EXISTS outbox (n INTEGER PRIMARY KEY AUTOINCREMENT, chat TEXT NOT NULL, work TEXT NOT NULL)")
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

(defn append!
  "Store `event`, which must carry `:id` and `:chat`. Return it with its new `:seq`."
  [{:keys [db] :as store} event]
  (transaction store
               (fn []
                 (let [{:keys [last-insert-rowid]}
                       (sqlite/execute! db ["INSERT INTO events (id, chat, data) VALUES (?, ?, '{}')" (:id event) (:chat event)])
                       event (assoc event :seq last-insert-rowid)]
                   (sqlite/execute! db ["UPDATE events SET data = ? WHERE seq = ?" (json/generate-string event) last-insert-rowid])
                   event))))

(defn event
  "Return the stored event with `id`, or nil."
  [{:keys [db lock]} id]
  (locking lock
    (some-> (first (sqlite/query db ["SELECT data FROM events WHERE id = ? ORDER BY seq DESC LIMIT 1" id])) decode)))

(defn update-event!
  "Replace the stored event with `id` by `(apply f event args)`. Return the new event, or nil."
  [{:keys [db lock] :as store} id f & args]
  (locking lock
    (when-let [old (event store id)]
      (let [new (apply f old args)]
        (sqlite/execute! db ["UPDATE events SET data = ? WHERE seq = ?" (json/generate-string new) (:seq old)])
        new))))

(defn reissue!
  "Replace the stored event with the id of `event` by `event` under a new
  `seq`, so an app that saw the old one gets it again. Return it with its new `:seq`."
  [{:keys [db] :as store} event]
  (transaction store
               (fn []
                 (let [new (append! store (dissoc event :seq))]
                   (sqlite/execute! db ["DELETE FROM events WHERE id = ? AND seq < ?" (:id event) (:seq new)])
                   new))))

(defn last-seq
  "Return the highest `seq`, or 0 for an empty store."
  [{:keys [db lock]}]
  (locking lock
    (:s (first (sqlite/query db "SELECT COALESCE(MAX(seq), 0) AS s FROM events")))))

(defn page
  "Return `[events has-more]`: up to `limit` events of `chat` before `before-seq`, oldest first.

  A nil `before-seq` returns the newest page."
  [{:keys [db lock]} chat before-seq limit]
  (locking lock
    (let [rows (sqlite/query db ["SELECT data FROM events WHERE chat = ? AND seq < ? ORDER BY seq DESC LIMIT ?"
                                 chat (or before-seq Long/MAX_VALUE) (inc limit)])]
      [(mapv decode (reverse (take limit rows))) (> (count rows) limit)])))

(defn since
  "Return up to `limit` events of every chat after `seq`, oldest first, or nil when more exist."
  [{:keys [db lock]} seq limit]
  (locking lock
    (let [rows (sqlite/query db ["SELECT data FROM events WHERE seq > ? ORDER BY seq LIMIT ?" seq (inc limit)])]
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

(defn outbox-replace!
  "Make `work` outbox entry `n` of `chat`, whether entry `n` is still there or
  was removed. The entry keeps its place in the order."
  [{:keys [db lock]} chat n work]
  (locking lock
    (sqlite/execute! db ["INSERT OR REPLACE INTO outbox (n, chat, work) VALUES (?, ?, ?)" n chat (json/generate-string work)])))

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

(defn read-blob
  "Return the bytes of blob `blob-name`, or nil when it is missing."
  [{:keys [blob-dir]} blob-name]
  (when blob-name
    (let [path (fs/path blob-dir (fs/file-name blob-name))]
      (when (fs/regular-file? path)
        (fs/read-all-bytes path)))))
