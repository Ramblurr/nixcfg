(ns t3-dots-bridge.core
  "Wiring: configuration, the phone connections, one sync worker per chat,
  and the agent tools.

  Each chat has one worker thread. It runs the T3 commands the phone queues
  (send, upload, answer, stop) and, between them, reads new thread items into
  the store. Only that thread talks to T3 for its chat, so a message the phone
  sent is always mapped to its event before the read that would see it."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [org.httpkit.server :as http]
            [t3-dots-bridge.agent-mcp :as agent-mcp]
            [t3-dots-bridge.dots :as dots]
            [t3-dots-bridge.store :as store]
            [t3-dots-bridge.t3 :as t3])
  (:import [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def defaults
  {:listen {:ip "127.0.0.1" :port 8787}
   :agent-name "T3"
   :agent-id "t3"
   :agent-mcp {:port 8788}
   :t3 {:url "http://127.0.0.1:3773" :bin "t3" :token-ttl "24h"}
   :poll-ms 1500})

(defn- deep-merge [a b]
  (if (and (map? a) (map? b)) (merge-with deep-merge a b) b))

(defn read-config
  "Read the EDN configuration file at `path` and fill in defaults. Throw ex-info when it is incomplete.

  | Key | Meaning |
  |-----|---------|
  | `:listen` | `{:ip :port}` of the phone WebSocket server. |
  | `:phone-token-file` | File holding the bearer token the app presents. |
  | `:state-dir` | Directory for the database and files. |
  | `:agent-name`, `:agent-id` | Name and stable id the app shows. |
  | `:agent-mcp` | `{:port}` of the loopback agent MCP server. |
  | `:t3` | `{:url :bin :token-ttl}`: T3 base URL, `t3` CLI, token lifetime. |
  | `:poll-ms` | Pause between thread reads. |
  | `:chats` | Map of Dots chat to `{:thread-id}`; must hold `\"owner\"`. |"
  [path]
  (let [config (deep-merge defaults (edn/read-string (slurp (str path))))]
    (doseq [[k ok? what] [[:phone-token-file string? "a path"]
                          [:state-dir string? "a path"]
                          [:chats #(and (map? %) (every? (comp string? :thread-id) (vals %))
                                        (contains? % dots/main-chat))
                           "a map of chat to {:thread-id ...} with an \"owner\" chat"]]]
      (when-not (ok? (get config k))
        (throw (ex-info (str "Config " k " must be " what) {}))))
    config))

(defn- log [& xs]
  (binding [*out* *err*] (apply println (str (java.time.Instant/now)) xs)))

(defn- broadcast!
  "Send `frame` to every connected app except `except`."
  [{:keys [clients]} frame except]
  (doseq [ch @clients :when (not= ch except)]
    (dots/send! ch frame)))

(defn- publish!
  "Store `event` and send it to every connected app except `except`. Return the stored event."
  ([bridge event] (publish! bridge event nil))
  ([{:keys [store] :as bridge} event except]
   (store/atomically store
                     (fn []
                       (let [stored (store/append! store event)]
                         (broadcast! bridge stored except)
                         stored)))))

(defn- notice!
  "Tell the phone about a bridge failure in `chat` as an agent message."
  [bridge chat text]
  (log chat text)
  (publish! bridge (dots/agent-message chat (str "[bridge] " text) nil)))

(defn- set-activity! [{:keys [activities] :as bridge} chat state]
  (let [[old _] (swap-vals! activities assoc chat state)]
    (when (not= state (get old chat))
      (broadcast! bridge (dots/activity chat state) nil))))

(def ^:private audio-suffixes
  {"audio/mp4" ".m4a" "audio/aac" ".aac" "audio/mpeg" ".mp3" "audio/ogg" ".ogg" "audio/webm" ".webm" "audio/wav" ".wav"})

(defn- suffix-of [file-name]
  (let [ext (fs/extension file-name)]
    (if (and (seq ext) (<= (count ext) 10) (re-matches #"[A-Za-z0-9]+" ext)) (str "." ext) "")))

;; T3 to phone

(defn- import-message!
  "Turn one T3 thread message into a phone event, once."
  [{:keys [store] :as bridge} chat {:keys [item-id message-id run-id role text]}]
  (let [item-key (str "item:" item-id)]
    (when-not (store/kv store item-key)
      (let [from-phone (when (= role :user) (store/kv store (str "t3msg:" message-id)))
            event-id (cond
                       from-phone from-phone
                       (str/blank? text) "none"
                       (= role :user) (:id (publish! bridge (dots/user-message chat text)))
                       :else (:id (publish! bridge (dots/agent-message chat text
                                                                       (store/kv store (str "run:" run-id))))))]
        (when (and (= role :user) run-id)
          (store/kv-put! store (str "run:" run-id) event-id))
        (store/kv-put! store item-key event-id)))))

(defn- import-questions!
  "Show each new pending T3 question of `thread-id` as a question card, one card per question."
  [{:keys [store t3] :as bridge} chat thread-id]
  (doseq [{:keys [request-id questions]} (t3/pending-questions t3 thread-id)
          :when (nil? (store/kv store (str "request:" request-id)))]
    (doseq [{:keys [id question options multi-select?]} questions]
      (let [event (publish! bridge (dots/clarify chat question (map :label options)))]
        (store/kv-put! store (str "clarify:" (:id event))
                       {:chat chat :request-id request-id :question-id id
                        :options options :multi-select? multi-select?})
        (when (empty? options)
          (store/kv-put! store (str "awaiting-text:" chat) (:id event)))))
    (store/kv-put! store (str "request:" request-id)
                   {:thread-id thread-id :required (mapv :id (filter :required? questions)) :answers []})))

(defn- sync-chat!
  "Read the thread of `chat` after the stored cursor into the store, then
  update the activity and the question cards."
  [{:keys [store t3 config] :as bridge} chat]
  (let [thread-id (get-in config [:chats chat :thread-id])
        cursor-key (str "cursor:" thread-id)]
    (loop [position (store/kv store cursor-key -1)]
      (let [{:keys [messages next-position more? running? questions?]} (t3/read-after t3 thread-id position)
            ;; An open item is still being written; it settles once the run ends.
            settled (take-while #(or (not (:open? %)) (not running?)) messages)
            blocked? (< (count settled) (count messages))
            position' (if blocked? (:position (last settled) position) (or next-position position))]
        (doseq [message settled] (import-message! bridge chat message))
        (store/kv-put! store cursor-key position')
        (if (and more? (not blocked?))
          (recur position')
          (do (set-activity! bridge chat (if (and running? (not questions?)) "thinking" "idle"))
              (when questions? (import-questions! bridge chat thread-id))))))))

;; Phone to T3, run by the chat worker

(defn- answer-value [{:keys [options multi-select?]} response]
  (let [value (or (some #(when (= response (:label %)) (or (:value %) (:label %))) options) response)]
    (if multi-select? [value] value)))

(defn- mark-sent! [{:keys [store] :as bridge} event-id message-id]
  (store/kv-put! store (str "t3msg:" message-id) event-id)
  (broadcast! bridge (dots/read-receipt event-id) nil))

(defn- send-text! [{:keys [t3 config] :as bridge} chat event]
  (let [{:keys [message-id]} (t3/send-text! t3 (get-in config [:chats chat :thread-id]) (:text event) (:id event))]
    (mark-sent! bridge (:id event) message-id)))

(defn- send-file! [{:keys [store t3 config] :as bridge} chat event]
  (let [voice? (= "voice" (:kind event))
        file {:name (if voice? (str "voice-note-" (subs (:id event) 0 8) (suffix-of (:audio event))) (:name event))
              :mime (:mime event)
              :bytes (store/read-blob store (dots/blob-name event))}
        {:keys [message-id]} (t3/send-files! t3 (get-in config [:chats chat :thread-id]) (:text event) [file])]
    (mark-sent! bridge (:id event) message-id)))

(defn- answer!
  "Record the phone's answer to question card `clarify-id`. Send the request's
  answers to T3 once every required question has one.

  `typed-event` is the phone message that carried a typed answer, or nil."
  [{:keys [store t3] :as bridge} chat clarify-id response typed-event]
  (let [{:keys [request-id question-id] :as card} (store/kv store (str "clarify:" clarify-id))
        request (some->> request-id (str "request:") (store/kv store))]
    (when (= clarify-id (store/kv store (str "awaiting-text:" chat)))
      (store/kv-put! store (str "awaiting-text:" chat) nil))
    (cond
      (or (nil? request) (:answered request))
      (if typed-event (send-text! bridge chat typed-event) (notice! bridge chat "That question is closed."))

      :else
      (let [answers (conj (filterv #(not= question-id (:id %)) (:answers request))
                          {:id question-id :value (answer-value card response)})
            answered (set (map :id answers))
            complete? (every? answered (:required request))]
        (store/update-event! store clarify-id assoc :answer response)
        (store/kv-put! store (str "request:" request-id) (assoc request :answers answers))
        (when complete?
          (try
            (t3/answer! t3 (:thread-id request) request-id (into {} (map (juxt :id :value)) answers))
            (store/kv-put! store (str "request:" request-id) (assoc request :answers answers :answered true))
            (when typed-event (broadcast! bridge (dots/read-receipt (:id typed-event)) nil))
            (catch clojure.lang.ExceptionInfo e
              (store/kv-put! store (str "request:" request-id) (assoc request :answered true))
              (if typed-event
                (send-text! bridge chat typed-event)
                (notice! bridge chat (str "T3 did not take the answer: " (ex-message e)))))))))))

(defn- perform! [{:keys [t3 config] :as bridge} chat [op & args]]
  (try
    (case op
      :send-text (send-text! bridge chat (first args))
      :send-file (send-file! bridge chat (first args))
      :answer (apply answer! bridge chat args)
      :stop (t3/interrupt! t3 (get-in config [:chats chat :thread-id])))
    (catch clojure.lang.ExceptionInfo e
      (notice! bridge chat (str "T3 refused " (name op) ": " (ex-message e))))))

(defn- run-worker! [{:keys [queues running config] :as bridge} chat]
  (let [^LinkedBlockingQueue queue (get queues chat)
        last-error (atom nil)]
    (while @running
      (try
        (when-let [command (.poll queue (:poll-ms config) TimeUnit/MILLISECONDS)]
          (perform! bridge chat command))
        (when @running
          (sync-chat! bridge chat)
          (reset! last-error nil))
        (catch Exception e
          (when (not= (ex-message e) @last-error)
            (reset! last-error (ex-message e))
            (log chat "T3 sync failed:" (ex-message e))))))))

(defn- enqueue! [{:keys [queues]} chat command]
  (.put ^LinkedBlockingQueue (get queues chat) command))

;; Phone frames

(defn- accept!
  "Store a phone message built by `make-event` and acknowledge it.

  Return the new event, or nil when `client-id` was already acknowledged (the
  app resends what it typed while offline); then send the old ack again."
  [{:keys [store] :as bridge} ch client-id make-event]
  (if-let [old-ack (store/kv store (str "ack:" client-id))]
    (do (dots/send! ch old-ack) nil)
    (let [event (publish! bridge (make-event) ch)
          ack (dots/ack client-id event)]
      (store/kv-put! store (str "ack:" client-id) ack)
      (dots/send! ch ack)
      event)))

(defn- on-frame [{:keys [store config activities] :as bridge} ch {:keys [type chat] :as command}]
  (if (and chat (not (contains? (:chats config) chat)))
    (dots/send! ch (dots/error "unknown_chat" (:client-id command)))
    (case type
      :hello
      (dots/send! ch (store/atomically
                      store
                      #(dots/welcome {:agent-name (:agent-name config) :agent-id (:agent-id config)
                                      :seq (store/last-seq store)
                                      :activities (merge (zipmap (keys (:chats config)) (repeat "idle")) @activities)}
                                     (:last-seq command)
                                     (fn [seq limit] (store/since store seq limit))
                                     (fn [limit] (store/page store dots/main-chat nil limit)))))

      :history-page
      (dots/send! ch (dots/history-page chat (:before-seq command)
                                        (store/page store chat (:before-seq command) (:limit command))))

      :message
      (when-let [event (accept! bridge ch (:client-id command) #(dots/user-message chat (:text command)))]
        (if-let [clarify-id (store/kv store (str "awaiting-text:" chat))]
          (enqueue! bridge chat [:answer clarify-id (:text command) event])
          (enqueue! bridge chat [:send-text event])))

      :voice
      (when-let [event (accept! bridge ch (:client-id command)
                                #(let [id (dots/new-id)]
                                   (dots/voice-message
                                    (assoc (select-keys command [:chat :mime :duration-ms :waveform])
                                           :id id :role "user"
                                           :blob-name (store/write-blob! store id (get audio-suffixes (:mime command) ".audio")
                                                                         (:bytes command))))))]
        (enqueue! bridge chat [:send-file event]))

      :file
      (when-let [event (accept! bridge ch (:client-id command)
                                #(let [id (dots/new-id)]
                                   (dots/file-message
                                    (assoc (select-keys command [:chat :name :mime :caption])
                                           :id id :role "user" :size (alength ^bytes (:bytes command))
                                           :blob-name (store/write-blob! store id (suffix-of (:name command))
                                                                         (:bytes command))))))]
        (enqueue! bridge chat [:send-file event]))

      :blob-get
      (let [event (store/event store (:id command))]
        (dots/send! ch (dots/blob-reply (:reply command) (:id command) event
                                        (some->> event dots/blob-name (store/read-blob store)))))

      :reaction
      (when (store/update-event! store (:message-id command) assoc :user_reaction (:emoji command))
        (broadcast! bridge (dots/reaction (:message-id command) (:emoji command)) ch))

      :clarify
      (if-let [{card-chat :chat} (store/kv store (str "clarify:" (:clarify-id command)))]
        (enqueue! bridge card-chat [:answer (:clarify-id command) (:response command) nil])
        (dots/send! ch (dots/error "unknown_clarify")))

      :stop
      (enqueue! bridge chat [:stop])

      :ignored nil

      :unsupported
      (dots/send! ch (dots/error "unknown_type"))

      :invalid
      (dots/send! ch (dots/error (:code command) (:client-id command))))))

;; Agent tools

(def ^:private mime-types
  {"m4a" "audio/mp4" "mp3" "audio/mpeg" "ogg" "audio/ogg" "oga" "audio/ogg" "opus" "audio/ogg"
   "wav" "audio/wav" "flac" "audio/flac" "aac" "audio/aac"
   "png" "image/png" "jpg" "image/jpeg" "jpeg" "image/jpeg" "gif" "image/gif" "webp" "image/webp"
   "svg" "image/svg+xml" "pdf" "application/pdf" "txt" "text/plain" "md" "text/markdown"
   "csv" "text/csv" "json" "application/json" "html" "text/html" "zip" "application/zip"
   "mp4" "video/mp4" "mov" "video/quicktime"})

(defn- agent-send-file! [{:keys [store] :as bridge} {:keys [path caption]}]
  (let [file (fs/file path)]
    (when-not (fs/regular-file? file)
      (throw (ex-info (str "No such file: " path) {})))
    (when (> (fs/size file) dots/max-file-bytes)
      (throw (ex-info "The file is larger than 20 MB, the most the phone takes." {})))
    (let [file-name (fs/file-name file)
          mime (get mime-types (str/lower-case (fs/extension file-name)) "application/octet-stream")
          voice? (str/starts-with? mime "audio/")
          id (dots/new-id)
          blob-name (store/write-blob! store id (suffix-of file-name) (fs/read-all-bytes file))
          base {:id id :chat dots/main-chat :role "agent" :name file-name :mime mime :blob-name blob-name}]
      (if voice?
        (do (publish! bridge (dots/voice-message base))
            (when-not (str/blank? caption)
              (publish! bridge (dots/agent-message dots/main-chat caption nil))))
        (publish! bridge (dots/file-message (assoc base :size (fs/size file) :caption caption))))
      (str "Sent " file-name " to the phone" (when voice? " as a voice note") "."))))

(defn- agent-react! [{:keys [store] :as bridge} emoji]
  (let [message (or (store/latest-user-message store dots/main-chat)
                    (throw (ex-info "The phone has sent no message yet." {})))]
    (store/update-event! store (:id message) assoc :agent_reaction emoji)
    (broadcast! bridge (dots/reaction (:id message) emoji) nil)
    (str "Reacted " emoji " to: " (let [text (str (:text message))] (subs text 0 (min 80 (count text)))))))

;; Lifecycle

(defn start!
  "Start the bridge from `config` (see [[read-config]]). Return a bridge map; stop it with [[stop!]]."
  [config]
  (let [token (str/trim (slurp (:phone-token-file config)))
        _ (when (str/blank? token) (throw (ex-info "The phone token file is empty" {})))
        bridge {:config config
                :store (store/open! (:state-dir config))
                :t3 (t3/client {:url (get-in config [:t3 :url]) :bin (get-in config [:t3 :bin])
                                :ttl (get-in config [:t3 :token-ttl])})
                :clients (atom #{})
                :activities (atom {})
                :running (atom true)
                :queues (into {} (map (fn [chat] [chat (LinkedBlockingQueue.)])) (keys (:chats config)))}
        stop-phone (http/run-server (dots/handler {:token token
                                                   :on-open #(swap! (:clients bridge) conj %)
                                                   :on-close #(swap! (:clients bridge) disj %)
                                                   :on-frame #(on-frame bridge %1 %2)})
                                    {:ip (get-in config [:listen :ip]) :port (get-in config [:listen :port])
                                     :max-ws (* 32 1024 1024)})
        stop-agent (agent-mcp/start! (get-in config [:agent-mcp :port])
                                     {:send-file #(agent-send-file! bridge %)
                                      :react #(agent-react! bridge %)})
        workers (mapv (fn [chat] (future (run-worker! bridge chat))) (keys (:chats config)))]
    (log "Dots gateway on" (str "ws://" (get-in config [:listen :ip]) ":" (get-in config [:listen :port]) "/dots/ws")
         "agent MCP on" (str "http://127.0.0.1:" (get-in config [:agent-mcp :port]) "/mcp"))
    (assoc bridge :stop-servers [stop-phone stop-agent] :workers workers)))

(defn stop!
  "Stop `bridge`: close the servers, finish the workers, revoke its T3 sessions."
  [{:keys [running stop-servers workers t3 store]}]
  (reset! running false)
  (doseq [stop stop-servers] (stop :timeout 1000))
  (doseq [worker workers] (deref worker 10000 nil))
  (t3/close! t3)
  (store/close! store))

(defn -main
  "Run the bridge with the config file named by the first argument or `T3_DOTS_BRIDGE_CONFIG`."
  [& args]
  (let [path (or (first args) (System/getenv "T3_DOTS_BRIDGE_CONFIG")
                 (throw (ex-info "Usage: t3-dots-bridge CONFIG.edn (or set T3_DOTS_BRIDGE_CONFIG)" {})))
        bridge (start! (read-config path))]
    (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable #(stop! bridge)))
    @(promise)))
