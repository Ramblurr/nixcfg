(ns t3-dots-bridge.core
  "Wiring: configuration, the phone connections, one worker per chat, and the
  agent tools.

  Each chat has one worker thread. It hands the chat's outbox in the store,
  the messages and answers the phone sent, to T3 in order, and removes each
  entry once T3 took it, so an acknowledged message survives a restart or a T3
  outage. Its memory queue holds the event batches of the chat's T3 thread
  subscription and the phone's stop requests, in arrival order.

  Frames reach the apps only after the store transaction that wrote them
  commits, under the store lock, so every app sees events in `seq` order."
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
   :t3 {:url "http://127.0.0.1:3773" :bin "t3" :token-ttl "24h"}})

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
  "Send `frame` to every app that got its welcome except `except`, once the current store transaction commits."
  [{:keys [store clients]} frame except]
  (store/after-commit! store #(doseq [ch @clients :when (not= ch except)]
                                (dots/send! ch frame))))

(defn- publish!
  "Store `event` and send it to every app except `except`. Return the stored event."
  ([bridge event] (publish! bridge event nil))
  ([{:keys [store] :as bridge} event except]
   (store/transaction store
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

(defn- thread-of [config chat] (get-in config [:chats chat :thread-id]))

(defn- import-message!
  "Turn a T3 thread message into a phone event, once per message id.

  A message the phone sent is already recorded under its id, so it is not shown twice."
  [{:keys [store] :as bridge} chat {:keys [id role text turn]}]
  (store/transaction
   store
   (fn []
     (let [message-key (str "msg:" id)
           event-id (or (store/kv store message-key)
                        (store/kv-put! store message-key
                                       (cond
                                         (str/blank? text) "none"
                                         (= role :user) (:id (publish! bridge (dots/user-message chat text)))
                                         :else (:id (publish! bridge (dots/agent-message
                                                                      chat text
                                                                      (some->> turn (str "turn:") (store/kv store))))))))]
       (when (and (= role :user) turn (not= "none" event-id))
         (store/kv-put! store (str "turn:" turn) event-id))))))

;; Questions

(defn- request-key [request-id] (str "question:" request-id))
(defn- card-key [clarify-id] (str "card:" clarify-id))
(defn- open-key [chat] (str "open-questions:" chat))

(defn- reshow-card!
  "Send question card `clarify-id` to the apps again as `(f event)`, under a
  new seq and with the time of now, so events stay in time order."
  [{:keys [store] :as bridge} clarify-id f]
  (when-let [event (store/event store clarify-id)]
    (broadcast! bridge (store/reissue! store (f (assoc event :ts (dots/now-ms)))) nil)))

(defn- release!
  "Undo the phone's answer to `card`, which T3 did not take: its outbox entry
  `n` becomes the typed message `event-id` as chat, in the same place, or goes
  away for a tapped choice."
  [{:keys [store]} chat {:keys [n event-id]}]
  (when n
    (if event-id
      (store/outbox-replace! store chat n {:op "send" :event-id event-id})
      (store/outbox-done! store n))))

(defn- change-request!
  "Replace question request `request-id` by `(f request)`, in one transaction.
  Keep the chat's list of open requests and show the phone every card that
  became pending again or closed. Return the new request.

  A request holds one card per question and is `open` until T3 takes the
  phone's answers (`answered`) or closes it elsewhere (`closed`). While the
  bridge sends T3 the answers, `:asked` holds the answer id. A request T3
  closed while asked, which only a restart in between shows, is `closing`
  until the answer goes again: T3 replays it when it took it. A card is:

  | State | Meaning |
  |-------|---------|
  | `pending` | Shown and waiting. A free-text card takes the phone's next typed message. |
  | `sending` | The phone's answer waits in the outbox. |
  | `answered` | Its answer is recorded. T3 took it, or takes it with the request's last required answer. |
  | `closed` | T3 closed the request without it. The phone shows it closed. |

  A `sending` or `answered` card keeps its outbox entry number `:n` and, for a
  typed answer, the phone message `:event-id`. A card that goes back to
  `pending` or to `closed` gives that message back to the outbox as chat,
  where it was, so a typed answer either reaches T3 as an answer or as chat.

  Every change of a request or a card goes through here."
  [{:keys [store] :as bridge} request-id f]
  (store/transaction
   store
   (fn []
     (let [old (store/kv store (request-key request-id))
           {:keys [chat state cards] :as new} (f old)
           open (store/kv store (open-key chat) [])]
       (store/kv-put! store (request-key request-id) new)
       (store/kv-put! store (open-key chat)
                      (not-empty (cond (not= "open" state) (filterv #(not= request-id %) open)
                                       (some #{request-id} open) open
                                       :else (conj open request-id))))
       (doseq [[before after] (map vector (:cards old) cards)
               :when (not= (:state before) (:state after))]
         (case (:state after)
           "pending" (do (release! bridge chat before)
                         (reshow-card! bridge (:clarify-id after) identity))
           "closed" (do (release! bridge chat before)
                        (reshow-card! bridge (:clarify-id after) dots/closed-clarify))
           nil))
       new))))

(defn- card-of [request clarify-id]
  (some #(when (= clarify-id (:clarify-id %)) %) (:cards request)))

(defn- update-card [request clarify-id f & args]
  (update request :cards (partial mapv #(if (= clarify-id (:clarify-id %)) (apply f % args) %))))

(defn- claim
  "Return `request` with card `clarify-id` waiting on the phone's answer in
  outbox entry `n`, typed as phone message `event-id` or nil for a tap."
  [request clarify-id n event-id]
  (update-card request clarify-id #(cond-> %
                                     (= "pending" (:state %)) (assoc :state "sending" :n n :event-id event-id))))

(defn- unanswered [card state]
  (-> card (assoc :state state) (dissoc :answer :n :event-id)))

(defn- retry
  "Return `request` after T3 did not take its answers: card `clarify-id` and
  every card with a typed answer wait again, so the typed answers go out as chat in order."
  [request clarify-id]
  (-> request
      (dissoc :asked)
      (update :cards (partial mapv #(cond-> %
                                      (or (= clarify-id (:clarify-id %)) (:event-id %)) (unanswered "pending"))))))

(defn- accept
  "Return `request` taken by T3: cards with an answer are answered, the rest closed."
  [request]
  (-> request
      (assoc :state "answered")
      (dissoc :asked)
      (update :cards (partial mapv #(if (some? (:answer %)) (assoc % :state "answered") (unanswered % "closed"))))))

(defn- close [request]
  (-> request
      (assoc :state "closed")
      (dissoc :asked)
      (update :cards (partial mapv #(unanswered % "closed")))))

(defn- ask!
  "Show T3 question request `request-id` as question cards, one per question, unless it was shown before."
  [{:keys [store] :as bridge} chat thread-id {request-id :id questions :questions}]
  (store/transaction
   store
   #(when (nil? (store/kv store (request-key request-id)))
      (let [cards (mapv (fn [{:keys [id question options multi-select? required?]}]
                          (let [event (publish! bridge (dots/clarify chat question (map :label options)))]
                            (store/kv-put! store (card-key (:id event)) request-id)
                            {:clarify-id (:id event) :question-id id :options options
                             :multi-select? multi-select? :required? required? :state "pending"}))
                        questions)]
        (change-request! bridge request-id
                         (constantly {:id request-id :chat chat :thread-id thread-id :state "open" :cards cards}))))))

(defn- sync-questions!
  "Follow T3's `pending` question requests in `chat`: show the new ones, close
  the open ones T3 no longer has pending, or leave one T3 was asked to take
  answers for `closing`."
  [{:keys [store] :as bridge} chat thread-id pending]
  (store/transaction
   store
   (fn []
     (doseq [request pending]
       (ask! bridge chat thread-id request))
     (let [pending-ids (set (map :id pending))]
       (doseq [request-id (store/kv store (open-key chat) [])
               :when (not (pending-ids request-id))]
         (change-request! bridge request-id #(if (:asked %) (assoc % :state "closing") (close %))))))))

(defn- import-events!
  "Apply a batch of T3 thread events to `chat`, then keep `cursor` for the next start."
  [{:keys [store config] :as bridge} chat events cursor]
  (let [thread-id (thread-of config chat)]
    (doseq [{:keys [kind] :as event} events]
      (case kind
        :message (import-message! bridge chat event)
        :questions (sync-questions! bridge chat thread-id (:pending event))
        :activity (set-activity! bridge chat (if (:busy? event) "thinking" "idle"))
        :failed (notice! bridge chat (:message event))))
    (when cursor
      (store/kv-put! store (str "cursor:" thread-id) cursor))))

;; Phone to T3, run by the chat worker

(def ^:private retry-ms 5000)

(defn- answer-value [{:keys [options multi-select?]} response]
  (let [value (or (some #(when (= response (:label %)) (or (:value %) (:label %))) options) response)]
    (if multi-select? [value] value)))

(defn- attachment [store {:keys [id kind name mime audio] :as event}]
  {:name (if (= "voice" kind) (str "voice-note-" (subs id 0 8) (suffix-of audio)) name)
   :mime mime
   :bytes (store/read-blob store (dots/blob-name event))})

(defn- t3-failure
  "Call `f`. Return nil when T3 took the call, else the ex-info it failed with."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- send-event!
  "Send phone event `event` to T3 as a message under the event's id, and
  remove outbox entry `n`. Return false when T3 could not be reached, so it
  goes again later."
  [{:keys [store t3 config] :as bridge} chat n {:keys [id text] :as event}]
  (let [e (t3-failure #(t3/send-message! t3 (thread-of config chat)
                                         {:id id :text text
                                          :files (if (dots/blob-name event) [(attachment store event)] [])}))]
    (cond
      (nil? e)
      (do (store/transaction store #(do (store/outbox-done! store n)
                                        (broadcast! bridge (dots/read-receipt id) nil)))
          true)

      (:refused (ex-data e))
      (do (store/transaction store #(do (store/outbox-done! store n)
                                        (notice! bridge chat (str "T3 refused the message: " (ex-message e)))))
          true)

      :else
      (do (log chat "T3 did not take message" id "yet:" (ex-message e)) false))))

(defn- answer!
  "Record the phone's answer `response` to question card `clarify-id`, outbox
  entry `n`. Send the request's answers to T3 under answer `id` once every
  required question has one. When T3 does not take them, the request closes
  if T3 closed it, else its cards wait again and the phone is told. Return
  true: the entry is finished.

  Only this chat's worker closes a request, so a request open here stays open
  until this returns. A typed answer to a request that closed went back to the
  outbox as chat when it closed; a tap on a closed card gets a notice. T3
  replays a repeated answer `id`, so an answer it took before a restart stays
  an answer."
  [{:keys [store t3] :as bridge} chat n {:keys [id clarify-id response]}]
  (let [request-id (store/kv store (card-key clarify-id))
        request (some->> request-id request-key (store/kv store))
        with-answer (fn [request]
                      (update-card request clarify-id assoc :state "answered"
                                   :answer (answer-value (card-of request clarify-id) response)))
        answered (with-answer request)
        finish! (fn [f] (store/transaction store #(do (store/outbox-done! store n) (f))))]
    (cond
      (not (or (= "open" (:state request)) (= id (:asked request))))
      (finish! #(notice! bridge chat "That question is closed."))

      (not (every? #(some? (:answer %)) (filter :required? (:cards answered))))
      (finish! #(change-request! bridge request-id with-answer))

      :else
      (let [e (do (change-request! bridge request-id #(assoc % :asked id))
                  (t3-failure #(t3/answer! t3 (:thread-id request)
                                           {:id id :request-id request-id
                                            :answers (into {} (keep (fn [{:keys [question-id answer]}]
                                                                      (when (some? answer) [question-id answer])))
                                                           (:cards answered))})))]
        (cond
          (nil? e)
          (finish! #(do (change-request! bridge request-id (comp accept with-answer))
                        (when-let [event-id (:event-id (card-of request clarify-id))]
                          (broadcast! bridge (dots/read-receipt event-id) nil))))

          (= "closing" (:state request))
          (finish! #(change-request! bridge request-id close))

          :else
          (finish! #(do (change-request! bridge request-id (fn [request] (retry request clarify-id)))
                        (notice! bridge chat (str "Your answer did not reach T3, answer again: " (ex-message e))))))))
    true))

(defn- drain-outbox!
  "Hand the outbox of `chat` to T3 in order. Each entry is removed in the
  transaction that records what T3 did with it. Return true when T3 could not
  be reached and the rest waits."
  [{:keys [store running] :as bridge} chat]
  (loop []
    (when-let [{:keys [n work]} (and @running (store/outbox-first store chat))]
      (if (case (:op work)
            "send" (send-event! bridge chat n (store/event store (:event-id work)))
            "answer" (answer! bridge chat n work))
        (recur)
        true))))

(defn- perform! [{:keys [t3 config running] :as bridge} chat [op & args]]
  (try
    (case op
      :drain nil
      :stop (t3/stop! t3 (thread-of config chat))
      :t3-events (apply import-events! bridge chat args))
    (catch clojure.lang.ExceptionInfo e
      (if @running
        (notice! bridge chat (str "T3 refused " (name op) ": " (ex-message e)))
        (log chat "Stopped before" (name op) "finished:" (ex-message e))))))

(defn- run-worker! [{:keys [queues running] :as bridge} chat]
  (let [^LinkedBlockingQueue queue (get queues chat)]
    (loop [retry-at 0]
      (when @running
        (try
          (when-let [command (.poll queue 250 TimeUnit/MILLISECONDS)]
            (perform! bridge chat command))
          (catch Exception e
            (log chat "Worker failed:" (ex-message e))))
        (recur (if (< (System/currentTimeMillis) retry-at)
                 retry-at
                 (try
                   (if (drain-outbox! bridge chat) (+ (System/currentTimeMillis) retry-ms) 0)
                   (catch Exception e
                     (log chat "Outbox failed:" (ex-message e))
                     (+ (System/currentTimeMillis) retry-ms)))))))))

(defn- enqueue! [{:keys [queues]} chat command]
  (.put ^LinkedBlockingQueue (get queues chat) command))

;; Phone frames

(defn- accept!
  "Store the phone message `make-event` builds and acknowledge it, in one
  transaction with `queue!`, which puts its outbox work in the store.

  The app resends what it typed while offline, so a `client-id` acknowledged
  before gets its old ack again and nothing else happens."
  [{:keys [store] :as bridge} ch {:keys [chat client-id]} make-event queue!]
  (store/transaction
   store
   (fn []
     (if-let [old-ack (store/kv store (str "ack:" client-id))]
       (store/after-commit! store #(dots/send! ch old-ack))
       (let [event (publish! bridge (assoc (make-event) :client_id client-id) ch)
             ack (dots/ack client-id event)]
         (store/kv-put! store (str "ack:" client-id) ack)
         (store/kv-put! store (str "msg:" (:id event)) (:id event))
         (queue! event)
         (store/after-commit! store #(dots/send! ch ack))))))
  (enqueue! bridge chat [:drain]))

(defn- queue-send! [{:keys [store]} {:keys [chat id]}]
  (store/outbox-put! store chat {:op "send" :event-id id}))

(defn- queue-text!
  "Queue typed phone message `event` as the answer to the oldest pending
  free-text question card in its chat, else as a message to send."
  [{:keys [store] :as bridge} {:keys [chat id text] :as event}]
  (if-let [{:keys [request-id clarify-id]}
           (first (for [request-id (store/kv store (open-key chat) [])
                        {:keys [state options clarify-id]} (:cards (store/kv store (request-key request-id)))
                        :when (and (= "pending" state) (empty? options))]
                    {:request-id request-id :clarify-id clarify-id}))]
    (let [n (store/outbox-put! store chat {:op "answer" :id (dots/new-id) :clarify-id clarify-id :response text})]
      (change-request! bridge request-id #(claim % clarify-id n id)))
    (queue-send! bridge event)))

(defn- on-frame [{:keys [store config activities clients] :as bridge} ch {:keys [type chat] :as command}]
  (if (and chat (not (contains? (:chats config) chat)))
    (dots/send! ch (dots/error "unknown_chat" (:client-id command)))
    (case type
      :hello
      (store/transaction
       store
       #(do (dots/send! ch (dots/welcome {:agent-name (:agent-name config) :agent-id (:agent-id config)
                                          :seq (store/last-seq store)
                                          :activities (merge (zipmap (keys (:chats config)) (repeat "idle")) @activities)}
                                         (:last-seq command)
                                         (fn [seq limit] (store/since store seq limit))
                                         (fn [limit] (store/page store dots/main-chat nil limit))))
            (swap! clients conj ch)))

      :history-page
      (dots/send! ch (dots/history-page chat (:before-seq command)
                                        (store/page store chat (:before-seq command) (:limit command))))

      :message
      (accept! bridge ch command #(dots/user-message chat (:text command)) #(queue-text! bridge %))

      :voice
      (accept! bridge ch command
               #(let [id (dots/new-id)]
                  (dots/voice-message
                   (assoc (select-keys command [:chat :mime :duration-ms :waveform])
                          :id id :role "user"
                          :blob-name (store/write-blob! store id (get audio-suffixes (:mime command) ".audio")
                                                        (:bytes command)))))
               #(queue-send! bridge %))

      :file
      (accept! bridge ch command
               #(let [id (dots/new-id)]
                  (dots/file-message
                   (assoc (select-keys command [:chat :name :mime :caption])
                          :id id :role "user" :size (alength ^bytes (:bytes command))
                          :blob-name (store/write-blob! store id (suffix-of (:name command))
                                                        (:bytes command)))))
               #(queue-send! bridge %))

      :blob-get
      (let [event (store/event store (:id command))]
        (dots/send! ch (dots/blob-reply (:reply command) (:id command) event
                                        (some->> event dots/blob-name (store/read-blob store)))))

      :reaction
      (when (store/update-event! store (:message-id command) assoc :user_reaction (:emoji command))
        (broadcast! bridge (dots/reaction (:message-id command) (:emoji command)) ch))

      :clarify
      (let [clarify-id (:clarify-id command)
            card-chat (store/transaction
                       store
                       #(when-let [request-id (store/kv store (card-key clarify-id))]
                          (let [card-chat (:chat (store/kv store (request-key request-id)))
                                n (store/outbox-put! store card-chat {:op "answer" :id (dots/new-id) :clarify-id clarify-id
                                                                      :response (:response command)})]
                            (change-request! bridge request-id (fn [request] (claim request clarify-id n nil)))
                            card-chat)))]
        (if card-chat
          (enqueue! bridge card-chat [:drain])
          (dots/send! ch (dots/error "unknown_clarify"))))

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
          mime (get mime-types (some-> (fs/extension file-name) str/lower-case) "application/octet-stream")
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
  (let [message (or (store/latest-phone-message store dots/main-chat)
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
        store (store/open! (:state-dir config))
        bridge {:config config
                :store store
                :t3 (t3/client {:url (get-in config [:t3 :url]) :bin (get-in config [:t3 :bin])
                                :ttl (get-in config [:t3 :token-ttl]) :log log})
                :clients (atom #{})
                :activities (atom {})
                :running (atom true)
                :queues (into {} (map (fn [chat] [chat (LinkedBlockingQueue.)])) (keys (:chats config)))}
        _ (doseq [[chat {:keys [thread-id]}] (:chats config)]
            (t3/subscribe! (:t3 bridge) thread-id (store/kv store (str "cursor:" thread-id))
                           #(enqueue! bridge chat [:t3-events %1 %2])))
        _ (try (t3/start! (:t3 bridge))
               (catch Exception e
                 (t3/close! (:t3 bridge))
                 (store/close! store)
                 (throw e)))
        stop-phone (http/run-server (dots/handler {:token token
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
  "Stop `bridge`: close the servers and the T3 connection, finish the workers, revoke its T3 sessions."
  [{:keys [running stop-servers workers t3 store]}]
  (reset! running false)
  (doseq [stop stop-servers] (stop :timeout 1000))
  (t3/close! t3)
  (doseq [worker workers] (deref worker 10000 nil))
  (store/close! store))

(defn -main
  "Run the bridge with the config file named by the first argument or `T3_DOTS_BRIDGE_CONFIG`."
  [& args]
  (let [path (or (first args) (System/getenv "T3_DOTS_BRIDGE_CONFIG")
                 (throw (ex-info "Usage: t3-dots-bridge CONFIG.edn (or set T3_DOTS_BRIDGE_CONFIG)" {})))
        bridge (start! (read-config path))]
    (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable #(stop! bridge)))
    @(promise)))
