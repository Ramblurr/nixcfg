(ns t3-dots-bridge.core
  "Wiring: configuration, the phone connections, one worker per chat, and the
  agent tools.

  Each chat has one worker thread. It hands the chat's outbox in the store,
  the messages, answers and stops the phone sent, to T3 in the order the phone
  sent them, and removes each entry once T3 took it, so an acknowledged message
  survives a restart or a T3 outage. Its memory queue holds the event batches
  of the chat's T3 thread subscription, in arrival order.

  Frames reach the apps only after the store transaction that wrote them
  commits, under the store lock, so every app sees events and their changes
  in the order the store numbered them."
  (:require [babashka.cli :as cli]
            [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [ol.dirs :as dirs]
            [org.httpkit.server :as http]
            [t3-dots-bridge.agent-mcp :as agent-mcp]
            [t3-dots-bridge.approvals :as approvals]
            [t3-dots-bridge.dots :as dots]
            [t3-dots-bridge.html :as html]
            [t3-dots-bridge.mcp-stdio :as mcp-stdio]
            [t3-dots-bridge.push :as push]
            [t3-dots-bridge.qr :as qr]
            [t3-dots-bridge.runs :as runs]
            [t3-dots-bridge.store :as store]
            [t3-dots-bridge.t3 :as t3]
            [t3-dots-bridge.titles :as titles])
  (:import [java.net URI UnixDomainSocketAddress StandardProtocolFamily]
           [java.nio.channels ServerSocketChannel SocketChannel]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute BasicFileAttributes]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def ^:private app-name "t3-dots-bridge")

(defn default-config-path
  "The config file read when none is named: `config.edn` in the XDG config directory."
  []
  (str (fs/path (dirs/config-home app-name) "config.edn")))

(def ^:private read-timeout-seconds
  "How long a run's sheet waits for T3 to send a subagent's thread."
  20)

(defn- defaults []
  {:listen {:ip "127.0.0.1" :port 8787}
   :phone-token-file (str (fs/path (dirs/config-home app-name) "phone-token"))
   :state-dir (dirs/state-home app-name)
   :agent-name "T3"
   :agent-id "t3"
   :agent-mcp {:port 8788}
   :t3 {:url "http://127.0.0.1:3773" :bin "t3" :token-ttl "24h" :read-timeout-seconds read-timeout-seconds}
   :titles titles/defaults})

(defn- gateway-url?
  "Whether `s` is a ws:// or wss:// URL with a host and, if it names one, a valid port."
  [s]
  (try
    (let [uri (URI. s)
          port (.getPort uri)]
      (and (#{"ws" "wss"} (.getScheme uri))
           (not (str/blank? (.getHost uri)))
           (or (= -1 port) (< 0 port 65536))))
    (catch Exception _ false)))

(defn- deep-merge [a b]
  (if (and (map? a) (map? b)) (merge-with deep-merge a b) b))

(defn read-config
  "Read the EDN configuration file at `path` and fill in defaults. Throw ex-info when it is incomplete.

  | Key | Meaning |
  |-----|---------|
  | `:listen` | Where the phone WebSocket server listens: `{:socket path}` for a Unix socket, `:socket` for `phone.sock` in `$XDG_RUNTIME_DIR/t3-dots-bridge`, or `{:ip :port}`, by default 127.0.0.1:8787; port 0 picks a free one. |
  | `:phone-token-file` | File holding the bearer token the app presents, by default `phone-token` in `$XDG_CONFIG_HOME/t3-dots-bridge`. |
  | `:public-url` | Optional `wss://` URL the phone reaches the gateway at, for `pair`. |
  | `:state-dir` | Directory for the database and files, by default `$XDG_STATE_HOME/t3-dots-bridge`. |
  | `:agent-name`, `:agent-id` | Name and stable id the app shows. |
  | `:agent-mcp` | `{:port}` of the loopback agent MCP server; 0 picks a free one. |
  | `:t3` | `{:url :bin :token-ttl :read-timeout-seconds}`: T3 base URL, `t3` CLI, token lifetime, and how long a run's sheet waits for T3 to send a subagent's thread. |
  | `:chats` | Map of Dots chat to `{:thread-id}`; must hold `\"owner\"`. |
  | `:push` | Optional `{:subject}`: the VAPID contact, a `mailto:` or `https:` URI. Web Push is off without it, or with `{}`. |
  | `:titles` | `{:command :provider :model :timeout-seconds}`: the `pi` command that titles runs, the provider and model it asks, and how long a call may take; see [[titles/defaults]]. |"
  [path]
  (let [raw (edn/read-string (slurp (str path)))
        socket? (or (= :socket (:listen raw)) (and (map? (:listen raw)) (contains? (:listen raw) :socket)))
        config (deep-merge (cond-> (defaults) socket? (dissoc :listen)) raw)]
    (doseq [[k ok? what] [[:listen #(or (= :socket %)
                                        (and (map? %) (= [:socket] (keys %)) (string? (:socket %)))
                                        (and (map? %) (= #{:ip :port} (set (keys %))) (string? (:ip %)) (int? (:port %))))
                           "either {:socket \"/path\"}, :socket or {:ip \"127.0.0.1\" :port 8787}, not both"]
                          [:phone-token-file string? "a path"]
                          [:public-url #(or (nil? %) (string? %)) "a URL"]
                          [:state-dir string? "a path"]
                          [:chats #(and (map? %) (every? (comp string? :thread-id) (vals %))
                                        (contains? % dots/main-chat))
                           "a map of chat to {:thread-id ...} with an \"owner\" chat"]
                          [:titles #(and (map? %) (every? string? ((juxt :command :provider :model) %))
                                         (pos-int? (:timeout-seconds %)))
                           "{:command \"pi\" :provider \"...\" :model \"...\" :timeout-seconds 60}"]
                          [:push #(or (nil? %) (= {} %)
                                      (and (map? %) (string? (:subject %))
                                           (re-matches #"(mailto:|https://)\S+" (:subject %))))
                           "{:subject \"mailto:...\"} or {:subject \"https://...\"}"]]]
      (when-not (ok? (get config k))
        (throw (ex-info (str "Config " k " must be " what) {}))))
    config))

(defn- read-token
  "The phone token from the config's token file. Throw ex-info when it is empty."
  [config]
  (let [token (str/trim (slurp (:phone-token-file config)))]
    (when (str/blank? token) (throw (ex-info "The phone token file is empty" {})))
    token))

(defn- percent-encode
  "`s` with every byte outside the RFC 3986 unreserved set percent-encoded, a space as %20."
  [^String s]
  (-> (java.net.URLEncoder/encode s "UTF-8")
      (str/replace "+" "%20")
      (str/replace "*" "%2A")
      (str/replace "%7E" "~")))

(defn pairing-string
  "The string the app pairs with: the gateway `url` and the phone `token`."
  [url token]
  (str "mycroft://pair?v=1&url=" (percent-encode url) "&token=" (percent-encode token)))

(defn- log [& xs]
  (binding [*out* *err*] (apply println (str (java.time.Instant/now)) xs)))

(defn- broadcast!
  "Send `frame` to every app that got its welcome except `except`, once the current store transaction commits."
  [{:keys [store clients]} frame except]
  (store/after-commit! store #(doseq [ch @clients :when (not= ch except)]
                                (dots/send! ch frame))))

(defn- publish!
  "Store `event` and send it to every app except `except`, and note it for a
  push when it is push-worthy. Return the stored event."
  ([bridge event] (publish! bridge event nil))
  ([{:keys [store pusher] :as bridge} event except]
   (store/transaction store
                      (fn []
                        (let [stored (store/append! store event)]
                          (broadcast! bridge stored except)
                          (when-let [summary (and pusher (dots/push-summary stored))]
                            (push/note! pusher (:chat stored) summary))
                          stored)))))

(defn- approval-state
  "Return the state of approval request `id` for its push: `:unknown` until the main chat has caught
  up with T3 since the start, then `:pending` while it waits for the user, else `:closed`."
  [store synced id]
  (cond (not @synced) :unknown
        (= "pending" (:status (store/approval store id))) :pending
        :else :closed))

(defn- present?
  "Whether some app that got its welcome is in the foreground."
  [{:keys [clients foreground]}]
  (boolean (some @foreground @clients)))

(defn- set-foreground!
  "Record whether the app on `ch` is in the foreground. An app coming to the
  foreground has seen everything, so no push waits any more."
  [{:keys [store foreground pusher]} ch foreground?]
  (store/transaction store
                     #(do (swap! foreground (if foreground? conj disj) ch)
                          (when (and foreground? pusher) (push/seen! pusher)))))

(defn- notice!
  "Tell the phone about a bridge failure in `chat` as an agent message."
  [bridge chat text]
  (log chat text)
  (publish! bridge (dots/agent-message chat (str "[bridge] " text) nil)))

(defn- set-activity!
  "Keep `activity` (`:state`, `:label`, `:needs`) as what `chat`'s agent does, and tell the apps when it changed."
  [{:keys [activities] :as bridge} chat {:keys [state] :as activity}]
  (let [activity (assoc activity :state (name state))
        [old _] (swap-vals! activities assoc chat activity)]
    (when (not= activity (get old chat))
      (broadcast! bridge (dots/activity chat activity) nil))))

(def ^:private audio-suffixes
  {"audio/mp4" ".m4a" "audio/aac" ".aac" "audio/mpeg" ".mp3" "audio/ogg" ".ogg" "audio/webm" ".webm" "audio/wav" ".wav"})

(defn- suffix-of [file-name]
  (let [ext (fs/extension file-name)]
    (if (and (seq ext) (<= (count ext) 10) (re-matches #"[A-Za-z0-9]+" ext)) (str "." ext) "")))

(defn- thread-of [config chat] (get-in config [:chats chat :thread-id]))

;; Suggested replies
;;
;; The agent offers replies for the end of the run that runs when it calls `suggest_replies`. The
;; offer of run R is kept under `offer:R` as `{:replies}`, or `{:void true}` once a user message
;; reached R while it ran: replies then would answer a conversation that moved on. Writing an offer
;; and voiding it share the store lock, so either the call sees the message, or the message voids
;; the call's offer. `last-text:<chat>` is `{:run :id}`, the agent text T3 sent the chat last, which
;; carries the replies when its run completes. Each time T3 catches the thread up, the offers and
;; the pointer of runs that are over go, also those whose end the bridge never saw.

(def ^:private offer-prefix "offer:")
(defn- offer-key [run-id] (str offer-prefix run-id))
(defn- text-key [chat] (str "last-text:" chat))

(defn- void-offer!
  "Void the offer of run `run-id` of `chat`, which a user message reached while it ran. A run
  that ended without an offer can get none, and is left alone."
  [{:keys [store t3 config]} chat run-id]
  (store/transaction
   store
   #(when (or (store/kv store (offer-key run-id))
              (= run-id (t3/running-run t3 (thread-of config chat))))
      (store/kv-put! store (offer-key run-id) {:void true}))))

(defn- offer!
  "Keep `replies` for the end of the run the main chat runs now. Throw ex-info while the bridge
  is not caught up with T3, when no run is running, or when a user message reached it."
  [{:keys [store t3 config]} replies]
  (store/transaction
   store
   (fn []
     (let [thread-id (thread-of config dots/main-chat)
           _ (when-not (t3/following? t3 thread-id)
               (throw (ex-info "The bridge is reconnecting to T3, so it cannot tell which turn is running. Try again in a moment." {})))
           run-id (or (t3/running-run t3 thread-id)
                      (throw (ex-info "No turn is running, so there is no turn to end with these replies." {})))]
       (when (:void (store/kv store (offer-key run-id)))
         (throw (ex-info (str "The user wrote to you during this turn, so these replies were not offered: "
                              "they would answer a conversation that has moved on.")
                         {})))
       (store/kv-put! store (offer-key run-id) {:replies replies})))))

(defn- end-run!
  "Close the offer of run `run`, which ended in `chat`. When it completed, put the replies on the
  last agent text T3 sent for it and send that message to the apps again; otherwise, or when the
  run wrote no text, drop them."
  [{:keys [store] :as bridge} chat {:keys [run completed?]}]
  (store/transaction
   store
   (fn []
     (let [{:keys [replies]} (store/kv store (offer-key run))
           last-text (store/kv store (text-key chat))]
       (store/kv-put! store (offer-key run) nil)
       (when (and completed? replies (= run (:run last-text)))
         (when-let [event (store/update-event! store (:id last-text) assoc :replies replies)]
           (broadcast! bridge event nil)))))))

(defn- drop-ended-offers!
  "Remove the offers, and the last-text pointer of `chat`, whose run is over, now that T3 caught
  `chat`'s thread up. `runs` maps each run of the thread then to whether it ended. A run the thread
  has neither then nor now belongs to another thread, such as a former main thread. A run that
  started since is left to its own end."
  [{:keys [store t3 config]} chat runs]
  (let [thread-id (thread-of config chat)
        over? (fn [run] (if (contains? runs run) (get runs run) (not (t3/known-run? t3 thread-id run))))]
    (store/transaction
     store
     (fn []
       (when (= dots/main-chat chat)
         (doseq [k (store/kv-keys store offer-prefix)
                 :when (over? (subs k (count offer-prefix)))]
           (store/kv-put! store k nil)))
       (when (some-> (store/kv store (text-key chat)) :run over?)
         (store/kv-put! store (text-key chat) nil))))))

;; T3 to phone

(defn- set-delivery!
  "Move phone message `id` to `delivery` and send the apps its receipt, when its delivery now is one
  of `from`. A message not from the phone has no delivery and stays as it is.

  A phone message is `sent` once stored, `delivered` once T3 took it and while it waits in T3's
  queue, and `read` once the agent has it."
  [{:keys [store] :as bridge} id from delivery]
  (store/transaction
   store
   (fn []
     (when (contains? from (:delivery (store/event store id)))
       (store/update-event! store id assoc :delivery delivery)
       (broadcast! bridge (dots/receipt delivery id) nil)))))

(defn- follow-receipt!
  "Show T3 message `id` as T3 has it: read or waiting. Read is final, as on the phone: T3 requeues
  only a steer the agent never took."
  [{:keys [store] :as bridge} {:keys [id read?]}]
  (when-let [event-id (store/kv store (str "msg:" id))]
    (if read?
      (set-delivery! bridge event-id #{"sent" "delivered"} "read")
      (set-delivery! bridge event-id #{"sent"} "delivered"))))

(defn- import-message!
  "Turn a T3 thread message into a phone event, once per message id.

  A message the phone sent is already recorded under its id, so it is not shown twice. A user
  message voids the offer of the run it reached while that ran."
  [{:keys [store] :as bridge} chat {:keys [id role text turn during]}]
  (store/transaction
   store
   (fn []
     (let [message-key (str "msg:" id)
           new? (nil? (store/kv store message-key))
           event-id (or (store/kv store message-key)
                        (store/kv-put! store message-key
                                       (cond
                                         (str/blank? text) "none"
                                         (= role :user) (:id (publish! bridge (dots/user-message chat text)))
                                         :else (:id (publish! bridge (dots/agent-message
                                                                      chat text
                                                                      (some->> turn (str "turn:") (store/kv store))))))))]
       (when during
         (void-offer! bridge chat during))
       (when (and new? (= role :agent) turn (not= "none" event-id))
         (store/kv-put! store (text-key chat) {:run turn :id event-id}))
       (when (and (= role :user) turn (not= "none" event-id))
         (store/kv-put! store (str "turn:" turn) event-id))))))

;; Questions

(defn- request-key [request-id] (str "question:" request-id))
(defn- card-key [clarify-id] (str "card:" clarify-id))
(defn- open-key [chat] (str "open-questions:" chat))
(defn- listed-key [chat] (str "t3-pending:" chat))

(defn- reshow-card!
  "Change question card `clarify-id` to `(apply f event args)` and send it to the apps again."
  [{:keys [store] :as bridge} clarify-id f & args]
  (when-let [event (apply store/update-event! store clarify-id f args)]
    (broadcast! bridge event nil)))

(defn- change-request!
  "Replace question request `request-id` by `(f request)`, in one transaction.
  Keep the chat's list of open requests and show the phone every card that
  became pending again or closed. Return the new request.

  A request whose every question has choices is `open` with one card per
  question until T3 takes the phone's answers (`answered`) or closes it
  elsewhere (`closed`). Any other request is `desk`: the phone was told to
  answer it in T3 and has no card for it. A card is:

  | State | Meaning |
  |-------|---------|
  | `pending` | Shown and waiting for a tap. |
  | `answered` | Tapped; `:answer` holds the choice for T3 and `:response` the text the phone shows on the card, its `answer`. Once every card of an open request is answered, its answers wait in the outbox until T3 takes or refuses them. |
  | `closed` | T3 closed the request without the phone's answers. The phone shows it closed. |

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
           "pending" (reshow-card! bridge (:clarify-id after) dissoc :answer)
           "answered" (reshow-card! bridge (:clarify-id after) assoc :answer (:response after))
           "closed" (reshow-card! bridge (:clarify-id after) dots/closed-clarify)
           nil))
       new))))

(defn- in-flight?
  "Return true when every card of open `request` is answered, so its answers wait for T3."
  [{:keys [state cards]}]
  (and (= "open" state) (every? #(= "answered" (:state %)) cards)))

(defn- with-cards [request state]
  (update request :cards (partial mapv #(-> % (assoc :state state) (dissoc :answer :response)))))

(defn- answer-value
  "The answer T3 takes for the choices tapped on `card`: each choice's value, else its label."
  [{:keys [options multi-select?]} responses]
  (let [value (fn [response] (or (some #(when (= response (:label %)) (or (:value %) (:label %))) options) response))]
    (if multi-select? (mapv value responses) (value (first responses)))))

(defn- ask!
  "Show T3 question request `request-id` to the phone, unless it was shown
  before: one card per question when every question has choices, else one
  message that asks the user to answer in T3."
  [{:keys [store] :as bridge} chat thread-id {request-id :id questions :questions}]
  (store/transaction
   store
   #(when (nil? (store/kv store (request-key request-id)))
      (change-request!
       bridge request-id
       (constantly
        (if (every? (comp seq :options) questions)
          {:id request-id :chat chat :thread-id thread-id :state "open"
           :cards (mapv (fn [{:keys [id question options multi-select?]}]
                          (let [event (publish! bridge (dots/clarify chat question (map :label options) multi-select?))]
                            (store/kv-put! store (card-key (:id event)) request-id)
                            {:clarify-id (:id event) :question-id id :options options
                             :multi-select? multi-select? :state "pending"}))
                        questions)}
          (do (publish! bridge (dots/agent-message chat (str (str/join "\n\n" (map :question questions))
                                                             "\n\n(Answer this in T3.)")
                                                   nil))
              {:id request-id :chat chat :state "desk"})))))))

(defn- tap!
  "Record the phone's tap on question card `clarify-id`: the choices `responses`,
  shown on the card as `response`. Once every card of its request is answered,
  put the answers in the outbox under one answer id. A repeated tap on an
  answered card changes nothing. Return the card's chat, or nil for an unknown
  card."
  [{:keys [store] :as bridge} clarify-id response responses]
  (store/transaction
   store
   (fn []
     (when-let [request-id (store/kv store (card-key clarify-id))]
       (let [{:keys [chat state cards]} (store/kv store (request-key request-id))
             card (some #(when (= clarify-id (:clarify-id %)) %) cards)
             tapped (fn [card]
                      (cond-> card
                        (= clarify-id (:clarify-id card))
                        (assoc :state "answered" :answer (answer-value card responses) :response response)))]
         (cond
           (and (= "open" state) (= "pending" (:state card)))
           (when (in-flight? (change-request! bridge request-id #(update % :cards (partial mapv tapped))))
             (store/outbox-put! store chat {:op "answer" :id (dots/new-id) :request-id request-id}))

           (= "answered" (:state card)) nil

           :else (notice! bridge chat "That question is closed."))
         chat)))))

(defn- sync-questions!
  "Follow T3's `pending` question requests in `chat`: show the new ones, and
  close the open ones T3 no longer has pending, unless their answers wait for
  T3, which then decides."
  [{:keys [store] :as bridge} chat thread-id pending]
  (store/transaction
   store
   (fn []
     (store/kv-put! store (listed-key chat) (not-empty (mapv :id pending)))
     (doseq [request pending]
       (ask! bridge chat thread-id request))
     (let [pending-ids (set (map :id pending))]
       (doseq [request-id (store/kv store (open-key chat) [])
               :when (not (or (pending-ids request-id)
                              (in-flight? (store/kv store (request-key request-id)))))]
         (change-request! bridge request-id #(-> % (assoc :state "closed") (with-cards "closed"))))))))

(defn- follow-queue!
  "Tell the phone when T3 starts holding the queue of `chat`, once until T3 releases it."
  [{:keys [store] :as bridge} chat {:keys [held? failed?]}]
  (store/transaction
   store
   (fn []
     (let [k (str "queue-held:" chat)]
       (when (and held? (not (store/kv store k)))
         (notice! bridge chat (str (when failed? "The run failed, so ") "T3 is holding the queued messages. "
                                   "Sending a new message normally releases them.")))
       (store/kv-put! store k (when held? true))))))

(def ^:private activity-kinds #{:run :run-text :step :subagent :usage})

(declare set-settings! take-tasks!)

(defn- batch-approvals
  "Return the approval records of the batch of T3 thread events `events`, the last of each request,
  in the order of their last record."
  [events]
  (let [records (filterv (comp #{:approval} :kind)
                         (mapcat #(if (= :snapshot (:kind %)) @(:records %) [%]) events))
        last-of (into {} (map-indexed (fn [i {:keys [id]}] [id i])) records)]
    (keep-indexed (fn [i {:keys [id] :as record}] (when (= i (last-of id)) record)) records)))

(defn- import-events!
  "Apply a batch of T3 thread events to `chat`, then keep `cursor` for the next start. The main
  chat's activity records go to its runs, and its approval records to its approvals: each request
  as the batch leaves it, so one that came and went within it, as in the events T3 replays on a
  resume, never shows as pending. Once the main chat has caught up with T3, its approvals' pushes
  may go."
  [{:keys [store config runs approvals approvals-synced] :as bridge} chat events cursor]
  (let [thread-id (thread-of config chat)
        now (System/currentTimeMillis)]
    (doseq [{:keys [kind] :as event} events]
      (cond
        (activity-kinds kind) (when (= dots/main-chat chat)
                                (store/transaction store #(runs/import! runs thread-id event)))
        (= :snapshot kind) (when (= dots/main-chat chat)
                             (runs/import-snapshot! runs @(:records event) (:whole? event) now))
        :else (case kind
                :message (import-message! bridge chat event)
                :receipt (follow-receipt! bridge event)
                :questions (sync-questions! bridge chat thread-id (:pending event))
                :activity (set-activity! bridge chat event)
                :queue (follow-queue! bridge chat event)
                :settings (when (= dots/main-chat chat) (set-settings! bridge event))
                :run-ended (end-run! bridge chat event)
                :synchronized (do (drop-ended-offers! bridge chat (:runs event))
                                  (when (= dots/main-chat chat) (runs/synchronized! runs now)))
                :failed (notice! bridge chat (:message event))
                nil)))
    (when (= dots/main-chat chat)
      (run! #(approvals/import! approvals %) (batch-approvals events))
      (when (some (comp #{:synchronized} :kind) events) (reset! approvals-synced true))
      (runs/flush-titles! runs now))
    (when cursor
      (store/kv-put! store (str "cursor:" thread-id) cursor))))

(defn- import-child-events!
  "Store the activity records of child thread `child`, a subagent's, which the bridge follows live."
  [{:keys [store runs]} child events]
  (store/transaction store
                     #(doseq [{:keys [kind] :as event} events
                              record (cond (activity-kinds kind) [event]
                                           (= :snapshot kind) @(:records event))]
                        (runs/import! runs child record))))

;; Phone to T3, run by the chat worker

(def ^:private retry-ms 5000)

(defn- attachment [store {:keys [id kind name mime] :as event}]
  {:name (if (= "voice" kind) (str "voice-note-" (subs id 0 8) (get audio-suffixes mime ".audio")) name)
   :mime mime
   :path (store/blob-path store (dots/blob-name event))})

(defn- hand-over!
  "Make the T3 call `f` for outbox entry `n`. When T3 takes it, remove the
  entry and call `taken`; when T3 refuses it, remove the entry and call
  `(refused e)`; each in one transaction. Return false when T3 could not be
  reached or the call's outcome is unknown, so the entry goes again later,
  unchanged."
  [{:keys [store]} chat n f taken refused]
  (let [e (try (f) nil (catch clojure.lang.ExceptionInfo e e))]
    (if (and e (not (:refused (ex-data e))))
      (do (log chat "T3 did not take outbox entry" n "yet:" (ex-message e)) false)
      (do (store/transaction store #(do (store/outbox-done! store n) (if e (refused e) (taken))))
          true))))

(defn- attach!
  "Return T3's attachment for the file of phone event `event`. Keep it with the
  event's upload, so that sending the event again does not upload it again."
  [{:keys [store t3]} {:keys [upload_id] :as event}]
  (let [upload (some->> upload_id (store/upload store))
        attachment (t3/attach! t3 (attachment store event) (:t3 upload))]
    (when (and upload (not= attachment (:t3 upload)))
      (store/upload-t3! store upload_id attachment))
    attachment))

(defn- send-event!
  "Send phone event `event`, outbox entry `n`, to T3 as a message under the event's id."
  [{:keys [t3 config] :as bridge} chat n {:keys [id text] :as event}]
  (hand-over! bridge chat n
              #(t3/send-message! t3 (thread-of config chat)
                                 {:id id :text text
                                  :attachments (if (dots/blob-name event) [(attach! bridge event)] [])})
              ;; The thread can show T3 has it, even read, before T3's reply comes.
              #(set-delivery! bridge id #{"sent"} "delivered")
              #(notice! bridge chat (str "T3 refused the message: " (ex-message %)))))

(defn- answer!
  "Send the answers of question request `request-id`, outbox entry `n`, to T3
  under answer `id`. T3 replays a repeated `id`, so an answer it took before a
  restart stays an answer. When T3 refuses them, the cards wait again, or
  close when T3 no longer lists the request."
  [{:keys [store t3] :as bridge} chat n {:keys [id request-id]}]
  (let [{:keys [thread-id cards]} (store/kv store (request-key request-id))]
    (hand-over! bridge chat n
                #(t3/answer! t3 thread-id {:id id :request-id request-id
                                           :answers (into {} (map (juxt :question-id :answer)) cards)})
                #(change-request! bridge request-id (fn [request] (assoc request :state "answered")))
                (fn [e]
                  (if (some #{request-id} (store/kv store (listed-key chat)))
                    (do (change-request! bridge request-id #(with-cards % "pending"))
                        (notice! bridge chat (str "T3 refused your answer, answer again: " (ex-message e))))
                    (change-request! bridge request-id #(-> % (assoc :state "closed") (with-cards "closed"))))))))

(defn- stop-turn!
  "Stop the run `work` names in `chat`, outbox entry `n`: the run that ran
  when the phone asked. A stop is tried once: when it fails, the entry goes
  and the phone is told, unless the bridge is stopping, when it waits for the
  next start and goes again under the same command id."
  [{:keys [store t3 config running] :as bridge} chat n work]
  (let [e (try (t3/stop! t3 (thread-of config chat) work) nil (catch clojure.lang.ExceptionInfo e e))]
    (if (and e (not @running))
      (do (log chat "Stopped before stop finished:" (ex-message e)) false)
      (do (store/transaction store #(do (store/outbox-done! store n)
                                        (when e (notice! bridge chat (str "T3 refused stop: " (ex-message e))))))
          true))))

(defn- drain-outbox!
  "Hand the outbox of `chat` to T3 in order. Each entry is removed in the
  transaction that records what T3 did with it. Return true when T3 could not
  be reached and the rest waits."
  [{:keys [store running] :as bridge} chat]
  (loop []
    (when-let [{:keys [n work]} (and @running (store/outbox-first store chat))]
      (if (case (:op work)
            "send" (send-event! bridge chat n (store/event store (:event-id work)))
            "answer" (answer! bridge chat n work)
            "stop" (stop-turn! bridge chat n work))
        (recur)
        true))))

(defn- perform! [{:keys [running] :as bridge} chat [op & args]]
  (try
    (case op
      :drain nil
      :t3-events (apply import-events! bridge chat args)
      :child-events (apply import-child-events! bridge args)
      :tasks (take-tasks! bridge))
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

(defn- once!
  "Do what the app's item `client-id` asks, `(f)`, which returns its ack or
  nil, and keep that ack in the same transaction. Send `ch` the ack once it
  commits and return it.

  The app resends what it queued while offline, so a `client-id` acknowledged
  before gets its old ack again, before anything looks at the current state,
  and `f` is not called."
  [{:keys [store]} ch client-id f]
  (store/transaction
   store
   (fn []
     (when-let [ack (or (store/kv store (str "ack:" client-id))
                        (some->> (f) (store/kv-put! store (str "ack:" client-id))))]
       (store/after-commit! store #(dots/send! ch ack))
       ack))))

(defn- accept!
  "Store the phone message `make-event` builds and acknowledge it, in one
  transaction with `queue!`, which puts its outbox work in the store, once per
  `client-id` (see [[once!]]). The message voids the offer of the run it
  reaches while that runs. When `make-event` throws ex-info with a `:code`,
  store nothing and send the app that error."
  [{:keys [store t3 config] :as bridge} ch {:keys [chat client-id frame-ids]} make-event queue!]
  (try
    (once! bridge ch client-id
           #(let [event (publish! bridge (assoc (make-event) :client_id client-id :delivery "sent") ch)]
              (store/kv-put! store (str "msg:" (:id event)) (:id event))
              (some->> (t3/running-run t3 (thread-of config chat)) (void-offer! bridge chat))
              (queue! event)
              (dots/ack client-id event)))
    (enqueue! bridge chat [:drain])
    (catch clojure.lang.ExceptionInfo e
      (if-let [code (:code (ex-data e))]
        (dots/send! ch (dots/error code frame-ids))
        (throw e)))))

(defn- phone-upload
  "Return the upload a file or voice `command` names. Throw ex-info with
  `:code` when the bridge does not have it."
  [store {:keys [upload-id]}]
  (or (store/upload store upload-id)
      (throw (ex-info (str "No upload " upload-id) {:code "upload_missing"}))))

(defn- queue-send! [{:keys [store]} {:keys [chat id]}]
  (store/outbox-put! store chat {:op "send" :event-id id}))

(defn- refusing
  "Call `f`, which answers frame `command` on `ch`; when it throws ex-info with a `:code`, answer that
  error, with the `:message` it carries, if any."
  [ch command f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (let [{:keys [code message]} (ex-data e)]
           (cond
             message (dots/send! ch (dots/error code (:frame-ids command) message))
             code (dots/send! ch (dots/error code (:frame-ids command)))
             :else (throw e))))))

(defn- activity-snapshot
  "Return the main chat's `activity_snapshot`: its activity, the phone event of the message its
  running run answers while it thinks or works, and its scheduled tasks, which run with its thread's
  current settings."
  [{:keys [store t3 config activities tasks settings]}]
  (let [{:keys [state] :as activity} (get @activities dots/main-chat {:state "idle"})
        turn (when (#{"thinking" "working"} state)
               (some->> (t3/active-run t3 (thread-of config dots/main-chat)) (str "turn:") (store/kv store)))]
    (dots/activity-snapshot activity turn @tasks @settings)))

(defn- set-tasks!
  "Keep `(f tasks)`, of the scheduled tasks the main chat has, those that run in its thread, and send
  every app but `except` the new snapshot when they changed."
  [{:keys [config tasks] :as bridge} f except]
  (let [thread (thread-of config dots/main-chat)
        [old new] (swap-vals! tasks #(filterv (comp #{thread} :thread) (f %)))]
    (when (not= old new)
      (broadcast! bridge (activity-snapshot bridge) except))))

(defn- tasks-arrived!
  "Hand T3's list of scheduled tasks `tasks` to the main chat's worker, off T3's socket. A list that
  arrives before the worker took the last replaces it."
  [{:keys [incoming-tasks] :as bridge} tasks]
  (when (nil? (first (reset-vals! incoming-tasks tasks)))
    (enqueue! bridge dots/main-chat [:tasks])))

(defn- take-tasks!
  "Keep the newest list of scheduled tasks T3 sent, see [[tasks-arrived!]]."
  [{:keys [incoming-tasks] :as bridge}]
  (when-some [tasks (first (reset-vals! incoming-tasks nil))]
    (set-tasks! bridge (constantly tasks) nil)))

(defn- set-settings!
  "Keep the model and runtime mode the main chat's thread runs with, which its scheduled tasks run
  with, and send every app the new snapshot when they changed."
  [{:keys [settings] :as bridge} {:keys [model runtime-mode]}]
  (let [[old new] (swap-vals! settings (constantly {:model model :runtime-mode runtime-mode}))]
    (when (not= old new)
      (broadcast! bridge (activity-snapshot bridge) nil))))

(defn- on-frame [{:keys [store t3 config activities clients pusher runs tasks approvals] :as bridge} ch {:keys [type chat] :as command}]
  (if (and chat (not (contains? (:chats config) chat)))
    (dots/send! ch (dots/error "unknown_chat" (:frame-ids command)))
    (case type
      :hello
      (store/transaction
       store
       #(do (some->> (:viewport command) (store/kv-put! store "viewport"))
            (dots/send! ch (dots/welcome {:agent-name (:agent-name config) :agent-id (:agent-id config)
                                          :seq (store/last-seq store)
                                          :activities (merge (zipmap (keys (:chats config)) (repeat "idle"))
                                                             (update-vals @activities :state))
                                          :vapid (some-> pusher push/vapid-public)}
                                         (:last-seq command)
                                         (fn [seq limit] (store/since store seq limit))
                                         (fn [limit] (store/page store dots/main-chat nil limit))))
            (swap! clients conj ch)
            (set-foreground! bridge ch (:foreground command))))

      :presence
      (set-foreground! bridge ch (:foreground command))

      :push-register
      (cond (nil? pusher) (dots/send! ch (dots/error "push_disabled" (:frame-ids command)))
            (not (push/register! pusher (:subscription command))) (dots/send! ch (dots/error "invalid_push" (:frame-ids command))))

      :push-unregister
      (if pusher
        (push/unregister! pusher (:endpoint command))
        (dots/send! ch (dots/error "push_disabled" (:frame-ids command))))

      :history-page
      (dots/send! ch (dots/history-page chat (:before-seq command)
                                        (store/page store chat (:before-seq command) (:limit command))))

      :message
      (accept! bridge ch command #(dots/user-message chat (:text command)) #(queue-send! bridge %))

      :voice
      (accept! bridge ch command
               #(let [upload (phone-upload store command)]
                  (dots/voice-message
                   (assoc (select-keys command [:chat :mime :duration-ms :waveform])
                          :id (dots/new-id) :role "user" :blob-name (:blob upload) :upload-id (:id upload))))
               #(queue-send! bridge %))

      :file
      (accept! bridge ch command
               #(let [upload (phone-upload store command)]
                  (dots/file-message
                   (assoc (select-keys command [:chat :name :mime :caption])
                          :id (dots/new-id) :role "user" :size (:size upload) :blob-name (:blob upload) :upload-id (:id upload))))
               #(queue-send! bridge %))

      :blob-get
      (let [event (store/event store (:id command))]
        (dots/send! ch (dots/blob-reply (:reply command) (:id command) event
                                        (some->> event dots/blob-name (store/read-blob store)))))

      :reaction
      (when (store/update-event! store (:message-id command) assoc :user_reaction (:emoji command))
        (broadcast! bridge (dots/reaction (:message-id command) (:emoji command)) ch))

      :clarify
      (let [{:keys [client-id clarify-id]} command
            tap #(some->> (tap! bridge clarify-id (:response command) (:responses command))
                          (hash-map :id clarify-id :chat)
                          (dots/ack client-id))]
        (if-let [{card-chat :chat} (once! bridge ch client-id tap)]
          (enqueue! bridge card-chat [:drain])
          (dots/send! ch (dots/error "unknown_clarify" (:frame-ids command)))))

      :batch
      (doseq [item (:items command)]
        (on-frame bridge ch item))

      :stop
      (if-let [run-id (t3/active-run t3 (thread-of config chat))]
        (do (store/outbox-put! store chat {:op "stop" :run-id run-id :command-id (str "dots-stop:" (random-uuid))})
            (enqueue! bridge chat [:drain]))
        (notice! bridge chat "Nothing to stop: no turn is running."))

      :activity-get
      (dots/send! ch (activity-snapshot bridge))

      ;; T3 answers an action after it took it, so the action waits off the socket's thread.
      :cron-action
      (future
        (let [{:keys [id action frame-ids]} command]
          (if-not (some #(= id (:id %)) @tasks)
            (dots/send! ch (dots/error "unknown_cron" frame-ids))
            (try
              (let [task (t3/task-action! t3 id action)]
                (set-tasks! bridge (fn [old] (keep #(if (= id (:id %)) task %) old)) ch)
                (dots/send! ch (activity-snapshot bridge)))
              (catch clojure.lang.ExceptionInfo e
                (dots/send! ch (dots/error "cron_refused"
                                           (assoc frame-ids :message (or (:message (ex-data e)) (ex-message e))))))))))

      :runs-get
      (refusing ch command #(dots/send! ch (runs/runs-page runs (:before command) (:limit command))))

      ;; Reading a child thread waits for T3, so a sheet is answered off the socket's thread.
      :run-get
      (future
        (refusing ch command
                  #(dots/send! ch (or (runs/run-reply runs (:run command) (:group command) (:before command))
                                      (dots/error "unknown_run" (:frame-ids command))))))

      :run-watch
      (runs/watch! runs ch (:run command))

      :approvals-get
      (refusing ch command #(dots/send! ch (approvals/page approvals (:before command))))

      :approval-get
      (refusing ch command #(dots/send! ch (approvals/scope-reply approvals (:approval-id command))))

      ;; Answering waits for T3, so it runs off the socket's thread.
      :approval
      (future (refusing ch command #(approvals/answer! approvals (:approval-id command) (:choice command)
                                                       (:scope-id command))))

      :usage-get
      (dots/send! ch (runs/usage runs (:from command) (:to command)))

      :unsupported
      (dots/send! ch (dots/error "unknown_type" (:frame-ids command)))

      :invalid
      (dots/send! ch (dots/error (:code command) (:frame-ids command))))))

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

(defn- agent-html
  "Return the agent's HTML: `html`, or the text of the file at `path`. Throw
  ex-info when the file is missing or the HTML is larger than the phone takes."
  [html path]
  (let [too-large #(ex-info (str "The HTML is " % " bytes; the most is " html/max-bytes " bytes ("
                                 (quot html/max-bytes 1024) " KiB), whether passed as html or as a file. "
                                 "Make it smaller, for example by linking large images instead of inlining them.")
                            {})]
    (when path
      (when-not (fs/regular-file? path) (throw (ex-info (str "No such file: " path) {})))
      (when (> (fs/size path) html/max-bytes) (throw (too-large (fs/size path)))))
    (let [html (if path (slurp (str path)) html)
          n (count (.getBytes ^String html "UTF-8"))]
      (when (> n html/max-bytes) (throw (too-large n)))
      html)))

(defn- agent-render-html!
  "Show the agent's HTML in the main chat as a new message, or as revision n+1
  of rendered HTML message `replace`, in its place."
  [{:keys [store] :as bridge} {:keys [html path title replace]}]
  (let [page (.getBytes ^String (html/page (agent-html html path)) "UTF-8")]
    (store/transaction
     store
     (fn []
       (let [old (when replace
                   (let [event (store/event store replace)]
                     (when-not (= "html" (:kind event))
                       (throw (ex-info (str "No rendered HTML " replace " to replace") {})))
                     event))
             id (or replace (dots/new-id))
             rev (inc (:rev old 0))
             event (dots/html-message {:id id :chat dots/main-chat :title title :size (alength page) :rev rev
                                       :blob-name (store/write-blob! store id (str "-" rev ".html") page)})]
         (if old
           (broadcast! bridge (store/update-event! store id merge (dissoc event :ts)) nil)
           (publish! bridge event))
         (str "Shown on the phone as rendered HTML " id (when old (str ", revision " rev)) ". "
              "To update it in place, call render_html with replace \"" id "\"."))))))

(defn- agent-react! [{:keys [store pusher] :as bridge} emoji]
  (store/transaction
   store
   (fn []
     (let [message (or (store/latest-phone-message store dots/main-chat)
                       (throw (ex-info "The phone has sent no message yet." {})))]
       (store/update-event! store (:id message) assoc :agent_reaction emoji)
       (broadcast! bridge (dots/reaction (:id message) emoji) nil)
       (when pusher
         (push/note! pusher dots/main-chat (dots/reaction-summary message emoji (store/last-seq store))))
       (str "Reacted " emoji " to: " (let [text (str (:text message))] (subs text 0 (min 80 (count text)))))))))

(defn- agent-suggest-replies! [bridge replies]
  (offer! bridge replies)
  ;; An agent writes after a tool result; a bare acknowledgment invites it to announce the replies,
  ;; which would then sit under that announcement.
  (str "Queued. Now write your answer as your final message, unless you already gave it in full; "
       "then end the turn. Never mention the replies."))

;; Phone listener

(defn- socket?
  "Return true when `path` is a Unix socket, not following a symlink."
  [path]
  (= 0140000 (bit-and 0170000 (Files/getAttribute (fs/path path) "unix:mode"
                                                  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))))

(defn- file-key
  "Return the identity (device and inode) of the file at `path`, not following a symlink, or nil when
  there is none."
  [path]
  (try (.fileKey (Files/readAttributes (fs/path path) BasicFileAttributes
                                       (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))
       (catch java.nio.file.NoSuchFileException _ nil)))

(defn- check-socket-dir!
  "Throw unless the directory holding the socket at `path` is a real directory this process's user owns
  and no other user can write, so no one else can take the socket's name while the bridge is down."
  [path]
  (let [dir (fs/parent (fs/absolutize path))
        attrs (try (Files/readAttributes dir "unix:mode,uid,isDirectory,isSymbolicLink"
                                         (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                   (catch java.nio.file.NoSuchFileException _ nil))
        uid (Files/getAttribute (fs/path "/proc/self") "unix:uid" (into-array LinkOption []))
        problem (cond
                  (nil? attrs) "does not exist; create it, owned by this user with mode 0700"
                  (get attrs "isSymbolicLink") "is a symlink; name the real directory"
                  (not (get attrs "isDirectory")) "is not a directory"
                  (not= uid (get attrs "uid")) (str "is owned by uid " (get attrs "uid") ", not this user (uid " uid
                                                    "); use a directory this user owns")
                  (pos? (bit-and 8r022 (get attrs "mode"))) (str "is writable by group or others; run chmod go-w " dir))]
    (when problem
      (throw (ex-info (str "Config :listen :socket " path ": directory " dir " " problem) {})))))

(def ^:private max-socket-path
  "The longest socket path, in bytes, the bridge accepts. It leaves room for the private directory the
  socket is bound in first."
  90)

(defn- serve-unix!
  "Run `handler` on a Unix socket at `path`, mode 0600, replacing a stale socket
  there but not one a live process listens on. Return a stop function that also
  removes the socket file, unless another socket has replaced it.

  The socket is bound in a new directory only this user can enter, set to
  0600, then renamed into place, so no other user can connect to it at any
  moment whatever the umask. That directory's name is `.sock-` and 8 hex digits,
  so the path bound there is at most 15 bytes longer than a [[max-socket-path]]
  path, within the 106 bytes a socket path may have."
  [handler path opts]
  (let [n (count (.getBytes (str (fs/absolutize path)) "UTF-8"))]
    (when (> n max-socket-path)
      (throw (ex-info (str "Config :listen :socket " path " is " n " bytes long; a socket path may be at most "
                           max-socket-path " bytes") {}))))
  (check-socket-dir! path)
  (when (fs/exists? path {:nofollow-links true})
    (when-not (socket? path)
      (throw (ex-info (str "Config :listen :socket " path " exists and is not a socket") {})))
    (when (try (.close (SocketChannel/open (UnixDomainSocketAddress/of (str path)))) true
               (catch java.io.IOException _ false))
      (throw (ex-info (str "Config :listen :socket: another process is listening on " path) {}))))
  (let [private (loop []
                  (or (try (fs/create-dir (fs/path (fs/parent (fs/absolutize path)) (str ".sock-" (subs (str (random-uuid)) 0 8)))
                                          {:posix-file-permissions "rwx------"})
                           (catch java.nio.file.FileAlreadyExistsException _ nil))
                      (recur)))
        bound (fs/path private "s")]
    (try
      (let [stop (http/run-server handler (assoc opts
                                                 :address-finder #(UnixDomainSocketAddress/of (str bound))
                                                 :channel-factory (fn [_] (ServerSocketChannel/open StandardProtocolFamily/UNIX))))
            key (try
                  (fs/set-posix-file-permissions bound "rw-------")
                  (let [key (file-key bound)]
                    (fs/move bound path {:atomic-move true})
                    key)
                  (catch Exception e
                    (stop)
                    (throw e)))]
        (fn [& args]
          (apply stop args)
          (when (= key (file-key path))
            (fs/delete-if-exists path))))
      (finally
        (fs/delete-if-exists bound)
        (fs/delete private)))))

(defn- runtime-socket!
  "Return the path of `phone.sock` in `$XDG_RUNTIME_DIR/t3-dots-bridge`, creating that directory with mode 0700.
  Throw ex-info when there is no runtime directory."
  []
  (let [dir (or (dirs/runtime-dir app-name)
                (throw (ex-info "Config :listen :socket needs XDG_RUNTIME_DIR; name a socket path instead" {})))]
    (fs/create-dirs dir {:posix-file-permissions "rwx------"})
    (str (fs/path dir "phone.sock"))))

(defn- serve-phone!
  "Run `handler` where config `listen` says. Return its stop function; on TCP,
  its metadata holds the bound port as `:local-port`.

  http-kit answers 413 to a request whose body is larger than T3 takes, from
  its Content-Length, before reading the body."
  [handler {:keys [socket ip port]}]
  (let [opts {:max-ws (* 32 1024 1024) :max-body t3/max-file-bytes}]
    (if socket
      (serve-unix! handler socket opts)
      (http/run-server handler (assoc opts :ip ip :port port)))))

(defn- phone-url [{:keys [socket ip port]}]
  (if socket
    (str "unix:" socket " at /dots/ws")
    (str "ws://" ip ":" port "/dots/ws")))

;; Lifecycle

(defn start!
  "Start the bridge from `config` (see [[read-config]]). Return a bridge map; stop it with [[stop!]].

  A port of 0 in the config binds a free port. The bridge map holds the bound
  ports as `:phone-port`, nil on a Unix socket, and `:agent-mcp-port`.

  `now` is the push clock, in epoch ms."
  ([config] (start! config {:now #(System/currentTimeMillis)}))
  ([config {:keys [now]}]
   (let [token (read-token config)
         listen (if (= :socket (:listen config)) {:socket (runtime-socket!)} (:listen config))
         store (store/open! (:state-dir config))
         clients (atom #{})
         foreground (atom #{})
         approvals-synced (atom false)
         queues (into {} (map (fn [chat] [chat (LinkedBlockingQueue.)])) (keys (:chats config)))
         t3-client (t3/client {:url (get-in config [:t3 :url]) :bin (get-in config [:t3 :bin])
                               :ttl (get-in config [:t3 :token-ttl]) :log log})
         runs-ctx {:store store :t3 t3-client :thread (thread-of config dots/main-chat)
                   :titles-config (:titles config) :title-dir (titles/work-dir! (:state-dir config))
                   :reader (runs/reader log)
                   :read-timeout-ms (* 1000 (or (get-in config [:t3 :read-timeout-seconds]) read-timeout-seconds))
                   :watching (atom {}) :children (atom #{}) :touched (atom #{}) :log log
                   :broadcast! #(broadcast! {:store store :clients clients} % nil)
                   :send! dots/send!
                   :on-child-events #(.put ^LinkedBlockingQueue (get queues dots/main-chat) [:child-events %1 %2])}
         runs-ctx (assoc runs-ctx :titles (titles/start! (runs/title-job runs-ctx) log))
         bridge {:config config
                 :store store
                 :t3 t3-client
                 :runs runs-ctx
                 :clients clients
                 :foreground foreground
                 :approvals-synced approvals-synced
                 :activities (atom {})
                 :tasks (atom [])
                 :incoming-tasks (atom nil)
                 :settings (atom {:model nil :runtime-mode nil})
                 :running (atom true)
                 :queues queues
                 :pusher (when-let [subject (get-in config [:push :subject])]
                           (push/start! {:store store :state-dir (:state-dir config) :subject subject
                                         :chats (keys (:chats config)) :now now :log log
                                         :present? #(present? {:clients clients :foreground foreground})
                                         :approval-state #(approval-state store approvals-synced %)
                                         :payload #(dots/push-payload config %1 %2)}))}
         bridge (assoc bridge :approvals {:store store :t3 t3-client :thread (thread-of config dots/main-chat)
                                          :publish! #(publish! bridge %)
                                          :broadcast! #(broadcast! bridge % nil)
                                          :closed! #(some-> (:pusher bridge) (push/approval-closed! %))})
         _ (doseq [[chat {:keys [thread-id]}] (:chats config)]
             (t3/subscribe! (:t3 bridge) thread-id (store/kv store (str "cursor:" thread-id))
                            #(enqueue! bridge chat [:t3-events %1 %2])))
         _ (t3/watch-tasks! (:t3 bridge) #(tasks-arrived! bridge %))
         stop-phone (try (t3/start! (:t3 bridge))
                         (serve-phone! (dots/handler {:token token
                                                      :on-close #(do (swap! (:clients bridge) disj %)
                                                                     (swap! foreground disj %)
                                                                     (runs/watch! runs-ctx % nil))
                                                      :on-frame #(on-frame bridge %1 %2)
                                                      :upload #(store/upload store %)
                                                      :put-upload! #(store/put-upload! store %1 %2)})
                                       listen)
                         (catch Exception e
                           (t3/close! (:t3 bridge))
                           (titles/stop! (:titles runs-ctx))
                           (runs/stop-reader! (:reader runs-ctx))
                           (some-> (:pusher bridge) push/stop!)
                           (store/close! store)
                           (throw e)))
         stop-agent (agent-mcp/start! (get-in config [:agent-mcp :port]) (thread-of config "owner")
                                      {:send-file #(agent-send-file! bridge %)
                                       :render-html #(agent-render-html! bridge %)
                                       :react #(agent-react! bridge %)
                                       :suggest-replies #(agent-suggest-replies! bridge %)
                                       :viewport #(store/kv store "viewport")})
         phone-port (:local-port (meta stop-phone))
         agent-mcp-port (:local-port (meta stop-agent))
         workers (mapv (fn [chat] (future (run-worker! bridge chat))) (keys (:chats config)))]
     (runs/catch-up! runs-ctx (System/currentTimeMillis))
     (log "Dots gateway on" (phone-url (cond-> listen phone-port (assoc :port phone-port)))
          "agent MCP on" (str "http://127.0.0.1:" agent-mcp-port "/mcp"))
     (assoc bridge :stop-servers [stop-phone stop-agent] :workers workers
            :phone-port phone-port :agent-mcp-port agent-mcp-port))))

(defn stop!
  "Stop `bridge`: close the servers and the T3 connection, finish the workers, revoke its T3 sessions."
  [{:keys [running stop-servers workers t3 store pusher runs]}]
  (reset! running false)
  (doseq [stop stop-servers] (stop :timeout 1000))
  (titles/stop! (:titles runs))
  (runs/stop-reader! (:reader runs))
  (t3/close! t3)
  (doseq [worker workers] (deref worker 10000 nil))
  (some-> pusher push/stop!)
  (store/close! store))

(def ^:private pair-usage
  "Usage: t3-dots-bridge pair [CONFIG.edn] [--url wss://host:port/dots/ws]")

(defn pair
  "The pairing string for the config at `path` and its QR code, as `pair` prints them.
  The gateway URL is `url`, else the config's `:public-url`. Throw ex-info when neither is set."
  [path url]
  (let [config (read-config path)
        url (or url (:public-url config)
                (throw (ex-info (str "No gateway URL: pass --url wss://host:port/dots/ws or set :public-url in "
                                     path "\n" pair-usage)
                                {})))
        _ (when-not (gateway-url? url)
            (throw (ex-info (str "The gateway URL must be wss:// or ws:// with a host, like wss://host:port/dots/ws, not: " url) {})))
        text (pairing-string url (read-token config))]
    (str text "\n\n" (qr/render (qr/encode text)))))

(defn- pair-main [args]
  (try
    (let [{:keys [args opts]} (cli/parse-args args {:spec {:url {}} :restrict [:url]})
          path (or (first args) (System/getenv "T3_DOTS_BRIDGE_CONFIG") (default-config-path))]
      (when (next args) (throw (ex-info pair-usage {})))
      (println (pair path (some-> (:url opts) str))))
    (catch clojure.lang.ExceptionInfo e
      (binding [*out* *err*] (println (str "t3-dots-bridge pair: " (ex-message e))))
      (System/exit 2))))

(defn -main
  "Run the bridge with the config file named by the first argument, `T3_DOTS_BRIDGE_CONFIG`, or
  [[default-config-path]]. With `pair` first, print the phone's pairing string and QR code instead;
  see [[pair]]. With `mcp` first, serve the agent tools over stdio; see [[mcp-stdio/-main]]."
  [& args]
  (case (first args)
    "pair" (pair-main (rest args))
    "mcp" (mcp-stdio/-main (rest args))
    (let [path (or (first args) (System/getenv "T3_DOTS_BRIDGE_CONFIG") (default-config-path))
          bridge (start! (read-config path))]
      (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable #(stop! bridge)))
      @(promise))))
