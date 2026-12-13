(ns t3-dots-bridge.t3
  "Everything the bridge knows about T3 Code.

  The bridge reaches T3 through its MCP endpoint (Streamable HTTP, `POST /mcp`)
  with a bearer it mints itself with the `t3` CLI. It mints one at the first
  call and again when T3 answers 401. Results come back as plain maps with
  kebab-case keys; callers never see T3's wire shapes."
  (:require [babashka.http-client :as http]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def protocol-version "2025-06-18")

(def image-mime-types #{"image/gif" "image/jpeg" "image/png" "image/webp"})
(def max-image-bytes (* 10 1024 1024))
(def max-file-bytes (* 50 1024 1024))

(defn client
  "Return a T3 client for `url`, the T3 base URL, minting tokens with the `bin` CLI.

  `ttl` is the token lifetime in `t3` syntax, such as `\"24h\"`; `label` names
  the minted sessions in `t3 auth session list`."
  [{:keys [url bin ttl label]}]
  {:url (str/replace url #"/+$" "")
   :bin bin
   :ttl (or ttl "24h")
   :label (or label "t3-dots-bridge")
   :state (atom {:token nil :session-id nil :mcp-session nil :sessions []})
   :ids (atom 0)})

(defn- mint! [{:keys [bin ttl label state]}]
  (let [{:keys [out]} (process/shell {:out :string :err :string}
                                     bin "auth" "session" "issue"
                                     "--subject" "mcp-client"
                                     "--scope" "orchestration:read" "--scope" "orchestration:operate"
                                     "--ttl" ttl "--label" label "--json")
        {:keys [token sessionId]} (json/parse-string out true)]
    (when (str/blank? token)
      (throw (ex-info "t3 auth session issue printed no token" {})))
    (swap! state #(-> % (assoc :token token :session-id sessionId :mcp-session nil)
                      (update :sessions conj sessionId)))))

(defn close!
  "Revoke every T3 session this client minted. Failures are ignored."
  [{:keys [bin state]}]
  (doseq [id (:sessions @state) :when id]
    ;; No shutdown hook: this runs inside the bridge's own shutdown hook.
    (try (process/shell {:out :string :err :string :continue true :shutdown nil} bin "auth" "session" "revoke" id)
         (catch Exception _ nil)))
  (swap! state assoc :sessions [] :token nil :mcp-session nil))

(defn- rpc-message
  "Return the JSON-RPC message with `id` from an MCP response, plain JSON or SSE."
  [{:keys [headers body]} id]
  (if (str/includes? (str (get headers "content-type")) "text/event-stream")
    (->> (str/split-lines body)
         (keep #(when (str/starts-with? % "data:") (json/parse-string (subs % 5) true)))
         (filter #(= id (:id %)))
         last)
    (json/parse-string body true)))

(defn- post [{:keys [url state]} message]
  (let [{:keys [token mcp-session]} @state]
    (http/post (str url "/mcp")
               {:headers (cond-> {"authorization" (str "Bearer " token)
                                  "content-type" "application/json"
                                  "accept" "application/json, text/event-stream"}
                           mcp-session (assoc "mcp-session-id" mcp-session
                                              "mcp-protocol-version" protocol-version))
                :body (json/generate-string message)
                :timeout 60000
                :throw false})))

(defn- initialize!
  "Open an MCP session. Return the HTTP status of the initialize request."
  [{:keys [state ids] :as c}]
  (let [response (post c {:jsonrpc "2.0" :id (swap! ids inc) :method "initialize"
                          :params {:protocolVersion protocol-version :capabilities {}
                                   :clientInfo {:name "t3-dots-bridge" :version "0.1.0"}}})]
    (when (= 200 (:status response))
      (swap! state assoc :mcp-session (get-in response [:headers "mcp-session-id"]))
      (post c {:jsonrpc "2.0" :method "notifications/initialized"}))
    (:status response)))

(defn- attempt
  "Take one step toward calling `tool`. Return `::retry` after fixing the
  token or the MCP session, else the JSON-RPC response message."
  [{:keys [state ids] :as c} tool args]
  (let [{:keys [token mcp-session]} @state]
    (cond
      (nil? token) (do (mint! c) ::retry)
      (nil? mcp-session) (let [status (initialize! c)]
                           (case status
                             200 ::retry
                             401 (do (mint! c) ::retry)
                             (throw (ex-info (str "T3 initialize failed with HTTP " status) {:status status}))))
      :else (let [id (swap! ids inc)
                  response (post c {:jsonrpc "2.0" :id id :method "tools/call"
                                    :params {:name tool :arguments args}})]
              (case (:status response)
                200 (rpc-message response id)
                401 (do (mint! c) ::retry)
                404 (do (swap! state assoc :mcp-session nil) ::retry)
                (throw (ex-info (str tool " failed with HTTP " (:status response))
                                {:status (:status response)})))))))

(defn call!
  "Call T3 MCP tool `tool` with `args`. Return its structured result as a map.

  Mint a new token on HTTP 401 and open a new MCP session on HTTP 404, then
  retry. Throw ex-info when T3 reports an error."
  [c tool args]
  (let [{:keys [result error]} (loop [tries 0]
                                 (let [message (attempt c tool args)]
                                   (cond
                                     (not= ::retry message) message
                                     (< tries 4) (recur (inc tries))
                                     :else (throw (ex-info (str tool ": T3 keeps refusing the bridge's token") {})))))]
    (cond
      error (throw (ex-info (str tool ": " (:message error)) {:error error}))
      (:isError result) (throw (ex-info (str tool ": " (str/join " " (keep :text (:content result)))) {:result result}))
      (:structuredContent result) (:structuredContent result)
      :else (some-> (first (keep :text (:content result))) (json/parse-string true)))))

(defn send-text!
  "Send `text` to thread `thread-id` as a new user message. Return `{:message-id}`.

  `request-id` makes the send idempotent: T3 treats a repeated id as the same send."
  [c thread-id text request-id]
  (let [{:keys [messageId]} (call! c "t3_thread_send" {:threadId thread-id :message text :mode "auto"
                                                       :clientRequestId request-id})]
    {:message-id messageId}))

(defn- upload! [c {:keys [name mime bytes]}]
  (let [size (alength ^bytes bytes)
        kind (if (and (image-mime-types mime) (<= size max-image-bytes)) "image" "file")
        _ (when (> size max-file-bytes)
            (throw (ex-info (str name " is larger than T3 accepts") {})))
        {:keys [attachmentId uploadUrl relativeUrl]}
        (call! c "t3_attachment_prepare_upload" {:upload {:type kind :name name :mimeType mime :sizeBytes size}})
        response (http/post (or uploadUrl (str (:url c) relativeUrl))
                            {:headers {"content-type" mime} :body bytes :timeout 60000 :throw false})]
    (when-not (<= 200 (:status response) 299)
      (throw (ex-info (str "Upload of " name " failed with HTTP " (:status response)) {})))
    {:type kind :id attachmentId :name name :mimeType mime :sizeBytes size}))

(defn send-files!
  "Upload `files` (maps of `:name`, `:mime` and `:bytes`) and send them to thread
  `thread-id` as one user message with `caption`. Return `{:message-id}`."
  [c thread-id caption files]
  (let [attachments (mapv #(upload! c %) files)
        {:keys [messageId]} (call! c "t3_thread_send_attachments"
                                   (cond-> {:threadId thread-id :attachments attachments}
                                     (not (str/blank? caption)) (assoc :message caption)))]
    {:message-id messageId}))

(def ^:private open-item-statuses #{"idle" "pending" "running" "waiting"})
(def ^:private item-roles {"user_message" :user "assistant_message" :agent})

(defn- full-text [c thread-id {:keys [itemId text textTruncated nextTextOffset]}]
  (loop [text (or text "") truncated? textTruncated offset nextTextOffset]
    (if-not (and truncated? offset)
      text
      (let [{[item] :items} (call! c "t3_thread_read" {:threadId thread-id :itemId itemId :textOffset offset
                                                        :maxCharsPerItem 20000})]
        (recur (str text (:text item)) (:textTruncated item) (:nextTextOffset item))))))

(defn read-after
  "Read thread `thread-id` messages after item position `position` (-1 for the start).

  Return a map:

  | Key | Meaning |
  |-----|---------|
  | `:messages` | Messages oldest first: `:item-id`, `:message-id`, `:run-id`, `:role` (`:user` or `:agent`), `:text`, `:position`, `:open?` (still being written). |
  | `:next-position` | Position of the last item read, or nil. |
  | `:more?` | More items follow. |
  | `:running?` | A run is active. |
  | `:questions?` | The thread has pending user questions. |"
  [c thread-id position]
  (let [{:keys [thread items nextPosition hasMore]}
        (call! c "t3_thread_read" {:threadId thread-id :view "messages" :afterPosition position
                                   :limit 100 :maxCharsPerItem 20000})]
    {:messages (vec (for [item items
                          :let [role (item-roles (:type item))]
                          :when role]
                      {:item-id (:itemId item)
                       :message-id (:messageId item)
                       :run-id (:runId item)
                       :role role
                       :position (:position item)
                       :open? (contains? open-item-statuses (:status item))
                       :text (full-text c thread-id item)}))
     :next-position nextPosition
     :more? (boolean hasMore)
     :running? (some? (:activeRunId thread))
     :questions? (pos? (or (:pendingRequestCount thread) 0))}))

(defn pending-questions
  "Return the pending user questions of thread `thread-id`, grouped by request.

  Each request is `{:request-id :questions}`; each question has `:id`,
  `:question`, `:options` (`:label`, `:value`), `:multi-select?` and `:required?`."
  [c thread-id]
  (vec (for [request-id (:requestIds (call! c "t3_pending_request" {:action "list" :threadId thread-id}))
             :let [{:keys [questions]} (call! c "t3_pending_request" {:action "read" :threadId thread-id
                                                                      :requestId request-id})]]
         {:request-id request-id
          :questions (mapv (fn [{:keys [id header question options multiSelect required]}]
                             {:id id
                              :question (if (str/blank? header) question (str header ": " question))
                              :options (mapv #(select-keys % [:label :value]) options)
                              :multi-select? (boolean multiSelect)
                              :required? (not= false required)})
                           questions)})))

(defn answer!
  "Answer request `request-id` of thread `thread-id` with `answers`, a map of question id to answer."
  [c thread-id request-id answers]
  (call! c "t3_pending_request" {:action "respond" :threadId thread-id :requestId request-id :answers answers}))

(defn interrupt!
  "Stop the running turn of thread `thread-id`, if any."
  [c thread-id]
  (call! c "t3_thread_interrupt" {:threadId thread-id :reason "Stopped from the phone"}))
