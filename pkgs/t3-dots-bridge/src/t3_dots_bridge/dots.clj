(ns t3-dots-bridge.dots
  "The Dots app's WebSocket gateway protocol (docs/protocole-gateway.md in the
  Dots fork).

  [[parse]] turns an app frame into a command map with kebab-case keys.
  The event constructors build the conversation events the store keeps, which
  the app also reads as frames. The other functions render reply frames.
  This namespace knows nothing about T3."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [org.httpkit.server :as http])
  (:import [java.util Base64]))

(def main-chat "owner")
(def initial-page 120)
(def replay-limit 600)
(def max-page 200)
(def max-file-bytes
  "The largest file the agent may send the phone, which gets it whole in one frame."
  (* 20 1024 1024))
(def max-text-length 100000)
(def upload-id-pattern #"[A-Za-z0-9_-]{1,128}")
(def max-replies
  "The most suggested replies a message carries."
  4)
(def max-reply-length
  "The most characters of a suggested reply, which fits one row of the phone."
  40)
(def max-usage-window-ms
  "The longest usage window the app may ask for: 40 days."
  (* 40 24 3600 1000))
(def max-cron-prompt
  "The most characters of a scheduled task's prompt the phone gets."
  2000)
(def ^:private cron-actions #{"run" "pause" "resume" "delete"})

(defn now-ms [] (System/currentTimeMillis))
(defn new-id [] (str (random-uuid)))

(defn- chat-of [frame]
  (let [chat (:chat frame)]
    (if (and (string? chat) (seq chat)) chat main-chat)))

(defn- foreground
  "Whether `frame` says the app is in the foreground."
  [frame]
  (true? (:foreground frame)))

(defn- loopback?
  "Whether `host` names the loopback interface, without a DNS lookup."
  [host]
  (boolean (or (#{"localhost" "[::1]"} host) (re-matches #"127\.\d{1,3}\.\d{1,3}\.\d{1,3}" host))))

(defn- push-endpoint
  "`s` when it is a push endpoint the bridge may POST to: an https URL, or an
  http URL on a loopback host, where only a local test push server can be."
  [s]
  (when (and (string? s) (<= (count s) 2048))
    (try
      (let [uri (java.net.URI. s)
            host (.getHost uri)]
        (when (and (not (str/blank? host))
                   (or (= "https" (.getScheme uri))
                       (and (= "http" (.getScheme uri)) (loopback? host))))
          s))
      (catch Exception _ nil))))

(defn- named-upload
  "The upload id a file or voice `frame` names, or nil when it names none or a broken one."
  [frame]
  (let [id (:upload_id frame)]
    (when (and (string? id) (re-matches upload-id-pattern id)) id)))

(defn- viewport
  "The phone's viewport a hello frame reports, or nil when it reports none or a broken one."
  [v]
  (when (map? v)
    (let [{:keys [width height density appearance]} v]
      (when (and (every? #(and (number? %) (pos? %)) [width height density]) (#{"light" "dark"} appearance))
        {:width width :height height :density density :appearance appearance}))))

(def ^:private batch-types
  "The frames a `batch` may carry: the ones the app queues while offline."
  #{"message" "file" "voice" "clarify"})

(def ^:private subject-id
  "By frame type, the key of the id a phone frame names its subject by."
  {"clarify" :clarify_id "file" :upload_id "voice" :upload_id
   "push_register" :endpoint "push_unregister" :endpoint "cron_action" :id
   "run_get" :run "run_watch" :run "approval" :approval_id "approval_get" :approval_id})

(defn- frame-ids
  "The ids of `frame` an error answering it carries: its `client_id` and its
  [[subject-id]], those it has."
  [frame]
  (let [k (subject-id (:type frame))
        v (get frame k)]
    (cond-> {}
      (some? (:client_id frame)) (assoc :client_id (str (:client_id frame)))
      (string? v) (assoc k v))))

(defn- command
  "Return the command map of the decoded app `frame`, with the `:frame-ids`
  an error answering it carries."
  [frame]
  (let [client-id (some-> (:client_id frame) str)]
    (if-not (map? frame)
      {:type :invalid :code "bad_json" :frame-ids {}}
      (assoc
       (case (:type frame)
         "hello" {:type :hello :last-seq (if (number? (:last_seq frame)) (long (:last_seq frame)) 0)
                  :viewport (viewport (:viewport frame)) :foreground (foreground frame)}
         "presence" {:type :presence :foreground (foreground frame)}
         "push_register" (let [{:keys [p256dh auth]} frame]
                           (if-let [endpoint (and (string? p256dh) (string? auth) (push-endpoint (:endpoint frame)))]
                             {:type :push-register :subscription {:endpoint endpoint :p256dh p256dh :auth auth}}
                             {:type :invalid :code "invalid_push"}))
         "push_unregister" (if (string? (:endpoint frame))
                             {:type :push-unregister :endpoint (:endpoint frame)}
                             {:type :invalid :code "invalid_push"})
         "history_page" {:type :history-page :chat (chat-of frame)
                         :before-seq (let [n (:before_seq frame)] (when (and (number? n) (pos? n)) (long n)))
                         :limit (let [n (:limit frame)] (if (number? n) (max 1 (min max-page (long n))) 80))}
         "message" (let [text (str/trim (str (:text frame)))]
                     (if (or (nil? client-id) (str/blank? text) (> (count text) max-text-length))
                       {:type :invalid :code "bad_message"}
                       {:type :message :chat (chat-of frame) :client-id client-id :text text}))
         "voice" (if-let [upload-id (and client-id (named-upload frame))]
                   {:type :voice :chat (chat-of frame) :client-id client-id :upload-id upload-id
                    :mime (or (:mime frame) "audio/mp4")
                    :duration-ms (if (number? (:duration_ms frame)) (long (:duration_ms frame)) 0)
                    :waveform (vec (take 64 (filter number? (:waveform frame))))}
                   {:type :invalid :code "bad_voice"})
         "file" (if-let [upload-id (and client-id (named-upload frame))]
                  {:type :file :chat (chat-of frame) :client-id client-id :upload-id upload-id
                   :name (let [n (last (str/split (str (:name frame)) #"[/\\]"))]
                           (if (str/blank? n) "file" (subs n 0 (min 120 (count n)))))
                   :mime (or (:mime frame) "application/octet-stream")
                   :caption (str/trim (str (:caption frame)))}
                  {:type :invalid :code "bad_file"})
         "audio_get" {:type :blob-get :reply "audio" :id (str (:id frame))}
         "file_get" {:type :blob-get :reply "file_data" :id (str (:id frame))}
         "reaction" {:type :reaction :message-id (str (:message_id frame))
                     :emoji (let [e (:emoji frame)] (when (and (string? e) (seq e)) e))}
         "clarify" (let [response (str (:response frame))
                         responses (:responses frame)]
                     (if client-id
                       {:type :clarify :client-id client-id :clarify-id (str (:clarify_id frame)) :response response
                        :responses (if (and (sequential? responses) (seq responses) (every? string? responses))
                                     (vec responses)
                                     [response])}
                       {:type :invalid :code "bad_clarify"}))
         "stop" {:type :stop :chat (chat-of frame)}
         "activity_get" {:type :activity-get}
         "runs_get" (let [{:keys [before limit]} frame]
                      (if (and (or (nil? before) (string? before)) (or (nil? limit) (number? limit)))
                        {:type :runs-get :before before :limit (some-> limit long)}
                        {:type :invalid :code "bad_runs"}))
         "run_get" (let [{:keys [run group before]} frame]
                     (if (and (string? run) (or (nil? group) (string? group)) (or (nil? before) (string? before)))
                       {:type :run-get :run run :group group :before before}
                       {:type :invalid :code "bad_run"}))
         "run_watch" (let [{:keys [run]} frame]
                       (if (or (nil? run) (string? run))
                         {:type :run-watch :run run}
                         {:type :invalid :code "bad_run"}))
         "usage_get" (let [{:keys [from to]} frame]
                       (if (and (number? from) (number? to) (<= from to))
                         {:type :usage-get :from (max (long from) (- (long to) max-usage-window-ms)) :to (long to)}
                         {:type :invalid :code "bad_usage"}))
         "approvals_get" (let [{:keys [before]} frame]
                           (if (or (nil? before) (string? before))
                             {:type :approvals-get :before before}
                             {:type :invalid :code "bad_cursor"}))
         "approval_get" (let [{:keys [approval_id]} frame]
                          (if (string? approval_id)
                            {:type :approval-get :approval-id approval_id}
                            {:type :invalid :code "bad_approval"}))
         "approval" (let [{:keys [approval_id choice scope_id]} frame]
                      (if (and (string? approval_id) (#{"once" "session" "always" "deny"} choice) (string? scope_id))
                        {:type :approval :approval-id approval_id :choice choice :scope-id scope_id}
                        {:type :invalid :code "bad_approval"}))
         "cron_action" (let [{:keys [id action]} frame]
                         (if (and (string? id) (seq id) (cron-actions action))
                           {:type :cron-action :id id :action (keyword action)}
                           {:type :invalid :code "bad_cron"}))
         "batch" (let [items (:items frame)]
                   (if (sequential? items)
                     {:type :batch
                      :items (mapv #(if (and (map? %) (batch-types (:type %)))
                                      (command %)
                                      {:type :invalid :code "bad_batch_item" :frame-ids (if (map? %) (frame-ids %) {})})
                                   items)}
                     {:type :invalid :code "bad_batch"}))
         {:type :unsupported :frame-type (:type frame)})
       :frame-ids (frame-ids frame)))))

(defn parse
  "Parse the raw text of an app frame. Return a command map with `:type`.

  Frames the bridge does not serve return `{:type :unsupported}`; broken
  frames return `{:type :invalid :code ...}`. A `batch` returns
  `{:type :batch :items [...]}`, a command per item."
  [raw]
  (command (try (json/parse-string raw true) (catch Exception _ nil))))

(defn render
  "Encode `frame` as JSON text."
  [frame]
  (json/generate-string frame))

(defn user-message
  "Return a text message event the phone user wrote."
  [chat text]
  {:type "message" :id (new-id) :chat chat :role "user" :text text :ts (now-ms) :final true})

(defn agent-message
  "Return a text message event from the agent, answering the user message `turn` (or nil)."
  [chat text turn]
  {:type "message" :id (new-id) :chat chat :role "agent" :turn turn :text text :ts (now-ms) :final true})

(defn voice-message
  "Return a voice note event from `role`, kept as blob `blob-name`, the bytes of upload `upload-id` if any."
  [{:keys [id chat role turn mime duration-ms waveform blob-name upload-id]}]
  (cond-> {:type "message" :id id :chat chat :role role :turn turn :kind "voice" :text "" :ts (now-ms) :final true
           :audio blob-name :mime mime :duration_ms (or duration-ms 0) :waveform (or waveform [])}
    upload-id (assoc :upload_id upload-id)))

(defn file-message
  "Return a file event from `role`, kept as blob `blob-name`, the bytes of upload `upload-id` if any."
  [{:keys [id chat role turn name mime size caption blob-name upload-id]}]
  (cond-> {:type "message" :id id :chat chat :role role :turn turn :kind "file" :text (or caption "") :ts (now-ms) :final true
           :file blob-name :name name :mime mime :size size}
    upload-id (assoc :upload_id upload-id)))

(defn html-message
  "Return a rendered HTML event from the agent: revision `rev` of the page
  titled `title`, kept as blob `blob-name` of `size` bytes."
  [{:keys [id chat title blob-name size rev]}]
  {:type "message" :id id :chat chat :role "agent" :kind "html" :title title :ts (now-ms) :final true
   :html blob-name :mime "text/html" :size size :rev rev})

(defn clarify
  "Return a question card event with `choices` (strings; empty asks for a typed answer), of which
  the user may tap several when `multi-select?`."
  [chat question choices multi-select?]
  (let [id (new-id)]
    (cond-> {:type "clarify" :id id :clarify_id id :chat chat :ts (now-ms) :question question :choices (vec choices)}
      multi-select? (assoc :multi_select true))))

(defn closed-clarify
  "Return question card `event` closed. The app has no closed card, and puts
  this agent message, which has the card's id, in the card's place."
  [{:keys [id chat ts question]}]
  {:type "message" :id id :chat chat :role "agent" :text (str question "\n\n(This question is closed.)")
   :ts ts :final true})

(defn blob-name
  "Return the blob name a voice, file or rendered HTML event points at, or nil."
  [event]
  (or (:audio event) (:file event) (:html event)))

(defn welcome
  "Return the `welcome` frame for an app that last saw `last-seq`.

  `events-since` returns the events added or changed after a seq, or nil when
  too many exist;
  `newest-page` returns `[events has-more]` for the main chat."
  [{:keys [agent-name agent-id seq activities vapid]} last-seq events-since newest-page]
  (let [replay (when (pos? last-seq) (events-since last-seq replay-limit))
        [history has-more] (if replay [replay false] (newest-page initial-page))]
    (cond-> {:type "welcome" :agent agent-name :agent_id agent-id :seq seq
             :activities activities :speakers {}
             :history history :reset (nil? replay) :has_more has-more :dots []}
      vapid (assoc :push {:vapid vapid}))))

(def ^:private preview-length 240)
(def max-push-bytes 1024)

(defn- code-points [^String s] (.codePointCount s 0 (count s)))

(defn- cut
  "`s` cut to `n` code points, with a trailing ellipsis when cut."
  [^String s n]
  (if (<= (code-points s) n) s (str (subs s 0 (.offsetByCodePoints s 0 (int n))) "\u2026")))

(defn push-summary
  "What a push says about stored `event`, `{:kind :id :seq :body}`, when it is
  push-worthy: an agent message, bridge notices included, a question card, or a
  request for the user's approval. Else nil."
  [{:keys [type role id seq kind text name title question]}]
  (let [summary (fn [kind body] {:kind kind :id id :seq seq :body (cut (str body) preview-length)})]
    (cond
      (= "clarify" type) (summary "clarify" question)
      (= "approval" type) (summary "approval" title)
      (and (= "message" type) (= "agent" role))
      (summary "message" (cond (not (str/blank? text)) text
                               (= "voice" kind) "Voice note"
                               (= "html" kind) title
                               :else name)))))

(defn reaction-summary
  "What a push says about the agent's `emoji` on phone message `message`, stored as change `seq`."
  [message emoji seq]
  {:kind "reaction" :id (:id message) :seq seq
   :body (cut (str "Reacted " emoji " to: " (:text message)) preview-length)})

(defn push-payload
  "The plaintext JSON of the push for `chat`, from its pending record: the
  newest event and how many the phone has not seen. At most [[max-push-bytes]]
  bytes of UTF-8; the body is shortened until it fits."
  [{:keys [agent-id agent-name]} chat {:keys [latest] unseen :count}]
  (let [render #(render {:v 1 :agent agent-id :kind (:kind latest) :id (:id latest) :chat chat
                         :title (if (= main-chat chat) "" chat) :name agent-name
                         :seq (:seq latest) :count unseen :body %})]
    (loop [body (cut (str (:body latest)) preview-length)]
      (let [json (render body)
            n (code-points body)]
        (if (or (<= (alength (.getBytes ^String json "UTF-8")) max-push-bytes) (zero? n))
          json
          (recur (if (= 1 n) "" (cut body (- n 2)))))))))

(defn history-page [chat before-seq [events has-more]]
  {:type "history_page" :chat chat :before_seq before-seq :events events :has_more has-more})

(defn ack
  "Return the ack of the app's `client-id`: the event it became, or for a tap
  the card's `:id` and `:chat`."
  [client-id {:keys [id seq ts chat]}]
  (cond-> {:type "ack" :client_id client-id :id id :chat chat}
    seq (assoc :seq seq :ts ts)))

(defn receipt
  "Return the receipt frame saying phone message `id` reached `delivery`, `\"delivered\"` or `\"read\"`."
  [delivery id]
  {:type delivery :id id})

(defn activity
  "Return the `activity` frame of `chat`: its `state`, the `label` of the tool call in progress (or nil)
  and what it `needs` from the user, `approval`, `answer` or nil."
  [chat {:keys [state label needs]}]
  {:type "activity" :chat chat :state state :label label :needs needs})

(defn- cron
  "Return the phone's view of scheduled task `task`, a task record of [[t3-dots-bridge.t3/watch-tasks!]]
  that runs in a thread with `settings`, its current `{:model :runtime-mode}`."
  [{:keys [model runtime-mode]} {:keys [id title prompt kind schedule state enabled? next-run-at last-run-at
                                        last-status last-error run-count thread-mode]}]
  {:id id :title title :prompt (cut prompt max-cron-prompt) :kind kind :schedule schedule :state state
   :enabled enabled? :next_run_at next-run-at :last_run_at last-run-at :last_status last-status
   :last_error last-error :run_count run-count
   :runs_as {:model model :runtime_mode runtime-mode :thread_mode thread-mode}})

(defn activity-snapshot
  "Return the Activity screen's `activity_snapshot` of the main chat in
  `activity` (see [[activity]]), busy with the turn of phone event `turn` (or nil),
  with its scheduled tasks `tasks`, which run with its thread's current `settings`
  (see [[cron]]). The bridge serves no browser."
  [{:keys [state label needs]} turn tasks settings]
  {:type "activity_snapshot" :crons (mapv (partial cron settings) tasks) :turn turn :state state :label label :needs needs
   :browser nil})

(defn reaction [message-id emoji] {:type "reaction" :message_id message-id :emoji emoji})

(defn blob-reply
  "Return the `audio` or `file_data` reply for `event` with `bytes`, or a not-found reply.
  A rendered HTML reply carries the `rev` of `event`, the revision its bytes are."
  [reply id event bytes]
  (if bytes
    (cond-> {:type reply :id id :mime (or (:mime event) "application/octet-stream") :name (or (:name event) "file")
             :data (.encodeToString (Base64/getEncoder) ^bytes bytes)}
      (:rev event) (assoc :rev (:rev event)))
    {:type reply :id id :error "not_found"}))

(defn error
  "Return an `error` frame with code `code`, carrying the `frame-ids` of the
  phone frame it answers."
  ([code] (error code {}))
  ([code frame-ids] (merge {:type "error" :code code} frame-ids))
  ([code frame-ids message] (assoc (error code frame-ids) :message message)))

(defn- json-response [status body]
  {:status status :headers {"content-type" "application/json"} :body (render body)})

(defn- upload-response
  "Answer a request for upload `id`: HEAD reports it, PUT stores the body with `put-upload!`."
  [{:keys [request-method body]} id upload put-upload!]
  (cond
    (not (re-matches upload-id-pattern id)) (json-response 400 {:error "bad_upload_id"})
    (= :head request-method) (if-let [{:keys [size sha256]} (upload id)]
                               {:status 200 :headers {"x-dots-upload-size" (str size) "x-dots-upload-sha256" sha256}}
                               {:status 404})
    (not= :put request-method) {:status 405 :headers {"allow" "PUT, HEAD"}}
    (nil? body) (json-response 400 {:error "empty_upload"})
    :else (let [[outcome {:keys [size sha256]}] (put-upload! id body)]
            (case outcome
              :conflict (json-response 409 {:error "upload_conflict" :upload_id id})
              (json-response (if (= :created outcome) 201 200) {:upload_id id :size size :sha256 sha256})))))

(defn handler
  "Return a Ring handler serving the app's WebSocket at `/dots/ws` and its uploads at `/dots/uploads/<id>`.

  Reject a request without `Authorization: Bearer <token>` with HTTP 401.
  Call `on-close` with the channel, and `on-frame` with the channel and the
  parsed command of each text frame. `upload` returns an upload by id, and
  `put-upload!` stores one from an input stream, returning
  `[outcome upload]`, outcome `:created`, `:same` or `:conflict`."
  [{:keys [token on-close on-frame upload put-upload!]}]
  (let [expected (str "Bearer " token)]
    (fn [{:keys [uri] :as request}]
      (let [upload-id (second (re-matches #"/dots/uploads/([^/]*)" uri))]
        (cond
          (not (or (= "/dots/ws" uri) upload-id)) {:status 404 :body "not found"}
          (not (java.security.MessageDigest/isEqual
                (.getBytes expected "UTF-8")
                (.getBytes (str/trim (str (get-in request [:headers "authorization"]))) "UTF-8")))
          {:status 401 :body "unauthorized"}
          upload-id (upload-response request upload-id upload put-upload!)
          (not (:websocket? request)) {:status 426 :body "websocket upgrade required"}
          :else (http/as-channel request
                                 {:on-close (fn [ch _] (on-close ch))
                                  :on-receive (fn [ch raw] (on-frame ch (parse raw)))}))))))

(defn send!
  "Send `frame` to the app on channel `ch`."
  [ch frame]
  (http/send! ch (render frame)))
