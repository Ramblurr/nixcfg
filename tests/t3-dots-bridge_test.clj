#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns t3-dots-bridge.bridge-test
  "The bridge as the phone and a T3 agent see it: a real WebSocket client on
  one side, a fake T3 MCP server and a fake `t3` CLI on the other."
  (:require [babashka.fs :as fs]
            [babashka.http-client :as http-client]
            [babashka.http-client.websocket :as ws]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing use-fixtures]]
            [org.httpkit.server :as http]
            [t3-dots-bridge.core :as bridge])
  (:import [java.net ServerSocket]
           [java.util Base64]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(defn- free-port []
  (with-open [socket (ServerSocket. 0)] (.getLocalPort socket)))

(defn- b64 [^bytes bs] (.encodeToString (Base64/getEncoder) bs))
(defn- unb64 [s] (.decode (Base64/getDecoder) (str s)))

;; Fake T3: one thread, an MCP endpoint, upload URLs, and a fake CLI.

(def thread-id "mcp:test-thread")

(defn- fake-t3-state []
  (atom {:items [] :running false :requests {} :uploads {} :sends [] :attachment-sends []
         :answers [] :interrupts 0 :rejected #{} :tokens-seen #{}}))

(defn- add-item! [state item]
  (swap! state (fn [s] (update s :items conj (assoc item :position (* 2 (count (:items s))))))))

(defn agent-says! [state text]
  (add-item! state {:itemId (str "item-" (random-uuid)) :messageId (str "msg-" (random-uuid)) :runId "run-x"
                    :type "assistant_message" :status "completed" :text text}))

(defn user-types-in-t3! [state text]
  (add-item! state {:itemId (str "item-" (random-uuid)) :messageId (str "msg-" (random-uuid)) :runId (str "run-" (random-uuid))
                    :type "user_message" :status "completed" :text text}))

(defn- tool-result [value]
  {:content [{:type "text" :text (json/generate-string value)}] :structuredContent value})

(defn- call-tool [state tool args]
  (case tool
    "t3_thread_send"
    (let [message-id (str "message:mcp:client:thread-send:" (:clientRequestId args))
          run-id (str "run-" (random-uuid))]
      (when-not (some #(= message-id (:messageId %)) (:items @state))
        (swap! state update :sends conj (:message args))
        (add-item! state {:itemId (str "item-" (random-uuid)) :messageId message-id :runId run-id
                          :type "user_message" :status "completed" :text (:message args)})
        (add-item! state {:itemId (str "item-" (random-uuid)) :messageId (str "msg-" (random-uuid)) :runId run-id
                          :type "assistant_message" :status "completed" :text (str "echo: " (:message args))}))
      (tool-result {:threadId thread-id :messageId message-id :runId run-id :status "running"}))

    "t3_attachment_prepare_upload"
    (let [id (str "pending-" (random-uuid))]
      (swap! state assoc-in [:uploads id] {:upload (:upload args)})
      (tool-result {:attachmentId id :relativeUrl (str "/api/attachments/upload/" id) :expiresAt 0}))

    "t3_thread_send_attachments"
    (let [message-id (str "cmd-" (random-uuid))
          files (mapv (fn [{:keys [id] :as a}] (assoc a :bytes (get-in @state [:uploads id :bytes]))) (:attachments args))]
      (swap! state update :attachment-sends conj {:message (:message args) :files files})
      (add-item! state {:itemId (str "item-" (random-uuid)) :messageId message-id :runId "run-a"
                        :type "user_message" :status "completed" :text (or (:message args) "")})
      (agent-says! state (str "got " (count files) " attachment(s)"))
      (tool-result {:threadId thread-id :messageId message-id :runId "run-a" :status "running"}))

    "t3_thread_read"
    (let [{:keys [items running requests]} @state
          after (filterv #(> (:position %) (:afterPosition args -1)) items)
          page (vec (take (:limit args 100) after))]
      (tool-result {:thread {:threadId thread-id :activeRunId (when running "run-live")
                             :pendingRequestCount (count requests)}
                    :items (mapv #(assoc % :textTruncated false) page)
                    :nextPosition (:position (peek page))
                    :hasMore (< (count page) (count after))}))

    "t3_pending_request"
    (case (:action args)
      "list" (tool-result {:requestIds (vec (keys (:requests @state)))})
      "read" (tool-result {:requestId (:requestId args) :questions (get-in @state [:requests (:requestId args)])})
      "respond" (if (contains? (:requests @state) (:requestId args))
                  (do (swap! state #(-> % (update :requests dissoc (:requestId args))
                                        (update :answers conj (:answers args))))
                      (tool-result {:sequence 1}))
                  {:isError true :content [{:type "text" :text "No pending request"}]}))

    "t3_thread_interrupt"
    (do (swap! state update :interrupts inc) (tool-result {}))))

(defn- fake-t3-handler [state]
  (fn [{:keys [uri headers body]}]
    (let [token (some-> (get headers "authorization") (str/replace #"^Bearer " ""))]
      (cond
        (str/starts-with? uri "/api/attachments/upload/")
        (let [id (subs uri (count "/api/attachments/upload/"))]
          (swap! state assoc-in [:uploads id :bytes] (.readAllBytes ^java.io.InputStream body))
          {:status 204})

        (or (nil? token) (contains? (:rejected @state) token))
        {:status 401 :body "unauthorized"}

        :else
        (let [{:keys [id method params]} (json/parse-string (slurp body) true)]
          (swap! state update :tokens-seen conj token)
          (case method
            "initialize" {:status 200 :headers {"content-type" "application/json" "mcp-session-id" "session-1"}
                          :body (json/generate-string {:jsonrpc "2.0" :id id :result {:protocolVersion "2025-06-18"}})}
            "notifications/initialized" {:status 202}
            "tools/call" {:status 200 :headers {"content-type" "text/event-stream"}
                          :body (str "event: message\ndata: "
                                     (json/generate-string {:jsonrpc "2.0" :id id
                                                            :result (call-tool state (:name params) (:arguments params))})
                                     "\n\n")}))))))

(defn- fake-cli! [dir]
  (let [path (str (fs/path dir "t3"))
        mints (str (fs/path dir "mints"))]
    (spit path (str "#!/bin/sh\n"
                    "case \"$3\" in\n"
                    "  issue) echo x >> " mints "; n=$(wc -l < " mints " | tr -d ' ');"
                    " printf '{\"sessionId\":\"s%s\",\"token\":\"tok-%s\"}\\n' \"$n\" \"$n\";;\n"
                    "  revoke) echo \"$4\" >> " (fs/path dir "revoked") ";;\n"
                    "esac\n"))
    (fs/set-posix-file-permissions path "rwxr-xr-x")
    path))

;; Fixture: one fake T3 and a bridge, restartable on the same state.

(def ^:dynamic *env* nil)

(defn- bridge-config [{:keys [dir t3-port phone-port agent-port cli]}]
  {:listen {:ip "127.0.0.1" :port phone-port}
   :phone-token-file (str (fs/path dir "phone-token"))
   :state-dir (str (fs/path dir "state"))
   :agent-name "T3 test"
   :agent-mcp {:port agent-port}
   :t3 {:url (str "http://127.0.0.1:" t3-port) :bin cli}
   :poll-ms 50
   :chats {"owner" {:thread-id thread-id}}})

(defn- with-env [f]
  (let [dir (fs/create-temp-dir)
        state (fake-t3-state)
        t3-port (free-port)
        stop-t3 (http/run-server (fake-t3-handler state) {:ip "127.0.0.1" :port t3-port})
        env {:dir dir :state state :t3-port t3-port :phone-port (free-port) :agent-port (free-port)
             :cli (fake-cli! dir)}
        _ (spit (str (fs/path dir "phone-token")) "phone-secret\n")
        running (atom (bridge/start! (bridge-config env)))]
    (try
      (binding [*env* (assoc env :bridge running)]
        (f))
      (finally
        (bridge/stop! @running)
        (stop-t3 :timeout 500)
        (fs/delete-tree dir)))))

(use-fixtures :each with-env)

(defn- restart-bridge! []
  (let [running (:bridge *env*)]
    (bridge/stop! @running)
    (reset! running (bridge/start! (bridge-config *env*)))))

(defn- t3-state [] @(:state *env*))

;; Phone client

(defn- connect!
  ([] (connect! "phone-secret"))
  ([token]
   (let [frames (LinkedBlockingQueue.)
         buffer (StringBuilder.)
         socket (ws/websocket {:uri (str "ws://127.0.0.1:" (:phone-port *env*) "/dots/ws")
                                :headers {"Authorization" (str "Bearer " token)}
                                :on-message (fn [_ data last?]
                                              (.append buffer (str data))
                                              (when last?
                                                (.put frames (json/parse-string (str buffer) true))
                                                (.setLength buffer 0)))})]
     {:socket socket :frames frames})))

(defn- send-frame! [{:keys [socket]} frame]
  @(ws/send! socket (json/generate-string frame)))

(defn- close! [{:keys [socket]}]
  @(ws/close! socket))

(defn- await-frame
  "Return the first frame matching `pred`, dropping the frames before it, or nil after 5 s."
  [{:keys [^LinkedBlockingQueue frames]} pred]
  (let [deadline (+ (System/currentTimeMillis) 5000)]
    (loop []
      (let [frame (.poll frames (max 1 (- deadline (System/currentTimeMillis))) TimeUnit/MILLISECONDS)]
        (cond (nil? frame) nil
              (pred frame) frame
              :else (recur))))))

(defn- drain
  "Return every frame that arrives within `ms`."
  [{:keys [^LinkedBlockingQueue frames]} ms]
  (Thread/sleep ms)
  (let [out (java.util.ArrayList.)] (.drainTo frames out) (vec out)))

(defn- hello! [phone last-seq]
  (send-frame! phone {:type "hello" :last_seq last-seq :foreground true})
  (await-frame phone #(= "welcome" (:type %))))

(defn- typed [type] #(= type (:type %)))
(defn- message-with [text] #(and (= "message" (:type %)) (= text (:text %))))

(defn- agent-mcp-call [tool args]
  (let [response (http-client/post (str "http://127.0.0.1:" (:agent-port *env*) "/mcp")
                                   {:headers {"content-type" "application/json"
                                              "accept" "application/json, text/event-stream"
                                              "mcp-protocol-version" "2025-06-18"}
                                    :body (json/generate-string {:jsonrpc "2.0" :id 1 :method "tools/call"
                                                                 :params {:name tool :arguments args}})})
        data (some #(when (str/starts-with? % "data: ") (subs % 6)) (str/split-lines (:body response)))]
    (:result (json/parse-string data true))))

;; Behaviour

(deftest refuses-phone-without-the-token
  (doseq [headers [{} {"authorization" "Bearer wrong"}]]
    (is (= 401 (:status (http-client/get (str "http://127.0.0.1:" (:phone-port *env*) "/dots/ws")
                                         {:headers headers :throw false}))))))

(deftest phone-message-reaches-t3-and-the-reply-comes-back
  (let [phone (connect!)
        welcome (hello! phone 0)]
    (is (= "T3 test" (:agent welcome)))
    (is (:reset welcome))
    (send-frame! phone {:type "message" :client_id "c1" :text "hello" :chat "owner"})
    (let [ack (await-frame phone (typed "ack"))
          reply (await-frame phone (message-with "echo: hello"))]
      (is (= "c1" (:client_id ack)))
      (is (= "agent" (:role reply)))
      (is (= (:id ack) (:turn reply)) "the reply names the phone message it answers")
      (is (= ["hello"] (:sends (t3-state)))))
    (testing "the phone's own message does not come back as a duplicate"
      (is (not-any? (message-with "hello") (drain phone 300))))
    (testing "a message typed in T3 shows on the phone once"
      (user-types-in-t3! (:state *env*) "typed at the desk")
      (is (= 1 (count (filter (message-with "typed at the desk") (drain phone 500)))))
      (is (= "user" (:role (first (filter (message-with "typed at the desk") (:history (hello! phone 0))))))))
    (close! phone)))

(deftest second-device-sees-messages-from-the-first
  (let [phone (connect!) tablet (connect!)]
    (hello! phone 0)
    (hello! tablet 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "from the phone"})
    (is (= "user" (:role (await-frame tablet (message-with "from the phone")))))
    (close! phone)
    (close! tablet)))

(deftest replays-what-the-phone-missed
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "first"})
    (let [{:keys [seq]} (await-frame phone (message-with "echo: first"))]
      (close! phone)
      (agent-says! (:state *env*) "while you were away")
      (Thread/sleep 300)
      (let [phone (connect!)
            welcome (hello! phone seq)]
        (is (false? (:reset welcome)))
        (is (= ["while you were away"] (map :text (:history welcome))))
        (close! phone)))))

(deftest restart-neither-duplicates-nor-drops
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "before restart"})
    (await-frame phone (message-with "echo: before restart"))
    (close! phone))
  (restart-bridge!)
  (agent-says! (:state *env*) "after restart")
  (Thread/sleep 300)
  (let [phone (connect!)
        texts (map :text (:history (hello! phone 0)))]
    (is (= ["before restart" "echo: before restart" "after restart"] texts))
    (testing "a message the app resends after a lost ack is not sent to T3 twice"
      (send-frame! phone {:type "message" :client_id "c1" :text "before restart"})
      (is (= "c1" (:client_id (await-frame phone (typed "ack")))))
      (Thread/sleep 300)
      (is (= ["before restart"] (:sends (t3-state)))))
    (close! phone)))

(deftest files-and-voice-notes-go-both-ways
  (let [phone (connect!)
        pdf (.getBytes "%PDF-1.4 fake" "UTF-8")
        audio (byte-array (range 64))]
    (hello! phone 0)
    (testing "a file from the phone reaches T3 with its caption and stays fetchable"
      (send-frame! phone {:type "file" :client_id "f1" :name "notes.pdf" :mime "application/pdf"
                          :caption "read this" :data (b64 pdf)})
      (let [{:keys [id]} (await-frame phone (typed "ack"))]
        (await-frame phone (message-with "got 1 attachment(s)"))
        (let [{:keys [message files]} (last (:attachment-sends (t3-state)))]
          (is (= "read this" message))
          (is (= [["file" "notes.pdf" "application/pdf"]] (map (juxt :type :name :mimeType) files)))
          (is (= (seq pdf) (seq (:bytes (first files))))))
        (send-frame! phone {:type "file_get" :id id})
        (is (= (seq pdf) (seq (unb64 (:data (await-frame phone (typed "file_data")))))))))
    (testing "a voice note reaches T3 as an audio file"
      (send-frame! phone {:type "voice" :client_id "v1" :mime "audio/mp4" :duration_ms 1200
                          :waveform [0.1 0.5] :audio (b64 audio)})
      (let [{:keys [id]} (await-frame phone (typed "ack"))]
        (await-frame phone (message-with "got 1 attachment(s)"))
        (let [file (first (:files (last (:attachment-sends (t3-state)))))]
          (is (= "audio/mp4" (:mimeType file)))
          (is (str/ends-with? (:name file) ".m4a"))
          (is (= (seq audio) (seq (:bytes file)))))
        (send-frame! phone {:type "audio_get" :id id})
        (is (= (seq audio) (seq (unb64 (:data (await-frame phone (typed "audio")))))))))
    (testing "the agent sends a voice note and a file"
      (let [voice-file (str (fs/path (:dir *env*) "reply.m4a"))
            doc-file (str (fs/path (:dir *env*) "report.pdf"))]
        (fs/write-bytes voice-file audio)
        (fs/write-bytes doc-file pdf)
        (is (not (:isError (agent-mcp-call "send_file" {:path voice-file}))))
        (let [voice (await-frame phone #(= "voice" (:kind %)))]
          (is (= "agent" (:role voice)))
          (send-frame! phone {:type "audio_get" :id (:id voice)})
          (is (= (seq audio) (seq (unb64 (:data (await-frame phone (typed "audio"))))))))
        (agent-mcp-call "send_file" {:path doc-file :caption "the report"})
        (is (= ["report.pdf" "the report" "application/pdf"]
               ((juxt :name :text :mime) (await-frame phone #(= "file" (:kind %))))))
        (is (:isError (agent-mcp-call "send_file" {:path "/nonexistent/file"})))))
    (close! phone)))

(deftest t3-questions-become-cards-and-answers-go-back
  (let [phone (connect!)]
    (hello! phone 0)
    (swap! (:state *env*) assoc-in [:requests "req-1"]
           [{:id "color" :header "Color" :question "Which color?"
             :options [{:label "Red" :description "" :value "red"} {:label "Blue" :description ""}]}
            {:id "name" :header "" :question "What name?" :options []}])
    (let [cards [(await-frame phone (typed "clarify")) (await-frame phone (typed "clarify"))]
          by-question (into {} (map (juxt :question identity)) cards)]
      (is (= ["Red" "Blue"] (:choices (by-question "Color: Which color?"))))
      (is (= [] (:choices (by-question "What name?"))))
      (send-frame! phone {:type "clarify" :clarify_id (:clarify_id (by-question "Color: Which color?")) :response "Red"})
      (send-frame! phone {:type "message" :client_id "a1" :text "Rex"})
      (await-frame phone (typed "ack"))
      (Thread/sleep 400)
      (is (= [{:color "red" :name "Rex"}] (:answers (t3-state))))
      (is (empty? (:sends (t3-state))) "the typed answer is not sent as a chat message"))
    (close! phone)))

(deftest agent-reacts-to-the-latest-phone-message
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "nice"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (await-frame phone (message-with "echo: nice"))
      (is (not (:isError (agent-mcp-call "react" {:emoji "👍"}))))
      (is (= {:message_id id :emoji "👍"} (select-keys (await-frame phone (typed "reaction")) [:message_id :emoji]))))
    (close! phone)))

(deftest phone-reaction-reaches-other-devices
  (let [phone (connect!) tablet (connect!)]
    (hello! phone 0)
    (hello! tablet 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "react to me"})
    (let [{:keys [id]} (await-frame phone (typed "ack"))]
      (send-frame! phone {:type "reaction" :message_id id :emoji "❤️"})
      (is (= "❤️" (:emoji (await-frame tablet (typed "reaction"))))))
    (close! phone)
    (close! tablet)))

(deftest stop-interrupts-and-activity-follows-the-run
  (let [phone (connect!)]
    (hello! phone 0)
    (swap! (:state *env*) assoc :running true)
    (is (= "thinking" (:state (await-frame phone (typed "activity")))))
    (send-frame! phone {:type "stop" :chat "owner"})
    (Thread/sleep 300)
    (is (= 1 (:interrupts (t3-state))))
    (swap! (:state *env*) assoc :running false)
    (is (= "idle" (:state (await-frame phone (typed "activity")))))
    (close! phone)))

(deftest unsupported-frames-get-an-error-and-the-connection-lives
  (let [phone (connect!)]
    (send-frame! phone {:type "screen_watch" :on true})
    (is (= "unknown_type" (:code (await-frame phone (typed "error")))))
    (send-frame! phone {:type "file" :client_id "bad" :name "x" :data "!!not base64!!"})
    (is (= "bad_file" (:code (await-frame phone (typed "error")))))
    (is (some? (hello! phone 0)))
    (close! phone)))

(deftest expired-t3-token-is-replaced
  (let [phone (connect!)]
    (hello! phone 0)
    (send-frame! phone {:type "message" :client_id "c1" :text "one"})
    (await-frame phone (message-with "echo: one"))
    (swap! (:state *env*) update :rejected into (:tokens-seen (t3-state)))
    (send-frame! phone {:type "message" :client_id "c2" :text "two"})
    (is (some? (await-frame phone (message-with "echo: two"))))
    (close! phone)))

(when (= *file* (System/getProperty "babashka.file"))
  (let [{:keys [fail error]} (run-tests 't3-dots-bridge.bridge-test)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
