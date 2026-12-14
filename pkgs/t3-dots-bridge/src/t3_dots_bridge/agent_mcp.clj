(ns t3-dots-bridge.agent-mcp
  "A loopback MCP server (Streamable HTTP, stateless) that gives T3 agents
  tools to reach the phone: `send_file`, `render_html`, `react` and
  `suggest_replies`."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [mcp-toolkit.json-rpc :as rpc]
            [mcp-toolkit.protocol :as protocol]
            [mcp-toolkit.server :as mcp]
            [org.httpkit.server :as http]
            [promesa.core :as p]
            [t3-dots-bridge.dots :as dots]
            [t3-dots-bridge.html :as html]))

(def protocol-versions ["2025-06-18" "2025-11-25"])
(def max-request-bytes
  "The largest request body: room for the largest HTML render_html takes, even
  when JSON escaping grows it to several times its size."
  (* 4 html/max-bytes))

(def instructions
  "Tools that reach the user's phone in the Dots app. Your normal replies already reach the phone; use these only to send a file or a voice note, to show rendered HTML in the chat, to react to the user's latest message, or to suggest replies the user can send with one tap.\n\nNever start native subagents (the Agent or Task tool, Codex workers); when you need a subagent, use T3's delegate_task so the user can see it on their phone.")

(defn- tool-text [text] {:content [{:type "text" :text text}]})
(defn- tool-error [text] {:is-error true :content [{:type "text" :text text}]})

(defn- render-description [viewport]
  (str "Show HTML you write (a card, chart, table, checklist, small report) inline in the user's Mycroft chat on their phone, "
       "as its own message. Your text replies still reach the phone as usual; T3's html_render shows only in T3.\n\n"
       (html/viewport-text viewport) " The viewport can change; every result of this tool repeats the latest, errors included.\n\n"
       "Preview first: call T3's html_preview at that width and appearance with the kit inlined: put the contents of "
       html/kit-path " in a <style> at the top of the HTML you pass it. Then call render_html with the HTML alone; "
       "the bridge adds the kit.\n\n"
       "Write a fragment or a whole page with inline <style> and <script>, as html or in a file whose absolute path "
       "you pass as path. Either way it may be at most " html/max-bytes " bytes (" (quot html/max-bytes 1024)
       " KiB). Scripts, network and remote images work. "
       "Links to http(s) open in the phone's browser. The page is as tall as its content, however tall, and sits on "
       "the chat background: leave html and body transparent with no padding, give charts a fixed pixel height, and "
       "use no vh units or height:100% on html or body.\n\n"
       "Use the kit, already loaded: .mc-card (outer card, optional), .mc-stack, .mc-row, .mc-spread, .mc-grid, "
       ".mc-box, .mc-tint, .mc-stat with .mc-value, .mc-title, .mc-subtitle, .mc-caption, .mc-label, .mc-num, "
       ".mc-pill (is-accent, is-success, is-warning, is-danger), .mc-list, .mc-bar > span, "
       ".mc-table-wrap > .mc-table, .mc-code. Colours only through its variables, which follow the phone's theme "
       "and dark mode: --mc-text, --mc-text-2, --mc-text-3, --mc-raised, --mc-fill, --mc-separator, --mc-accent, "
       "--mc-accent-strong (links, accent text), --mc-accent-soft, --mc-on-accent, --mc-success, --mc-warning, "
       "--mc-danger, --mc-chart-1 to --mc-chart-6. Type: font: var(--mc-text-title), and -subtitle, -body, "
       "-caption, -label, -code. Radii --mc-radius-card, -box, -sm, -pill; spacing --mc-space-1 to --mc-space-6 "
       "(4 to 24 px).\n\n"
       "To update HTML you rendered before, pass the id this tool returned as replace: the phone shows the new HTML "
       "in its place."))

(def ^:private suggest-description
  (str "Offer the user one-tap replies under your last message of this turn in their Mycroft chat on their phone. "
       "A tap sends the reply's text as the user's next message. The phone shows them once the turn completes. "
       "They are dropped if the user writes to you during the turn, if the turn fails or is stopped, or if it has "
       "no text message from you. A later call in the same turn replaces the earlier list.\n\n"
       "Make this your final tool call, and write your substantive answer after it, as your final chat "
       "message: the replies go under that message. If you already gave the answer, end the turn without "
       "another message. Never announce this call, and never repeat the replies in your message.\n\n"
       "Offer replies only at the end of a turn that leaves a likely next step or a short either-or. "
       "Never offer them with an open question, or while a T3 question is pending.\n\n"
       "Give 1 to " dots/max-replies " replies, the likeliest first, each one line of at most "
       dots/max-reply-length " characters. Write each in the user's own first-person voice, as the text they "
       "would send, such as \"Deploy it to dewey\". Never offer \"Other\", \"Not sure\" or \"Not now\": "
       "ignoring the replies already says that. Never make a reply a confirmation: a tap only starts the "
       "step, and any approval the step needs still happens at that step. Your message must read correctly "
       "without the replies; never point at them."))

(defn- check-replies
  "Return `replies` trimmed. Throw ex-info saying what is wrong unless it holds 1 to
  [[dots/max-replies]] one-line texts of at most [[dots/max-reply-length]] characters, counted as
  Unicode code points."
  [replies]
  (when-not (and (sequential? replies) (<= 1 (count replies) dots/max-replies))
    (throw (ex-info (str "replies must be a list of 1 to " dots/max-replies " texts") {})))
  (into []
        (map-indexed
         (fn [i reply]
           (let [^String text (when (string? reply) (str/trim reply))
                 length (some-> text (.codePointCount 0 (.length text)))
                 problem (cond
                           (nil? text) "must be text"
                           (str/blank? text) "is empty"
                           (re-find #"[\r\n]" text) "must be one line"
                           (> length dots/max-reply-length)
                           (str "is " length " characters; the most is " dots/max-reply-length))]
             (when problem
               (throw (ex-info (str "Reply " (inc i) " " problem) {})))
             text)))
        replies))

(defn tools
  "Return the SDK tool definitions. `send-file` takes `{:path :caption}`,
  `render-html` takes `{:html :path :title :replace}`, `react` takes an emoji,
  `suggest-replies` a vector of reply texts; each returns a result text or
  throws ex-info. `viewport` returns the phone's latest viewport, or nil."
  [{:keys [send-file render-html react suggest-replies viewport]}]
  (letfn [(guarded
            ([f] (guarded f (constantly nil)))
            ([f footer]
             (fn [_context args]
               (let [footer (some->> (footer) (str "\n"))]
                 (try (tool-text (str (f (or args {})) footer))
                      (catch clojure.lang.ExceptionInfo e (tool-error (str (ex-message e) footer))))))))]
    [{:name "send_file"
      :description "Send a file from this machine to the phone. An audio file arrives as a voice note."
      :input-schema {:type "object"
                     :properties {:path {:type "string" :description "Absolute path of the file."}
                                  :caption {:type "string" :description "Optional text shown with the file."}}
                     :required ["path"]
                     :additionalProperties false}
      :tool-fn (guarded (fn [{:keys [path caption]}]
                          (when-not (and (string? path) (seq path))
                            (throw (ex-info "path is required" {})))
                          (send-file {:path path :caption caption})))}
     {:name "render_html"
      :description (render-description (viewport))
      :input-schema {:type "object"
                     :properties {:html {:type "string" :description "The HTML: a fragment or a whole page."}
                                  :path {:type "string" :description "Absolute path of an HTML file, instead of html."}
                                  :title {:type "string" :description "A short title, shown where the HTML cannot be."}
                                  :replace {:type "string" :description "The id of HTML rendered before, to update in place."}}
                     :required ["title"]
                     :additionalProperties false}
      :tool-fn (guarded (fn [{:keys [html path title] :as args}]
                          (when-not (= 1 (count (filter string? [html path])))
                            (throw (ex-info "Pass either html or path" {})))
                          (when-not (and (string? title) (not (str/blank? title)) (<= (count title) html/max-title))
                            (throw (ex-info (str "title is required, at most " html/max-title " characters") {})))
                          (render-html (select-keys args [:html :path :title :replace])))
                        #(html/viewport-text (viewport)))}
     {:name "react"
      :description "React with an emoji to the latest message the user sent from the phone."
      :input-schema {:type "object"
                     :properties {:emoji {:type "string" :description "One emoji."}}
                     :required ["emoji"]
                     :additionalProperties false}
      :tool-fn (guarded (fn [{:keys [emoji]}]
                          (when-not (and (string? emoji) (<= 1 (count emoji) 16))
                            (throw (ex-info "emoji must be one emoji" {})))
                          (react emoji)))}
     {:name "suggest_replies"
      :description suggest-description
      :input-schema {:type "object"
                     :properties {:replies {:type "array" :items {:type "string"}
                                            :minItems 1 :maxItems dots/max-replies
                                            :description "The replies, the likeliest first."}}
                     :required ["replies"]
                     :additionalProperties false}
      :tool-fn (guarded (fn [{:keys [replies]}] (suggest-replies (check-replies replies))))}]))

(defn- request-session [tools protocol-version]
  (let [session (atom (assoc (mcp/create-session
                              {:server-info {:name "t3-dots-bridge" :version "0.1.0"}
                               :server-instructions instructions
                               :tools tools :server-capabilities {:tools {}}
                               :on-initialized nil :on-client-root-list-changed nil})
                             :server-supported-protocol-versions protocol-versions))]
    (when protocol-version
      (swap! session assoc :protocol-version protocol-version)
      (rpc/handle-message {:session session :send-message (constantly nil)}
                          {:jsonrpc "2.0" :method "notifications/initialized"}))
    session))

(defn- dispatch [request session message refusal]
  (http/as-channel
   request
   {:on-open
    (fn [channel]
      (http/send! channel {:status 200 :headers {"content-type" "text/event-stream" "cache-control" "no-cache"}} false)
      (let [send-message (fn [outbound]
                           (http/send! channel
                                       (str "event: message\ndata: "
                                            (json/generate-string outbound {:key-fn protocol/encode-key})
                                            "\n\n")
                                       false))
            pending (cond
                      refusal
                      (p/resolved (send-message {:jsonrpc "2.0" :id (:id message) :result (tool-error refusal)}))
                      (#{"initialize" "ping" "tools/list" "tools/call"} (:method message))
                      (rpc/handle-message {:session session :send-message send-message} message)
                      :else (p/resolved (send-message (rpc/method-not-found-response (:id message)))))]
        (p/handle pending (fn [_ _] (http/close channel)))))}))

(defn- text-response [status body]
  {:status status :headers {"content-type" "text/plain; charset=utf-8"} :body body})

(def thread-header
  "The request header that names the calling agent's T3 thread. `t3-dots-bridge mcp` sets it."
  "t3-thread-id")

(defn- refusal
  "Why a call from the thread `caller` names may not use the tools, or nil when it is the main thread."
  [main-thread caller]
  (cond
    (str/blank? caller)
    (str "These phone tools belong to the main conversation, and this caller did not say which T3 thread it is. "
         "Reach them through `t3-dots-bridge mcp`, which does.")
    (not= main-thread caller)
    "These phone tools belong to the main conversation; this thread cannot use them."))

(defn- post-message [request tools main-thread]
  (let [message (try (json/parse-string (slurp (:body request)) protocol/decode-key)
                     (catch Exception _ ::invalid))
        version (get-in request [:headers "mcp-protocol-version"])]
    (cond
      (or (= ::invalid message) (not (map? message)) (not= "2.0" (:jsonrpc message)) (not (string? (:method message))))
      (text-response 400 "Expected one JSON-RPC request or notification")
      (= "initialize" (:method message)) (dispatch request (request-session tools nil) message nil)
      (not (some #{version} protocol-versions))
      (text-response 400 (str "MCP-Protocol-Version must be one of " (str/join ", " protocol-versions)))
      (not (contains? message :id)) (text-response 202 "")
      :else (dispatch request (request-session tools version) message
                      (when (= "tools/call" (:method message))
                        (refusal main-thread (get-in request [:headers thread-header])))))))

(defn handler
  "Return a Ring handler serving the tools `(tools)` returns at `/mcp` on
  loopback port `port`. Each request gets them afresh, so a tool description
  can follow the phone.

  Requests from browsers (with an `Origin` header) and with a foreign `Host`
  are refused, so a web page cannot reach the tools. A tool call whose
  [[thread-header]] does not name `main-thread` gets a tool error, so only the
  main thread's agent reaches the phone."
  [tools port main-thread]
  (let [hosts #{(str "127.0.0.1:" port) (str "localhost:" port)}]
    (fn [{:keys [uri request-method headers] :as request}]
      (cond
        (not (hosts (get headers "host"))) (text-response 403 "Forbidden Host")
        (get headers "origin") (text-response 403 "Forbidden Origin")
        (not= "/mcp" uri) (text-response 404 "Not found")
        (not= :post request-method) (assoc-in (text-response 405 "Use POST") [:headers "allow"] "POST")
        :else (post-message request (tools) main-thread)))))

(defn start!
  "Serve the agent tools on 127.0.0.1:`port`, or on a free port when `port` is
  0, to the agent of the T3 thread `main-thread`. Return a stop function whose
  metadata holds the bound port as `:local-port`.

  The handler checks the `Host` header against the bound port, so a request
  that arrives before it is known waits for it."
  [port main-thread callbacks]
  (let [serve (promise)
        stop (http/run-server #(@serve %) {:ip "127.0.0.1" :port port :max-body max-request-bytes})]
    (deliver serve (handler #(tools callbacks) (:local-port (meta stop)) main-thread))
    stop))
