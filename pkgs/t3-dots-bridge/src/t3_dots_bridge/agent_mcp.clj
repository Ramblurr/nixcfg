(ns t3-dots-bridge.agent-mcp
  "A loopback MCP server (Streamable HTTP, stateless) that gives T3 agents
  tools to reach the phone: `send_file` and `react`."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [mcp-toolkit.json-rpc :as rpc]
            [mcp-toolkit.protocol :as protocol]
            [mcp-toolkit.server :as mcp]
            [org.httpkit.server :as http]
            [promesa.core :as p]))

(def protocol-versions ["2025-06-18" "2025-11-25"])
(def max-request-bytes 65536)

(def instructions
  "Tools that reach Casey's phone in the Dots app. Your normal replies already reach the phone; use these only to send a file or a voice note, or to react to his latest message.")

(defn- tool-text [text] {:content [{:type "text" :text text}]})
(defn- tool-error [text] {:is-error true :content [{:type "text" :text text}]})

(defn tools
  "Return the SDK tool definitions. `send-file` takes `{:path :caption}` and
  `react` takes an emoji; each returns a result text or throws ex-info."
  [{:keys [send-file react]}]
  (letfn [(guarded [f]
            (fn [_context args]
              (try (tool-text (f (or args {})))
                   (catch clojure.lang.ExceptionInfo e (tool-error (ex-message e))))))]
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
     {:name "react"
      :description "React with an emoji to the latest message the user sent from the phone."
      :input-schema {:type "object"
                     :properties {:emoji {:type "string" :description "One emoji."}}
                     :required ["emoji"]
                     :additionalProperties false}
      :tool-fn (guarded (fn [{:keys [emoji]}]
                          (when-not (and (string? emoji) (<= 1 (count emoji) 16))
                            (throw (ex-info "emoji must be one emoji" {})))
                          (react emoji)))}]))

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

(defn- dispatch [request session message]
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
            pending (if (#{"initialize" "ping" "tools/list" "tools/call"} (:method message))
                      (rpc/handle-message {:session session :send-message send-message} message)
                      (p/resolved (send-message (rpc/method-not-found-response (:id message)))))]
        (p/handle pending (fn [_ _] (http/close channel)))))}))

(defn- text-response [status body]
  {:status status :headers {"content-type" "text/plain; charset=utf-8"} :body body})

(defn- post-message [request tools]
  (let [message (try (json/parse-string (slurp (:body request)) protocol/decode-key)
                     (catch Exception _ ::invalid))
        version (get-in request [:headers "mcp-protocol-version"])]
    (cond
      (or (= ::invalid message) (not (map? message)) (not= "2.0" (:jsonrpc message)) (not (string? (:method message))))
      (text-response 400 "Expected one JSON-RPC request or notification")
      (= "initialize" (:method message)) (dispatch request (request-session tools nil) message)
      (not (some #{version} protocol-versions))
      (text-response 400 (str "MCP-Protocol-Version must be one of " (str/join ", " protocol-versions)))
      (not (contains? message :id)) (text-response 202 "")
      :else (dispatch request (request-session tools version) message))))

(defn handler
  "Return a Ring handler serving `tools` at `/mcp` on loopback port `port`.

  Requests from browsers (with an `Origin` header) and with a foreign `Host`
  are refused, so a web page cannot reach the tools."
  [tools port]
  (let [hosts #{(str "127.0.0.1:" port) (str "localhost:" port)}]
    (fn [{:keys [uri request-method headers] :as request}]
      (cond
        (not (hosts (get headers "host"))) (text-response 403 "Forbidden Host")
        (get headers "origin") (text-response 403 "Forbidden Origin")
        (not= "/mcp" uri) (text-response 404 "Not found")
        (not= :post request-method) (assoc-in (text-response 405 "Use POST") [:headers "allow"] "POST")
        :else (post-message request tools)))))

(defn start!
  "Serve the agent tools on 127.0.0.1:`port`. Return a stop function."
  [port callbacks]
  (http/run-server (handler (tools callbacks) port)
                   {:ip "127.0.0.1" :port port :max-body max-request-bytes}))
