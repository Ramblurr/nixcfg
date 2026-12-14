(ns t3-dots-bridge.mcp-stdio
  "`t3-dots-bridge mcp`: the agent tools as a stdio MCP server, for a harness
  to start. It forwards each JSON-RPC message from stdin to the bridge's
  loopback MCP server and writes the replies to stdout, naming the calling T3
  thread in every request. T3 sets that thread in `T3CODE_THREAD_ID` for each
  agent it runs, and the harness passes it on to the servers it starts."
  (:require [babashka.cli :as cli]
            [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.string :as str]
            [t3-dots-bridge.agent-mcp :as agent-mcp])
  (:import [java.io BufferedReader Writer]))

(def ^:private thread-env "T3CODE_THREAD_ID")

(defn- error-line [id code text]
  (json/generate-string {:jsonrpc "2.0" :id id :error {:code code :message text}}))

(defn- sse-data
  "The `data:` payloads of the event stream `body`, in order."
  [body]
  (keep #(when (str/starts-with? % "data: ") (subs % 6)) (str/split-lines (str body))))

(defn- forward
  "Send the JSON-RPC message `line` to the agent MCP server at `url` as the
  agent of `thread`, nil when unknown, with the negotiated protocol `version`,
  nil before `initialize`, and wait at most `timeout` seconds for the whole
  reply. Return the lines to write back: the server's replies, or one JSON-RPC
  error for a request it refused, could not take, or did not answer in time. A
  request that timed out is never sent again, since the phone may have acted."
  [{:keys [url thread timeout]} version line]
  (let [id (try (:id (json/parse-string line true)) (catch Exception _ ::unparsed))]
    (if (= ::unparsed id)
      [(error-line nil -32700 "Parse error")]
      (let [headers (cond-> {"content-type" "application/json" "accept" "application/json, text/event-stream"}
                      version (assoc "mcp-protocol-version" version)
                      thread (assoc agent-mcp/thread-header thread))
            {:keys [status body] :as response}
            (try (deref (http/post url {:headers headers :body line :throw false :async true})
                        (* 1000 timeout)
                        {:failure ::timeout})
                 (catch Exception e {:failure (or (ex-message (or (ex-cause e) e)) (str e))}))]
        (cond
          (and (:failure response) (nil? id)) []
          (= ::timeout (:failure response))
          [(error-line id -32603 (str "The phone bridge did not answer within " timeout " s. The action may still"
                                      " have reached the phone, so check before you try it again."))]
          (:failure response)
          [(error-line id -32603 (str "The phone bridge is not reachable at " url ": " (:failure response)))]
          (= 200 status) (vec (sse-data body))
          (or (nil? id) (= 202 status)) []
          :else [(error-line id -32603 (str "The phone bridge refused the request (" status "): " body))])))))

(defn- serve!
  "Forward each line of `in` to the `upstream` bridge until `in` ends, writing
  the replies to `out`."
  [upstream ^BufferedReader in ^Writer out]
  (loop [version nil]
    (when-let [line (.readLine in)]
      (if (str/blank? line)
        (recur version)
        (let [replies (forward upstream version line)]
          (doseq [reply replies] (.write out (str reply "\n")))
          (.flush out)
          (recur (or (some #(get-in (json/parse-string % true) [:result :protocolVersion]) replies) version)))))))

(def ^:private usage "Usage: t3-dots-bridge mcp --port PORT [--timeout SECONDS]")

(def ^:private default-timeout
  "Seconds to wait for the bridge's reply to one request: room for it to deliver
  the largest render_html to a slow phone."
  60)

(defn -main
  "Run `t3-dots-bridge mcp --port PORT [--timeout SECONDS]` on stdin and stdout,
  for the agent MCP server on 127.0.0.1:PORT, waiting at most SECONDS for each
  reply."
  [args]
  (let [{:keys [args opts]} (try (cli/parse-args args {:spec {:port {:coerce :long} :timeout {:coerce :long}}
                                                       :restrict [:port :timeout]})
                                 (catch clojure.lang.ExceptionInfo _ {:args [::bad]}))
        {:keys [port timeout] :or {timeout default-timeout}} opts]
    (if (or (seq args) (not (pos-int? port)) (not (pos-int? timeout)))
      (do (binding [*out* *err*] (println usage))
          (System/exit 2))
      (serve! {:url (str "http://127.0.0.1:" port "/mcp")
               :thread (not-empty (str/trim (str (System/getenv thread-env))))
               :timeout timeout}
              (BufferedReader. *in*)
              *out*))))
