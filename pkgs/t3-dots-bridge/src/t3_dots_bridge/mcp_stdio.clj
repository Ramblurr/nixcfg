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
  nil before `initialize`. Return the lines to write back: the server's replies,
  or one JSON-RPC error for a request it refused or could not take."
  [url thread version line]
  (let [id (try (:id (json/parse-string line true)) (catch Exception _ ::unparsed))]
    (if (= ::unparsed id)
      [(error-line nil -32700 "Parse error")]
      (let [headers (cond-> {"content-type" "application/json" "accept" "application/json, text/event-stream"}
                      version (assoc "mcp-protocol-version" version)
                      thread (assoc agent-mcp/thread-header thread))
            {:keys [status body] :as response}
            (try (http/post url {:headers headers :body line :throw false})
                 (catch Exception e {:failure (or (ex-message e) (str e))}))]
        (cond
          (:failure response)
          (if (some? id) [(error-line id -32603 (str "The phone bridge is not reachable at " url ": " (:failure response)))] [])
          (= 200 status) (vec (sse-data body))
          (or (nil? id) (= 202 status)) []
          :else [(error-line id -32603 (str "The phone bridge refused the request (" status "): " body))])))))

(defn- serve!
  "Forward each line of `in` to `url` as the agent of `thread` until `in` ends,
  writing the replies to `out`."
  [url thread ^BufferedReader in ^Writer out]
  (loop [version nil]
    (when-let [line (.readLine in)]
      (if (str/blank? line)
        (recur version)
        (let [replies (forward url thread version line)]
          (doseq [reply replies] (.write out (str reply "\n")))
          (.flush out)
          (recur (or (some #(get-in (json/parse-string % true) [:result :protocolVersion]) replies) version)))))))

(def ^:private usage "Usage: t3-dots-bridge mcp --port PORT")

(defn -main
  "Run `t3-dots-bridge mcp --port PORT` on stdin and stdout, for the agent MCP
  server on 127.0.0.1:PORT."
  [args]
  (let [{:keys [args opts]} (try (cli/parse-args args {:spec {:port {:coerce :long}} :restrict [:port]})
                                 (catch clojure.lang.ExceptionInfo _ {:args [::bad]}))]
    (if (or (seq args) (not (pos-int? (:port opts))))
      (do (binding [*out* *err*] (println usage))
          (System/exit 2))
      (serve! (str "http://127.0.0.1:" (:port opts) "/mcp")
              (not-empty (str/trim (str (System/getenv thread-env))))
              (BufferedReader. *in*)
              *out*))))
