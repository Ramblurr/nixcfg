#!/usr/bin/env bb

#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns kagi-search.server
  "SearXNG-compatible JSON search over the Kagi Search API, with optional LLM summaries."
  (:require [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.string :as str]
            [org.httpkit.server :as server])
  (:import [java.net URLDecoder]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.time LocalDate]
           [java.util.concurrent ExecutionException Future TimeUnit TimeoutException]))

(def engines
  {:kagi {:summary nil}
   :kagi-summary {:summary :snippets}
   :kagi-extract {:summary :pages}})

(def recencies #{"day" "week" "month"})

(def result-limit 10)
(def content-limit 300)
(def snippet-source-count 5)
(def extract-count 3)
(def page-text-limit 4000)
(def answer-limit 1200)

(def system-prompt
  (str "You summarize web search results for a query. Write at most three short sentences of plain text. "
       "Use only facts that the sources state, and name the source website for each key fact. "
       "Do not use Markdown, lists or links. "
       "If the sources do not answer the query, reply with exactly NONE."))

(def named-entities
  {"amp" "&" "lt" "<" "gt" ">" "quot" "\"" "apos" "'" "nbsp" " "
   "ndash" "\u2013" "mdash" "\u2014" "lsquo" "\u2018" "rsquo" "\u2019" "sbquo" "\u201a"
   "ldquo" "\u201c" "rdquo" "\u201d" "bdquo" "\u201e" "laquo" "\u00ab" "raquo" "\u00bb"
   "hellip" "\u2026" "middot" "\u00b7" "bull" "\u2022" "deg" "\u00b0" "times" "\u00d7"
   "copy" "\u00a9" "reg" "\u00ae" "trade" "\u2122"
   "aacute" "\u00e1" "agrave" "\u00e0" "acirc" "\u00e2" "auml" "\u00e4" "aring" "\u00e5"
   "eacute" "\u00e9" "egrave" "\u00e8" "ecirc" "\u00ea" "euml" "\u00eb"
   "iacute" "\u00ed" "igrave" "\u00ec" "icirc" "\u00ee" "iuml" "\u00ef"
   "oacute" "\u00f3" "ograve" "\u00f2" "ocirc" "\u00f4" "ouml" "\u00f6" "oslash" "\u00f8"
   "uacute" "\u00fa" "ugrave" "\u00f9" "ucirc" "\u00fb" "uuml" "\u00fc"
   "Auml" "\u00c4" "Ouml" "\u00d6" "Uuml" "\u00dc" "Eacute" "\u00c9"
   "ntilde" "\u00f1" "ccedil" "\u00e7" "szlig" "\u00df"})

(defn decoded-entity
  "Return the text of an entity match from `plain-text`, or the match itself when it names nothing."
  [[entity decimal hex named]]
  (let [code-point (cond decimal (parse-long decimal) hex (Long/parseLong hex 16))]
    (cond
      named (get named-entities named entity)
      (and (pos? code-point) (Character/isValidCodePoint (int code-point)))
      (String/valueOf (Character/toChars (int code-point)))
      :else entity)))

(defn plain-text
  "Return `s` without HTML tags, entities, Markdown links or headings, and with collapsed whitespace.
  Block-level tags become spaces so adjacent blocks keep a word boundary."
  [s]
  (-> (str s)
      (str/replace #"(?i)</?(?:address|article|aside|blockquote|br|dd|div|dl|dt|figcaption|figure|footer|h[1-6]|header|hr|li|main|nav|ol|p|pre|section|table|td|th|tr|ul)\b[^>]*>" " ")
      (str/replace #"<[^>]*>" "")
      (str/replace #"&(?:#(\d{1,7})|#[xX]([0-9a-fA-F]{1,6})|([A-Za-z][A-Za-z0-9]{1,31}));" decoded-entity)
      (str/replace #"!?\[([^\]]*)\]\([^)]*\)" "$1")
      (str/replace #"(?m)^\s*#+\s*" "")
      (str/replace #"\s+" " ")
      str/trim))

(defn clipped
  "Return `s` cut to at most `n` characters."
  [s n]
  (if (<= (count s) n) s (str/trimr (subs s 0 n))))

(defn kagi-query
  "Return the Kagi search request body for a parsed request and its engine."
  [{:keys [query recency]} {:keys [summary]}]
  (cond-> {:query query :limit result-limit}
    recency (assoc :lens {:time_relative recency})
    (= :pages summary) (assoc :extract {:count extract-count :timeout 4})))

(defn search-results
  "Return SearXNG results, plain text and at most `result-limit`, from a Kagi response body."
  [kagi-body]
  (->> (get-in kagi-body [:data :search])
       (keep (fn [{:keys [title snippet url]}]
               (let [title (plain-text title)
                     content (clipped (plain-text snippet) content-limit)]
                 (when (and (seq title) (seq content))
                   {:title title :content content :url (str url)}))))
       (take result-limit)
       vec))

(defn summary-sources
  "Return the sources a summary of kind `summary` reads from a Kagi response body."
  [summary kagi-body]
  (let [[n limit] (if (= :pages summary) [extract-count page-text-limit] [snippet-source-count content-limit])]
    (->> (get-in kagi-body [:data :search])
         (keep (fn [{:keys [title snippet url]}]
                 (let [text (clipped (plain-text snippet) limit)]
                   (when (seq text) {:title (plain-text title) :url (str url) :text text}))))
         (take n)
         vec)))

(defn summary-messages
  "Return the chat messages that ask for a summary of `sources` for `query`."
  [query sources]
  [{:role "system" :content system-prompt}
   {:role "user"
    :content (str "Query: " query "\n\nSources:\n\n"
                  (str/join "\n\n" (map-indexed (fn [i {:keys [title url text]}]
                                                  (str "[" (inc i) "] " title " (" url ")\n" text))
                                                sources)))}])

(defn summary-answer
  "Return the answer text from a chat completion body, or nil when it has none."
  [completion]
  (let [text (plain-text (get-in completion [:choices 0 :message :content]))]
    (when-not (or (str/blank? text) (= "NONE" text))
      (clipped text answer-limit))))

(defn searxng-response
  "Return the SearXNG JSON body for a request, its results and an optional answer."
  [{:keys [query engine]} results answer sources]
  {:query query
   :number_of_results (count results)
   :results (mapv #(assoc % :engine (name engine)) results)
   :answers []
   :corrections []
   :infoboxes (if answer
                [{:infobox "Summary" :id "summary" :engine (name engine) :content answer
                  :urls (mapv #(select-keys % [:title :url]) sources)}]
                [])
   :suggestions []
   :unresponsive_engines []})

(defn query-params
  "Return the first value of each parameter in a URL query string."
  [query-string]
  (let [decode #(URLDecoder/decode ^String % StandardCharsets/UTF_8)]
    (reduce (fn [params pair]
              (let [[k v] (str/split pair #"=" 2)
                    k (decode k)]
                (if (contains? params k) params (assoc params k (decode (or v ""))))))
            {}
            (remove str/blank? (str/split (or query-string "") #"&")))))

(defn loopback?
  "Return true when `address` is a loopback address."
  [address]
  (or (str/starts-with? (str address) "127.") (contains? #{"::1" "0:0:0:0:0:0:0:1"} address)))

(defn caller
  "Return the token and client address of a request; the address is the proxy's
  X-Forwarded-For entry when the peer is loopback."
  [{:keys [headers remote-addr]} params]
  (let [forwarded (some-> (get headers "x-forwarded-for") (str/split #",") last str/trim not-empty)]
    {:token (or (some->> (get headers "authorization") (re-matches #"(?i)Bearer\s+(\S+)") second)
                (not-empty (get params "token")))
     :client (if (and forwarded (loopback? remote-addr)) forwarded remote-addr)}))

(defn search-request
  "Return {:request {:query :recency :engine}} or {:error message} for search parameters."
  [default-engine params]
  (let [query (str/trim (get params "q" ""))
        named (->> (str/split (get params "engines" "") #",") (map str/trim) (remove str/blank?) distinct)
        engine (if (seq named) (keyword (first named)) default-engine)
        recency (not-empty (get params "time_range" ""))]
    (cond
      (str/blank? query) {:error "q is required"}
      (not= "json" (get params "format" "json")) {:error "only format=json is supported"}
      (next named) {:error "name one engine"}
      (not (contains? engines engine)) {:error (str "unknown engine; use one of " (str/join ", " (map name (keys engines))))}
      (and recency (not (recencies recency))) {:error "time_range must be day, week or month"}
      :else {:request {:query query :recency recency :engine engine}})))

(defn digest
  [s]
  (.digest (MessageDigest/getInstance "SHA-256") (.getBytes (str s) StandardCharsets/UTF_8)))

(defn authorized?
  "Return true when the caller is an exempt address or presents the service token."
  [{:keys [token exempt-addresses]} caller]
  (or (contains? exempt-addresses (:client caller))
      (and (some? (:token caller)) (MessageDigest/isEqual (digest token) (digest (:token caller))))))

(defn spent
  "Return the counter after one more Kagi call on `today`, with :allowed false over `cap`."
  [{:keys [day calls]} today cap]
  (let [calls (if (= day today) calls 0)]
    (if (< calls cap)
      {:day today :calls (inc calls) :allowed true}
      {:day today :calls calls :allowed false})))

(defn failure
  "Return an exception carrying `description`, the only text of it the service logs."
  [description]
  (ex-info description {:failure description}))

(defn failure-description
  "Return a log description of `e` that carries no request data or credentials."
  [e]
  (or (:failure (ex-data e)) (.getName (class e))))

(defn before-deadline!
  "Return the result of `f` run on another thread, or interrupt it and throw when
  it is still running at `deadline`, a `System/nanoTime` value."
  [deadline f]
  (let [call (future (f))]
    (try
      (.get ^Future call (- deadline (System/nanoTime)) TimeUnit/NANOSECONDS)
      (catch TimeoutException _
        (future-cancel call)
        (throw (failure "deadline passed")))
      (catch ExecutionException e
        (throw (ex-cause e))))))

(defn post-json!
  "POST `body` as JSON and return the parsed 200 response, all before `deadline`."
  [deadline service url headers body]
  (before-deadline! deadline
                    #(let [response (http/post url {:headers (assoc headers "content-type" "application/json")
                                                    :body (json/generate-string body)
                                                    :throw false})]
                       (when-not (= 200 (:status response))
                         (throw (failure (str service " answered HTTP " (:status response)))))
                       (json/parse-string (:body response) true))))

(defn search-kagi!
  [{:keys [kagi-url kagi-key]} deadline body]
  (post-json! deadline "Kagi" kagi-url {"authorization" (str "Bearer " kagi-key)} body))

(defn summarize!
  [{:keys [llm-url llm-model]} deadline query sources]
  (summary-answer
   (post-json! deadline "LLM" (str (str/replace llm-url #"/+$" "") "/chat/completions") {}
               {:model llm-model :messages (summary-messages query sources) :max_tokens 300})))

(defn log [& parts]
  (binding [*out* *err*] (println (str/join " " parts))))

(defn search!
  [config counter request]
  (let [deadline (+ (System/nanoTime) (* 1000000 (:deadline-ms config)))
        engine (engines (:engine request))
        summary (:summary engine)]
    (if-not (:allowed (swap! counter spent (LocalDate/now) (:daily-cap config)))
      (do (log "daily Kagi cap reached; returning no results")
          (searxng-response request [] nil []))
      (let [kagi (search-kagi! config deadline (kagi-query request engine))
            results (search-results kagi)
            sources (when (and summary (:llm-url config) (seq results)) (summary-sources summary kagi))
            answer (when (seq sources)
                     (try (summarize! config deadline (:query request) sources)
                          (catch Exception e
                            (log "summary unavailable:" (failure-description e))
                            nil)))]
        (searxng-response request results answer sources)))))

(defn json-response [status body]
  {:status status :headers {"content-type" "application/json"} :body (json/generate-string body)})

(defn handler
  "Return the Ring handler for `config` and a daily call counter atom."
  [config counter]
  (fn [{:keys [uri request-method query-string] :as ring}]
    (cond
      (= "/healthz" uri) {:status 200 :headers {"content-type" "text/plain"} :body "ok\n"}
      (not= "/search" uri) (json-response 404 {:error "not found"})
      (not= :get request-method) (json-response 405 {:error "use GET"})
      :else
      (let [params (try (query-params query-string) (catch IllegalArgumentException _ nil))
            {:keys [request error]} (if params
                                      (search-request (:default-engine config) params)
                                      {:error "malformed query string"})]
        (cond
          (not (authorized? config (caller ring (or params {})))) (json-response 401 {:error "token required"})
          error (json-response 400 {:error error})
          :else (try
                  (json-response 200 (search! config counter request))
                  (catch Exception e
                    (log "search failed:" (failure-description e))
                    (json-response 502 {:error "search backend failed"}))))))))

(defn start!
  "Start the service and return a function that stops it."
  [config]
  (let [counter (atom {:day nil :calls 0})
        instance (server/run-server (handler config counter)
                                    {:ip (:bind config) :port (:port config) :thread 16
                                     :legacy-return-value? false})]
    (fn [] @(server/server-stop! instance {:timeout 1000}))))

(defn env-config
  "Return the service configuration from environment variables and credential files."
  [env]
  (let [credential #(str/trim (slurp (str (get env "CREDENTIALS_DIRECTORY") "/" %)))]
    {:bind (get env "BIND" "127.0.0.1")
     :port (parse-long (get env "PORT" "8080"))
     :kagi-url (get env "KAGI_URL" "https://kagi.com/api/v1/search")
     :kagi-key (credential "kagi-api-key")
     :token (credential "service-token")
     :llm-url (not-empty (get env "LLM_URL" ""))
     :llm-model (get env "LLM_MODEL" "claude-haiku-5-5")
     :default-engine (keyword (get env "DEFAULT_ENGINE" "kagi-summary"))
     :daily-cap (parse-long (get env "DAILY_CAP" "500"))
     :exempt-addresses (set (remove str/blank? (map str/trim (str/split (get env "EXEMPT_ADDRESSES" "") #","))))
     :deadline-ms (parse-long (get env "DEADLINE_MS" "20000"))}))

(defn credential-problems
  "Return a startup message, without the value, for each credential in `config`
  that is not one line of visible ASCII characters."
  [config]
  (for [[k file] {:kagi-key "kagi-api-key" :token "service-token"}
        :when (not (re-matches #"[\x21-\x7e]+" (get config k)))]
    (str file " credential must be one line of visible ASCII characters")))

(defn -main
  "Start the service from the environment and wait until shutdown."
  [& _]
  (let [config (env-config (into {} (System/getenv)))]
    (when-not (contains? engines (:default-engine config))
      (log "DEFAULT_ENGINE must be one of" (str/join ", " (map name (keys engines))))
      (System/exit 2))
    (when-let [problems (seq (credential-problems config))]
      (run! log problems)
      (System/exit 2))
    (let [stop (start! config)]
      (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable stop))
      (log "kagi-search listening on" (str (:bind config) ":" (:port config)))
      @(promise))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
