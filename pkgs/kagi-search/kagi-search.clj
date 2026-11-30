#!/usr/bin/env bb

#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns kagi-search.server
  "SearXNG-compatible JSON search over the Kagi Search API, with optional LLM summaries."
  (:require [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.string :as str]
            [org.httpkit.server :as server])
  (:import [java.io InputStream]
           [java.net URLDecoder]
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
(def max-body-bytes (* 4 1024 1024))

(def system-prompt
  (str "You summarize web search results for a query. Write at most three short sentences of plain text. "
       "Use only facts that the sources state, and name the source website for each key fact. "
       "Do not use Markdown, lists or links. "
       "If the sources do not answer the query, reply with exactly NONE."))

(def named-entities
  "HTML 4 named character references, plus apos, to code points."
  {"quot" 34 "amp" 38 "apos" 39 "lt" 60 "gt" 62 "nbsp" 160 "iexcl" 161 "cent" 162 "pound" 163
   "curren" 164 "yen" 165 "brvbar" 166 "sect" 167 "uml" 168 "copy" 169 "ordf" 170 "laquo" 171 "not" 172
   "shy" 173 "reg" 174 "macr" 175 "deg" 176 "plusmn" 177 "sup2" 178 "sup3" 179 "acute" 180 "micro" 181
   "para" 182 "middot" 183 "cedil" 184 "sup1" 185 "ordm" 186 "raquo" 187 "frac14" 188 "frac12" 189
   "frac34" 190 "iquest" 191 "Agrave" 192 "Aacute" 193 "Acirc" 194 "Atilde" 195 "Auml" 196 "Aring" 197
   "AElig" 198 "Ccedil" 199 "Egrave" 200 "Eacute" 201 "Ecirc" 202 "Euml" 203 "Igrave" 204 "Iacute" 205
   "Icirc" 206 "Iuml" 207 "ETH" 208 "Ntilde" 209 "Ograve" 210 "Oacute" 211 "Ocirc" 212 "Otilde" 213
   "Ouml" 214 "times" 215 "Oslash" 216 "Ugrave" 217 "Uacute" 218 "Ucirc" 219 "Uuml" 220 "Yacute" 221
   "THORN" 222 "szlig" 223 "agrave" 224 "aacute" 225 "acirc" 226 "atilde" 227 "auml" 228 "aring" 229
   "aelig" 230 "ccedil" 231 "egrave" 232 "eacute" 233 "ecirc" 234 "euml" 235 "igrave" 236 "iacute" 237
   "icirc" 238 "iuml" 239 "eth" 240 "ntilde" 241 "ograve" 242 "oacute" 243 "ocirc" 244 "otilde" 245
   "ouml" 246 "divide" 247 "oslash" 248 "ugrave" 249 "uacute" 250 "ucirc" 251 "uuml" 252 "yacute" 253
   "thorn" 254 "yuml" 255 "OElig" 338 "oelig" 339 "Scaron" 352 "scaron" 353 "Yuml" 376 "fnof" 402
   "circ" 710 "tilde" 732 "Alpha" 913 "Beta" 914 "Gamma" 915 "Delta" 916 "Epsilon" 917 "Zeta" 918
   "Eta" 919 "Theta" 920 "Iota" 921 "Kappa" 922 "Lambda" 923 "Mu" 924 "Nu" 925 "Xi" 926 "Omicron" 927
   "Pi" 928 "Rho" 929 "Sigma" 931 "Tau" 932 "Upsilon" 933 "Phi" 934 "Chi" 935 "Psi" 936 "Omega" 937
   "alpha" 945 "beta" 946 "gamma" 947 "delta" 948 "epsilon" 949 "zeta" 950 "eta" 951 "theta" 952
   "iota" 953 "kappa" 954 "lambda" 955 "mu" 956 "nu" 957 "xi" 958 "omicron" 959 "pi" 960 "rho" 961
   "sigmaf" 962 "sigma" 963 "tau" 964 "upsilon" 965 "phi" 966 "chi" 967 "psi" 968 "omega" 969
   "thetasym" 977 "upsih" 978 "piv" 982 "ensp" 8194 "emsp" 8195 "thinsp" 8201 "zwnj" 8204 "zwj" 8205
   "lrm" 8206 "rlm" 8207 "ndash" 8211 "mdash" 8212 "lsquo" 8216 "rsquo" 8217 "sbquo" 8218 "ldquo" 8220
   "rdquo" 8221 "bdquo" 8222 "dagger" 8224 "Dagger" 8225 "bull" 8226 "hellip" 8230 "permil" 8240
   "prime" 8242 "Prime" 8243 "lsaquo" 8249 "rsaquo" 8250 "oline" 8254 "frasl" 8260 "euro" 8364
   "image" 8465 "weierp" 8472 "real" 8476 "trade" 8482 "alefsym" 8501 "larr" 8592 "uarr" 8593
   "rarr" 8594 "darr" 8595 "harr" 8596 "crarr" 8629 "lArr" 8656 "uArr" 8657 "rArr" 8658 "dArr" 8659
   "hArr" 8660 "forall" 8704 "part" 8706 "exist" 8707 "empty" 8709 "nabla" 8711 "isin" 8712
   "notin" 8713 "ni" 8715 "prod" 8719 "sum" 8721 "minus" 8722 "lowast" 8727 "radic" 8730 "prop" 8733
   "infin" 8734 "ang" 8736 "and" 8743 "or" 8744 "cap" 8745 "cup" 8746 "int" 8747 "there4" 8756
   "sim" 8764 "cong" 8773 "asymp" 8776 "ne" 8800 "equiv" 8801 "le" 8804 "ge" 8805 "sub" 8834 "sup" 8835
   "nsub" 8836 "sube" 8838 "supe" 8839 "oplus" 8853 "otimes" 8855 "perp" 8869 "sdot" 8901 "lceil" 8968
   "rceil" 8969 "lfloor" 8970 "rfloor" 8971 "lang" 9001 "rang" 9002 "loz" 9674 "spades" 9824
   "clubs" 9827 "hearts" 9829 "diams" 9830})

(defn scalar-value?
  "Return true when `code-point` is a non-zero Unicode scalar value."
  [code-point]
  (and (< 0 code-point 0x110000) (not (<= 0xD800 code-point 0xDFFF))))

(defn decoded-entity
  "Return the text of an entity match from `plain-text`, or the match itself when it names no scalar value."
  [[entity decimal hex named]]
  (let [code-point (cond named (get named-entities named 0)
                         decimal (parse-long decimal)
                         :else (Long/parseLong hex 16))]
    (if (scalar-value? code-point) (Character/toString (int code-point)) entity)))

(defn plain-text
  "Return `s` without HTML tags, entities, Markdown links or headings, and with collapsed whitespace.
  Block-level tags become spaces so adjacent blocks keep a word boundary."
  [s]
  (-> (str s)
      (str/replace #"(?i)</?(?:address|article|aside|blockquote|br|dd|div|dl|dt|figcaption|figure|footer|h[1-6]|header|hr|li|main|nav|ol|p|pre|section|table|td|th|tr|ul)\b[^<>]*>" " ")
      (str/replace #"</?[A-Za-z!][^<>]*>" "")
      (str/replace #"&(?:#(\d{1,7})|#[xX]([0-9a-fA-F]{1,6})|([A-Za-z][A-Za-z0-9]{1,31}));" decoded-entity)
      (str/replace #"!?\[([^\[\]]*+)\]\((?:[^()\s]++|\([^()\s]*+\))*+(?:[ \t]++\"[^\"\n]*+\")?\)" "$1")
      (str/replace #"(?m)^[ \t]*#+[ \t]*" "")
      (str/replace #"(?U)\s+" " ")
      str/trim))

(defn clipped
  "Return `s` cut to at most `n` characters, never between the halves of a surrogate pair."
  [s n]
  (if (<= (count s) n)
    s
    (str/trimr (subs s 0 (if (Character/isHighSurrogate (.charAt ^String s (dec n))) (dec n) n)))))

(defn excerpt
  "Return at most `n` characters of the plain text of `s`."
  [s n]
  (clipped (plain-text s) n))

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
               (let [title (excerpt title content-limit)
                     content (excerpt snippet content-limit)]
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
                 (let [text (excerpt snippet limit)]
                   (when (seq text) {:title (excerpt title content-limit) :url (str url) :text text}))))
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

(defn without-emphasis
  "Return `s` without Markdown asterisk emphasis around words."
  [s]
  (str/replace s #"(?<![\w*])(\*{1,3})(?=[^\s*])([^*\n]*?)(?<=[^\s*])\1(?![\w*])" "$2"))

(defn summary-answer
  "Return the plain answer text from a chat completion body, or nil when it has none."
  [completion]
  (let [text (without-emphasis (excerpt (get-in completion [:choices 0 :message :content]) answer-limit))]
    (when-not (or (str/blank? text) (= "NONE" text))
      text)))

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
  "POST `body` as JSON and return the parsed 200 response, which must fit in `max-body-bytes`."
  [service url headers body]
  (let [response (http/post url {:headers (assoc headers "content-type" "application/json")
                                 :body (json/generate-string body)
                                 :as :stream
                                 :throw false})]
    (with-open [^InputStream in (:body response)]
      (when-not (= 200 (:status response))
        (throw (failure (str service " answered HTTP " (:status response)))))
      (let [bytes (.readNBytes in (inc max-body-bytes))]
        (when (< max-body-bytes (alength bytes))
          (throw (failure (str service " answered more than " max-body-bytes " bytes"))))
        (json/parse-string (String. bytes StandardCharsets/UTF_8) true)))))

(defn search-kagi!
  [{:keys [kagi-url kagi-key]} body]
  (post-json! "Kagi" kagi-url {"authorization" (str "Bearer " kagi-key)} body))

(defn summarize!
  [{:keys [llm-url llm-model]} query sources]
  (summary-answer
   (post-json! "LLM" (str llm-url "/chat/completions") {}
               {:model llm-model :messages (summary-messages query sources) :max_tokens 300 :reasoning_effort "none"})))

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
      (let [kagi (before-deadline! deadline #(search-kagi! config (kagi-query request engine)))
            results (search-results kagi)
            wanted? (and summary (:llm-url config) (seq results))
            time-for-summary? (< (* 1000000 (:summary-min-ms config)) (- deadline (System/nanoTime)))
            sources (when (and wanted? time-for-summary?) (summary-sources summary kagi))
            answer (cond
                     (not wanted?) nil
                     (not time-for-summary?) (do (log "summary skipped: too little of the deadline left") nil)
                     (empty? sources) nil
                     :else (try (before-deadline! deadline #(summarize! config (:query request) sources))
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

(defn without-trailing-slashes
  "Return `s` without the slashes it ends with."
  [s]
  (let [end (loop [i (count s)] (if (and (pos? i) (= \/ (.charAt ^String s (dec i)))) (recur (dec i)) i))]
    (subs s 0 end)))

(defn env-config
  "Return the service configuration from environment variables and credential files."
  [env]
  (let [credential #(str/trim (slurp (str (get env "CREDENTIALS_DIRECTORY") "/" %)))]
    {:bind (get env "BIND" "127.0.0.1")
     :port (parse-long (get env "PORT" "8080"))
     :kagi-url (get env "KAGI_URL" "https://kagi.com/api/v1/search")
     :kagi-key (credential "kagi-api-key")
     :token (credential "service-token")
     :llm-url (not-empty (without-trailing-slashes (get env "LLM_URL" "")))
     :llm-model (get env "LLM_MODEL" "claude-haiku-5-5")
     :default-engine (keyword (get env "DEFAULT_ENGINE" "kagi-summary"))
     :daily-cap (parse-long (get env "DAILY_CAP" "500"))
     :exempt-addresses (set (remove str/blank? (map str/trim (str/split (get env "EXEMPT_ADDRESSES" "") #","))))
     :deadline-ms (parse-long (get env "DEADLINE_MS" "20000"))
     :summary-min-ms (parse-long (get env "SUMMARY_MIN_MS" "3000"))}))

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
