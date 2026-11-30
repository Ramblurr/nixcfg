(load-file (str (.getParent (java.io.File. *file*)) "/../pkgs/kagi-search/kagi-search.clj"))

#_{:clj-kondo/ignore [:namespace-name-mismatch]}
(ns kagi-search.server-test
  (:require [babashka.fs :as fs]
            [babashka.http-client :as http]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing]]
            [kagi-search.server :as sut]
            [org.httpkit.server :as server])
  (:import [java.net InetAddress ServerSocket]))

(def service-script (str (.getParent (java.io.File. *file*)) "/../pkgs/kagi-search/kagi-search.clj"))

(defn free-port []
  (with-open [socket (ServerSocket. 0)] (.getLocalPort socket)))

(defn elapsed-ms [started]
  (/ (- (System/nanoTime) started) 1e6))

(defn logged
  "Return `f`'s result and what the service wrote to the root `*err*`, which its threads use."
  [f]
  (let [sink (java.io.StringWriter.)
        original (atom nil)]
    (alter-var-root #'*err* (fn [err] (reset! original err) (java.io.PrintWriter. sink true)))
    (try
      [(f) (str sink)]
      (finally (alter-var-root #'*err* (constantly @original))))))

(defn subwave-parse
  "Port of SUB/WAVE's parseSearxngResponse (controller/src/skills/web-search.ts at d03728c5)."
  [data]
  (let [infobox (first (get data "infoboxes"))
        answer (if (string? (get infobox "content")) (str/trim (get infobox "content")) "")]
    {:answer answer
     :results (->> (get data "results")
                   (keep (fn [r]
                           (let [title (if (string? (get r "title")) (str/trim (get r "title")) "")
                                 content (if (string? (get r "content")) (str/trim (get r "content")) "")
                                 content (subs content 0 (min 300 (count content)))]
                             (when (and (seq title) (seq content)) {:title title :content content}))))
                   (take 10)
                   vec)}))

(defn kagi-hit [i]
  {:t 0
   :url (str "https://example.test/" i)
   :title (str "Result &amp; <b>" i "</b>")
   :snippet (str "Snippet <em>" i "</em> about the band.")
   :time "2026-11-29T10:00:00Z"
   :thumbnail nil})

(defn kagi-body [hits]
  {:meta {:id "fixture" :node "test" :ms 12 :api_balance 9.5}
   :data {:search hits}})

(defn stub-server [respond]
  (let [port (free-port)
        requests (atom [])
        stop (server/run-server (fn [req]
                                  (let [body (some-> (:body req) slurp (json/parse-string true))]
                                    (swap! requests conj {:headers (:headers req) :body body})
                                    (respond body)))
                                {:ip "127.0.0.1" :port port :legacy-return-value? false})]
    {:url (str "http://127.0.0.1:" port) :requests requests
     :stop #(deref (server/server-stop! stop {:timeout 100}))}))

(defn json-ok [body]
  {:status 200 :headers {"content-type" "application/json"} :body (json/generate-string body)})

(defn completion [text]
  (json-ok {:id "chatcmpl-fixture" :object "chat.completion" :model "fixture"
            :choices [{:index 0 :finish_reason "stop" :message {:role "assistant" :content text}}]}))

(defn with-service
  "Run `f` with a started service and stub Kagi and LLM servers; `f` gets the stubs and origin."
  [{:keys [kagi llm config]} f]
  (let [kagi-stub (stub-server (or kagi (fn [_] (json-ok (kagi-body (map kagi-hit (range 1 13)))))))
        llm-stub (stub-server (or llm (fn [_] (completion "The band formed in 1990, per example.test."))))
        port (free-port)
        stop (sut/start! (merge {:bind "127.0.0.1" :port port
                                 :kagi-url (str (:url kagi-stub) "/api/v1/search")
                                 :kagi-key "kagi-fixture-key" :token "service-fixture-token"
                                 :llm-url (str (:url llm-stub) "/v1") :llm-model "claude-haiku-5-5"
                                 :default-engine :kagi-summary :daily-cap 100 :exempt-addresses #{}
                                 :deadline-ms 2000 :summary-min-ms 100}
                                config))]
    (try
      (f {:kagi kagi-stub :llm llm-stub :origin (str "http://127.0.0.1:" port)})
      (finally (stop) ((:stop kagi-stub)) ((:stop llm-stub))))))

(defn search [origin query-string & [headers]]
  (let [response (http/get (str origin "/search?" query-string) {:headers (or headers {}) :throw false})]
    (assoc response :json (try (json/parse-string (:body response)) (catch Exception _ nil)))))

(def bearer {"authorization" "Bearer service-fixture-token"})

(deftest kagi-results-become-plain-searxng-results
  (is (= [{:title "Result & 1" :content "Snippet 1 about the band." :url "https://example.test/1"}
          {:title "Kept" :content "Text with link" :url "https://example.test/2"}]
         (sut/search-results
          (kagi-body [(kagi-hit 1)
                      {:url "https://example.test/2" :title "Kept" :snippet "## Text with [link](https://x.test)"}
                      {:url "https://example.test/3" :title "" :snippet "untitled"}
                      {:url "https://example.test/4" :title "Empty" :snippet "<p></p>"}]))))
  (is (= 10 (count (sut/search-results (kagi-body (map kagi-hit (range 20)))))))
  (is (= 300 (count (:content (first (sut/search-results
                                      (kagi-body [{:url "u" :title "t" :snippet (apply str (repeat 400 "a"))}]))))))))

(deftest engines-shape-the-kagi-request
  (is (= {:query "q" :limit 10} (sut/kagi-query {:query "q"} (sut/engines :kagi))))
  (is (= {:query "q" :limit 10 :lens {:time_relative "week"}}
         (sut/kagi-query {:query "q" :recency "week"} (sut/engines :kagi-summary))))
  (is (= {:query "q" :limit 10 :extract {:count 3 :timeout 4}}
         (sut/kagi-query {:query "q"} (sut/engines :kagi-extract)))))

(deftest requests-are-parsed-at-the-boundary
  (is (= {:request {:query "radiohead" :recency "day" :engine :kagi}}
         (sut/search-request :kagi-summary {"q" " radiohead " "format" "json" "time_range" "day" "engines" "kagi"})))
  (is (= {:request {:query "x" :recency nil :engine :kagi-summary}}
         (sut/search-request :kagi-summary {"q" "x" "format" "json"})))
  (is (= [{:error "q is required"}
          {:error "unknown engine; use one of kagi, kagi-summary, kagi-extract"}
          {:error "name one engine"}
          {:error "time_range must be day, week or month"}
          {:error "only format=json is supported"}]
         (map #(sut/search-request :kagi %)
              [{"q" " "} {"q" "x" "engines" "google"} {"q" "x" "engines" "kagi,kagi-extract"}
               {"q" "x" "time_range" "year"} {"q" "x" "format" "html"}]))))

(deftest callers-are-identified-by-token-or-proxied-address
  (is (= [{:token "abc" :client "10.0.0.5"}
          {:token "qs" :client "10.9.4.17"}
          {:token nil :client "10.0.0.5"}]
         [(sut/caller {:headers {"authorization" "Bearer abc"} :remote-addr "10.0.0.5"} {})
          (sut/caller {:headers {"x-forwarded-for" "1.2.3.4, 10.9.4.17"} :remote-addr "127.0.0.1"} {"token" "qs"})
          (sut/caller {:headers {"x-forwarded-for" "10.9.4.17"} :remote-addr "10.0.0.5"} {})]))
  (let [config {:token "secret" :exempt-addresses #{"10.9.4.17"}}]
    (is (= [true true false false]
           (map #(sut/authorized? config %)
                [{:token "secret" :client "1.1.1.1"} {:token nil :client "10.9.4.17"}
                 {:token "secreT" :client "1.1.1.1"} {:token nil :client "1.1.1.1"}])))))

(deftest the-counter-caps-calls-per-day
  (let [today (java.time.LocalDate/parse "2026-11-30")
        tomorrow (.plusDays today 1)]
    (is (= [{:day today :calls 1 :allowed true}
            {:day today :calls 2 :allowed false}
            {:day tomorrow :calls 1 :allowed true}]
           [(sut/spent {:day nil :calls 0} today 2)
            (sut/spent {:day today :calls 2} today 2)
            (sut/spent {:day today :calls 2} tomorrow 2)]))))

(deftest summary-engine-answers-in-the-first-infobox
  (with-service {}
    (fn [{:keys [kagi llm origin]}]
      (let [{:keys [status json]} (search origin "q=the+band&format=json&time_range=month" bearer)
            kagi-request (first @(:requests kagi))
            llm-request (first @(:requests llm))]
        (is (= 200 status))
        (is (= {:answer "The band formed in 1990, per example.test."
                :results (mapv #(hash-map :title (str "Result & " %) :content (str "Snippet " % " about the band."))
                               (range 1 11))}
               (subwave-parse json)))
        (is (= {:body {:query "the band" :limit 10 :lens {:time_relative "month"}}
                :authorization "Bearer kagi-fixture-key"}
               {:body (:body kagi-request) :authorization (get-in kagi-request [:headers "authorization"])}))
        (is (= ["claude-haiku-5-5" "none"] ((juxt :model :reasoning_effort) (:body llm-request))))
        (is (str/includes? (get-in llm-request [:body :messages 1 :content]) "[5] Result & 5 (https://example.test/5)"))
        (is (not (str/includes? (str llm-request) "kagi-fixture-key")))))))

(deftest raw-and-extract-engines-differ-only-in-summary-source
  (with-service {:kagi (fn [_] (json-ok (kagi-body [(assoc (kagi-hit 1) :snippet "# Page\n\nFull page text about the band.")])))}
    (fn [{:keys [kagi llm origin]}]
      (is (= {:answer "" :results [{:title "Result & 1" :content "Page Full page text about the band."}]}
             (subwave-parse (:json (search origin "q=x&engines=kagi" {"authorization" "bearer service-fixture-token"})))))
      (is (empty? @(:requests llm)))
      (search origin "q=x&engines=kagi-extract&token=service-fixture-token")
      (is (= {:count 3 :timeout 4} (get-in (last @(:requests kagi)) [:body :extract])))
      (is (str/includes? (get-in (first @(:requests llm)) [:body :messages 1 :content]) "Page Full page text about the band.")))))

(deftest access-needs-the-token-or-an-exempt-address
  (with-service {}
    (fn [{:keys [kagi origin]}]
      (is (= [401 401 401 400 200]
             (map :status [(search origin "q=x")
                           (search origin "q=x&token=wrong")
                           (search origin "q=x" {"authorization" "Bearer wrong"})
                           (search origin "q=x&engines=nope" bearer)
                           (search origin "q=x&token=service-fixture-token")])))
      (is (not (str/includes? (:body (search origin "q=x&token=wrong")) "service-fixture-token")))
      (is (= 1 (count @(:requests kagi))))))
  (with-service {:config {:exempt-addresses #{"10.9.4.17"}}}
    (fn [{:keys [origin]}]
      (is (= [200 401]
             (map :status [(search origin "q=x" {"x-forwarded-for" "10.9.4.17"})
                           (search origin "q=x" {"x-forwarded-for" "10.9.4.18"})])))))
  (with-service {:config {:exempt-addresses #{"127.0.0.1"}}}
    (fn [{:keys [origin]}]
      (is (= 200 (:status (search origin "q=x")))))))

(deftest over-the-cap-returns-empty-results
  (with-service {:config {:daily-cap 2}}
    (fn [{:keys [kagi origin]}]
      (let [statuses-and-counts (mapv (fn [_]
                                        (let [{:keys [status json]} (search origin "q=x&engines=kagi" bearer)]
                                          [status (count (get json "results"))]))
                                      (range 3))]
        (is (= [[200 10] [200 10] [200 0]] statuses-and-counts))
        (is (= 2 (count @(:requests kagi))))))))

(deftest a-failed-or-late-summary-keeps-the-results
  (doseq [[label llm config] [["late" (fn [_] (try (Thread/sleep 1000) (catch InterruptedException _)) (completion "too late")) {:deadline-ms 500}]
                              ["error" (fn [_] {:status 500 :body "boom"}) {}]
                              ["declined" (fn [_] (completion "NONE")) {}]
                              ["unconfigured" nil {:llm-url nil}]]]
    (testing label
      (with-service {:llm llm :config config}
        (fn [{:keys [origin]}]
          (let [started (System/nanoTime)
                {:keys [status json]} (search origin "q=x" bearer)]
            (is (= [200 "" 10 []] [status (:answer (subwave-parse json)) (count (get json "results")) (get json "infoboxes")]))
            (is (< (elapsed-ms started) 1500))))))))

(deftest summaries-are-plain-text-and-none-means-no-answer
  (doseq [[reply answer] [["*Hounds of Love* came out in 1985, per **Wikipedia** and Discogs."
                           "Hounds of Love came out in 1985, per Wikipedia and Discogs."]
                          ["The Roygbiv sample is listed on ***WhoSampled***."
                           "The Roygbiv sample is listed on WhoSampled."]
                          ["*NSYNC and *Hounds of Love*." "*NSYNC and Hounds of Love."]
                          ["Keep `__init__`, _Roygbiv_ and __Discogs__ as written."
                           "Keep `__init__`, _Roygbiv_ and __Discogs__ as written."]
                          ["Keep snake_case_names, 5 * 3 * 2 and *NSYNC as written."
                           "Keep snake_case_names, 5 * 3 * 2 and *NSYNC as written."]
                          ["NONE" ""]
                          ["**NONE**" ""]
                          ["" ""]]]
    (testing reply
      (with-service {:llm (fn [_] (completion reply))}
        (fn [{:keys [origin]}]
          (is (= answer (:answer (subwave-parse (:json (search origin "q=x" bearer)))))))))))

(deftest the-summary-gets-only-what-is-left-of-the-deadline
  (with-service {:kagi (fn [_] (Thread/sleep 300) (json-ok (kagi-body (map kagi-hit (range 1 13)))))
                 :llm (fn [_] (try (Thread/sleep 1000) (catch InterruptedException _)) (completion "too late"))
                 :config {:deadline-ms 500}}
    (fn [{:keys [origin]}]
      (let [started (System/nanoTime)
            {:keys [status json]} (search origin "q=x" bearer)]
        (is (= [200 "" 10] [status (:answer (subwave-parse json)) (count (get json "results"))]))
        (is (< (elapsed-ms started) 800))))))

(deftest no-summary-starts-when-too-little-of-the-deadline-is-left
  (with-service {:kagi (fn [_] (Thread/sleep 300) (json-ok (kagi-body (map kagi-hit (range 1 13)))))
                 :config {:deadline-ms 1000 :summary-min-ms 800}}
    (fn [{:keys [llm origin]}]
      (let [{:keys [status json]} (search origin "q=x" bearer)]
        (is (= [200 "" 10 0]
               [status (:answer (subwave-parse json)) (count (get json "results")) (count @(:requests llm))]))))))

(deftest an-oversized-kagi-body-is-a-bad-gateway
  (with-service {:kagi (fn [_] (json-ok (kagi-body [{:url "u" :title "t"
                                                     :snippet (apply str (repeat (inc sut/max-body-bytes) "a"))}])))}
    (fn [{:keys [origin]}]
      (is (= [502 {"error" "search backend failed"}] ((juxt :status :json) (search origin "q=x" bearer)))))))

(defn stalling-server
  "Start a server that answers one request with headers and one body byte, then
  stalls; :hung-up delivers when the client closes the connection."
  []
  (let [socket (ServerSocket. 0 1 (InetAddress/getLoopbackAddress))
        hung-up (promise)]
    (future
      (with-open [connection (.accept socket)]
        (doto (.getOutputStream connection)
          (.write (.getBytes "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 64\r\n\r\n{"))
          .flush)
        (.setSoTimeout connection 5000)
        (let [in (.getInputStream connection)]
          (try (while (not= -1 (.read in))) (catch java.io.IOException _)))
        (deliver hung-up (System/nanoTime))))
    {:url (str "http://127.0.0.1:" (.getLocalPort socket)) :hung-up hung-up :stop #(.close socket)}))

(deftest a-stalled-kagi-body-ends-at-the-deadline
  (let [{:keys [url hung-up stop]} (stalling-server)]
    (try
      (with-service {:config {:kagi-url url :deadline-ms 400}}
        (fn [{:keys [origin]}]
          (let [started (System/nanoTime)
                {:keys [status json]} (search origin "q=x" bearer)]
            (is (= [502 {"error" "search backend failed"}] [status json]))
            (is (< (elapsed-ms started) 800))
            (is (< (/ (- (deref hung-up 2000 Long/MAX_VALUE) started) 1e6) 1000)))))
      (finally (stop)))))

(deftest entities-and-block-tags-become-plain-text
  (with-service {:kagi (fn [_] (json-ok (kagi-body [{:url "https://example.test/1"
                                                     :title "Caf&#233; Tacvba&rsquo;s &ldquo;Re&rdquo; &amp;lt;b&amp;gt; &Ntilde;andu&nbsp;&nbsp;&thorn;&Omega;&euro;"
                                                     :snippet "<h2>Album</h2><p>Released 1994</p><ul><li>Ingrata</li><li>Las&#x20;Flores</li></ul>Line<br>break &mdash; more&hellip; &bogus; &#0; &#xD800; &#57343; &#x110000;"}])))}
    (fn [{:keys [origin]}]
      (is (= {:answer "The band formed in 1990, per example.test."
              :results [{:title "Caf\u00e9 Tacvba\u2019s \u201cRe\u201d &lt;b&gt; \u00d1andu \u00fe\u03a9\u20ac"
                         :content "Album Released 1994 Ingrata Las Flores Line break \u2014 more\u2026 &bogus; &#0; &#xD800; &#57343; &#x110000;"}]}
             (subwave-parse (:json (search origin "q=x" bearer))))))))

(deftest plain-text-keeps-literal-angles-link-text-and-whole-characters
  (with-service {:kagi (fn [_] (json-ok (kagi-body [{:url "https://example.test/1"
                                                     :title (str (apply str (repeat 299 "a")) "\uD83C\uDFB5")
                                                     :snippet "Albums released < 2000: A, B and C. [Listen](https://example.test/listen \"Official recording\") from 1994, [Album](https://en.wikipedia.org/wiki/Album_(band)) info."}
                                                    {:url "https://example.test/2"
                                                     :title "Cover"
                                                     :snippet (str "![cover](https://img.example.test/" (apply str (repeat 1500 "x")) ") Released in 1994 on Elektra.")}])))}
    (fn [{:keys [origin]}]
      (is (= [{:title (apply str (repeat 299 "a")) :content "Albums released < 2000: A, B and C. Listen from 1994, Album info."}
              {:title "Cover" :content "cover Released in 1994 on Elektra."}]
             (:results (subwave-parse (:json (search origin "q=x&engines=kagi" bearer)))))))))

(deftest pathological-markup-is-normalized-in-linear-time
  (let [blank-lines (apply str (repeat 65536 "\n"))
        open-tags (apply str (repeat 20000 "<a"))
        open-brackets (apply str (repeat 20000 "["))
        open-links (apply str (repeat 20000 "[x]("))
        open-titles (apply str (repeat 20000 "[x](u \""))]
    (with-service {:kagi (fn [_] (json-ok (kagi-body [{:url "https://example.test/1"
                                                       :title "Edge cases"
                                                       :snippet (str "Start" blank-lines "# Heading " open-tags " " open-brackets " " open-links " " open-titles " end")}])))
                   :llm (fn [_] (completion "Edge cases are covered, per example.test."))}
      (fn [{:keys [origin]}]
        (let [started (System/nanoTime)
              response (search origin "q=x&engines=kagi-extract" bearer)
              elapsed-ms (quot (- (System/nanoTime) started) 1000000)]
          (is (= 200 (:status response)))
          (is (< elapsed-ms 2000) (str "took " elapsed-ms " ms")))))))

(deftest a-link-title-does-not-run-across-lines
  (with-service {:kagi (fn [_] (json-ok (kagi-body [{:url "https://example.test/1"
                                                     :title "Code spans"
                                                     :snippet "A malformed title starts with `[x](u \"`\n\nKeep this paragraph.\n\nThe closing delimiters are `\")`."}])))}
    (fn [{:keys [origin]}]
      (is (= "A malformed title starts with `[x](u \"` Keep this paragraph. The closing delimiters are `\")`."
             (-> (search origin "q=x&engines=kagi" bearer) :json subwave-parse :results first :content))))))

(deftest malformed-credentials-stop-startup-without-printing-them
  (let [credentials (fs/create-temp-dir)]
    (try
      (spit (str (fs/path credentials "kagi-api-key")) "kagi-first-line\nkagi-second-line\n")
      (spit (str (fs/path credentials "service-token")) "token with spaces")
      (let [running (process/process {:out :string :err :string
                                      :extra-env {"CREDENTIALS_DIRECTORY" (str credentials)
                                                  "PORT" (str (free-port))}}
                                     "bb" service-script)
            {:keys [exit err]} (deref running 10000 nil)]
        (when-not exit (process/destroy-tree running))
        (is (= [2 ["kagi-api-key credential must be one line of visible ASCII characters"
                   "service-token credential must be one line of visible ASCII characters"]]
               [exit (str/split-lines (str err))])))
      (finally (fs/delete-tree credentials)))))

(deftest failures-are-logged-without-their-messages
  (doseq [[label options line] [["unparsable Kagi body"
                                 {:kagi (fn [_] {:status 200 :headers {"content-type" "application/json"}
                                                 :body "Kagi echoed the-private-query"})}
                                 "search failed: com.fasterxml.jackson.core.JsonParseException"]
                                ["header the client rejects"
                                 {:config {:kagi-key "kagi-private\nkey"}}
                                 "search failed: java.lang.IllegalArgumentException"]]]
    (testing label
      (let [[status log] (logged #(with-service options
                                    (fn [{:keys [origin]}] (:status (search origin "q=the-private-query" bearer)))))]
        (is (= [502 [line]] [status (str/split-lines log)]))))))

(deftest kagi-failure-is-a-bad-gateway
  (with-service {:kagi (fn [_] {:status 401 :headers {"content-type" "application/json"}
                                :body (json/generate-string {:error [{:code 1 :message "bad key"}]})})}
    (fn [{:keys [origin]}]
      (let [{:keys [status json]} (search origin "q=x" bearer)]
        (is (= [502 {"error" "search backend failed"}] [status json]))))))

(deftest only-search-and-health-are-served
  (with-service {}
    (fn [{:keys [origin]}]
      (is (= [200 404 405]
             (map :status [(http/get (str origin "/healthz") {:throw false})
                           (http/get (str origin "/") {:throw false})
                           (http/post (str origin "/search?q=x") {:headers bearer :throw false})]))))))

(when (= *file* (System/getProperty "babashka.file"))
  (let [{:keys [fail error]} (run-tests 'kagi-search.server-test)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
