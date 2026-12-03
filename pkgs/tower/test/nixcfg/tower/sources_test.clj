(ns nixcfg.tower.sources-test
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [nixcfg.tower.derive :as derive]
   [nixcfg.tower.events :as events]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.sources :as sources]
   [org.httpkit.server :as http])
  (:import
   [java.time Instant]))

(def ^:private approval
  {:kind "approval" :submission "s1" :since "2026-12-03T10:00:00Z" :declined false :codeHash "ab12"})

(deftest ledger-leaves-out-the-outbox-and-code-hashes
  (let [attrs {:queue       {:paused nil}
               :submissions [{:id "s1" :by "casey" :state "queued" :public {:branch "b" :tip "t" :commits {:count 2}}}]
               :hosts       [{:name "addams" :hold {:since "2026-12-03T10:00:00Z" :reasons [approval]} :owed nil
                              :log [{:event "held"}]}]
               :outbox      [{:id "notice:1" :payload {:body "approve <code>" :code "k7m2p9"}}]
               :ids         ["s1"]}]
    (is (= {:queue       {:paused nil}
            :submissions [{:id "s1" :by "casey" :state "queued" :public {:branch "b" :count 2} :private nil
                              :checks nil :history []}]
            :hosts       [{:name "addams" :owed nil
                           :hold {:since "2026-12-03T10:00:00Z" :reasons [(dissoc approval :codeHash)]}}]}
           (sources/ledger attrs)))))

(deftest recorded-snapshots-hold-no-outbox-or-code
  (doseq [f (fixtures/snapshot-files)]
    (is (not-any? #(re-find % (slurp (str f))) [#"(?i)outbox" #"\"code\"" #"codeHash" #"\"token\""])
        (str f))))

(defn- with-server [handler f]
  (let [server (http/run-server handler {:ip "127.0.0.1" :port 0 :legacy-return-value? false})]
    (try (f (str "http://127.0.0.1:" (http/server-port server)))
         (finally @(http/server-stop! server)))))

(deftest source-errors-do-not-include-configured-credentials
  (with-server
    (fn [_] {:status 503})
    (fn [url]
      (let [url (str/replace url "http://" "http://name:fixture-secret@")
            raw (sources/tick! {} {:runner url :serve url :repo "/nonexistent" :runtime-dir "/nonexistent"}
                               (Instant/parse "2026-12-03T17:00:00Z"))]
        (is (= "HTTP 503" (get-in raw [:sources :serve :error])))
        (is (not (re-find #"fixture-secret" (json/generate-string raw))))))))

(deftest the-runner-keeps-its-detail-and-not-its-delivery-token
  (with-server
    (fn [_]
      {:status 200 :body (json/generate-string {:state "degraded" :detail "git push: AWS_SECRET_ACCESS_KEY=x"
                                               :current {:id "s1" :kind "land" :token "fixture-token"}
                                               :last-run {:at "2026-12-03T17:00:00Z" :exit 1
                                                          :input {:id "s0" :kind "land" :token "fixture-token"}}})})
    (fn [url]
      (let [runner (sources/runner! url)]
        (is (= ["git push: AWS_SECRET_ACCESS_KEY=x" false]
               [(:detail runner) (boolean (re-find #"fixture-token" (json/generate-string runner)))]))))))

(deftest changed-versions-do-not-make-a-malformed-ledger-current
  (let [prev (assoc (fixtures/snapshot "calm") :ledger-id "lq")
        at (Instant/parse (:at prev))]
    (with-server
      (fn [req]
        (let [{:keys [type payload]} (json/parse-string (slurp (:body req)) true)
              content? (re-find #"attributes.queue" (:select payload ""))
              ledger? (re-find #"ledger" (:predicate payload ""))]
          {:status 200
           :body (json/generate-string
                  (if content?
                    {:unexpected true}
                    {:type type :payload {:data {:projected {:rows (if ledger?
                                                                     [{:name "ledger" :spec "ledger" :version 9999}]
                                                                     [])}}}}))}))
      (fn [url]
        (let [raw (sources/tick! prev {:serve url :runner "http://127.0.0.1:9" :repo "/nonexistent"
                                       :runtime-dir "/nonexistent" :t3 "false"} at)]
          (is (= [574 {:ok? false :read-at (get-in prev [:sources :ledger :read-at])}]
                 [(get-in raw [:ledger :version]) (select-keys (get-in raw [:sources :ledger]) [:ok? :read-at])]))
          (is (= false (get-in (derive/state raw) [:sources :ledger :ok?]))))))))

(deftest a-slow-source-does-not-outlive-the-tick-budget
  (let [now (Instant/parse "2026-12-03T17:00:00Z")]
    (with-server
      (fn [_]
        (try (Thread/sleep 600) (catch InterruptedException _))
        {:status 200 :body "{\"state\":\"idle\"}"})
      (fn [url]
        (let [raw (sources/tick! {} {:runner url :serve "http://127.0.0.1:9" :repo "/nonexistent"
                                     :runtime-dir "/nonexistent" :read-timeout-ms 100 :tick-budget-ms 300} now)]
          (is (= [false nil true]
                 [(get-in raw [:sources :runner :ok?]) (:runner raw) (get-in raw [:sources :connects :ok?])])))))))

(deftest recorded-phase-history-survives-a-polling-gap
  (let [now (Instant/parse "2026-12-03T17:00:00Z")
        prev {:ledger-id "lq"
              :ledger {:submissions [{:id "s1" :runId "land-1" :state "landed"}]}
              :seen {:ledger [] :deploys [] :runs []}}]
    (with-server
      (fn [req]
        (let [{:keys [type]} (json/parse-string (slurp (:body req)) true)
              content (case type
                        "workflow.history.get" {:id "land-1" :status "succeeded"
                                                :jobs [{:steps [{:name "promoted" :status "succeeded"
                                                                 :completedAt (str now)}]}]}
                        {:projected {:rows []}})]
          {:status 200 :body (json/generate-string {:type type :payload {:data content}})}))
      (fn [url]
        (let [raw (sources/tick! prev {:serve url :runner "http://127.0.0.1:9" :repo "/nonexistent"
                                       :runtime-dir "/nonexistent"} now)]
          (is (= ["land/s1/land-1/promote"]
                 (mapv :id (events/record-events raw (derive/state raw))))))))))

(deftest a-tick-reads-the-land-queues-nixbot-probe
  (let [now  (Instant/parse "2026-12-03T17:00:00Z")
        prev {:ledger-id "lq" :seen {:ledger [] :deploys [] :runs []}}]
    (with-server
      (fn [req]
        (let [{:keys [type payload]} (json/parse-string (slurp (:body req)) true)
              rows (if (re-find #"lq-nixbot" (str (:predicate payload)))
                     [{:reachable true :at "2026-12-03T16:58:00Z"}]
                     [])]
          {:status 200 :body (json/generate-string {:type type :payload {:data {:projected {:rows rows}}}})}))
      (fn [url]
        (let [raw (sources/tick! prev {:serve url :runner "http://127.0.0.1:9" :repo "/nonexistent"
                                       :runtime-dir "/nonexistent"} now)]
          (is (= {:ok? true :as-of "2026-12-03T16:58:00Z"} (get-in (derive/state raw) [:health :nixbot]))))))))

(deftest retained-deploy-phases-are-not-limited-to-the-tail
  (let [prefix "2026-12-03T16:36:58.075Z [INF] model·method·run·deploy-quine·deploy: "
        lines  (vec (concat [(str prefix "run       r1") (str prefix "copy      started")]
                            (repeat 25 (str prefix "line      progress"))
                            [(str prefix "verify    arbitrary upstream diagnostic")]))]
    (with-server
      (fn [req]
        (let [{:keys [type payload]} (json/parse-string (slurp (:body req)) true)
              log (if-let [n (:tail payload)] (vec (take-last n lines)) lines)]
          {:status 200 :body (json/generate-string {:type type :payload {:data {:type "log" :log {:lines log}}}})}))
      (fn [url]
        (let [read-log (sources/method-log! url "deploy-quine")]
          (is (= [["copy" "started"] ["verify" "arbitrary upstream diagnostic"]]
                 (->> (derive/deploy-lines read-log "r1")
                      (filter #(contains? #{"copy" "verify"} (:label %)))
                      (mapv (juxt :label :text))))))))))

(deftest activation-journal-lines-reach-the-live-deploy
  (let [prefix "2026-12-03T16:36:58.075Z [INF] model·method·run·deploy-witt·deploy: "
        lines  (mapv #(str prefix %) ["run       r1" "copy      2.1 s"
                                      "log       stopping the following units: x.service"
                                      "log       activating the configuration..."])
        raw    {:deploys [{:model "deploy-witt" :spec "inflight" :attributes {:run {:id "r1" :target "witt"}}}]}]
    (with-server
      (fn [req]
        (let [{:keys [type]} (json/parse-string (slurp (:body req)) true)]
          {:status 200 :body (json/generate-string {:type type :payload {:data {:type "log" :log {:lines lines}}}})}))
      (fn [url]
        (let [raw (assoc raw :logs [{:model "deploy-witt" :lines (sources/method-log! url "deploy-witt")}])]
          (is (= [["run" "r1"] ["copy" "2.1 s"] ["log" "stopping the following units: x.service"]
                  ["log" "activating the configuration..."]]
                 (mapv (juxt :label :text) (:lines (first (derive/deploys raw)))))))))))

(deftest diagnostics-pass-as-the-sources-store-them
  (let [error "verify: 2 failed units, see https://name:pw@cache.example/nar; AWS_SECRET_ACCESS_KEY=x"
        label "t3 token-thread"
        run   {:id "r1" :target "witt" :outcome "failed" :error error :by {:actor "agent" :label label}}
        hold  {:reason "unknown" :run "r1" :since "2026-12-03T17:00:00Z" :note error}
        sub   {:id "s1" :by "claude" :state "rejected" :reason "Lint failed: secret=x in hosts/witt"
               :history [{:at "2026-12-03T17:00:00Z" :to "rejected" :note "lint said token=x"}]}
        queue {:paused {:reason "push-pending" :detail "remote: password=x" :by "lane" :since "2026-12-03T17:00:00Z"}}]
    (with-server
      (fn [req]
        (let [{:keys [type payload]} (json/parse-string (slurp (:body req)) true)
              rows (if (re-find #"\"run\"" (:predicate payload))
                     [{:version 1 :attributes run}]
                     [{:model "deploy-witt" :spec "hold" :version 1 :attributes {:hold hold}}])]
          {:status 200 :body (json/generate-string {:type type :payload {:data {:projected {:rows rows}}}})}))
      (fn [url]
        (let [run    (first (sources/runs! url))
              ledger (sources/ledger {:queue queue :submissions [sub] :hosts []})]
          (is (= [error label error "Lint failed: secret=x in hosts/witt" "lint said token=x" "remote: password=x"]
                 [(:error run)
                  (get-in run [:by :label])
                  (get-in (first (sources/deploys! url)) [:attributes :hold :note])
                  (get-in ledger [:submissions 0 :reason])
                  (get-in ledger [:submissions 0 :history 0 :note])
                  (get-in ledger [:queue :paused :detail])])))))))

(deftest incomplete-http-bodies-do-not-exhaust-reader-slots
  (with-server
    (fn [req]
      (http/as-channel req {:on-open #(http/send! % {:status 200 :body "{\"state\":"} false)}))
    (fn [url]
      (let [now (Instant/parse "2026-12-03T17:00:00Z")
            cfg {:runner url :serve "http://127.0.0.1:9" :repo "/nonexistent"
                 :runtime-dir "/nonexistent" :read-timeout-ms 80 :tick-budget-ms 180}
            last-tick (last (repeatedly 10 #(sources/tick! {} cfg now)))]
        (is (= [false true] [(get-in last-tick [:sources :runner :ok?])
                             (get-in last-tick [:sources :connects :ok?])]))))))

(def ^:private thread-a "0b6c1d2e-0000-4000-8000-00000000000a")

(def ^:private thread-b "0b6c1d2e-0000-4000-8000-00000000000b")

(def ^:private thread-c "0b6c1d2e-0000-4000-8000-00000000000c")

(defn- fake-t3
  "Writes an executable `t3` in `dir` that runs shell `body` and returns its path."
  [dir body]
  (let [f (fs/path dir "t3")]
    (spit (str f) (str "#!/bin/sh\n" body "\n"))
    (fs/set-posix-file-permissions f "rwx------")
    (str f)))

(defn- agent-tick [prev t3]
  (sources/tick! prev {:serve "http://127.0.0.1:9" :runner "http://127.0.0.1:9" :repo "/nonexistent"
                       :runtime-dir "/nonexistent" :t3 t3 :read-timeout-ms 200 :tick-budget-ms 1000}
                 (Instant/parse "2026-12-03T17:00:00Z")))

(defn- alive-after? [pid ms]
  (loop [n (quot ms 20)]
    (cond (not (fs/exists? (str "/proc/" pid))) false
          (zero? n) true
          :else (do (Thread/sleep 20) (recur (dec n))))))

(deftest a-hung-subprocess-is-killed-at-its-deadline
  (fs/with-temp-dir [dir {}]
    (let [pid-file (str (fs/path dir "pid"))
          t3 (fake-t3 dir (str "echo $$ > " pid-file "\nexec sleep 30"))]
      (agent-tick {:runs [{:id "r" :by {:label (str "t3 " thread-a)}}]} t3)
      (is (= false (alive-after? (str/trim (slurp pid-file)) 2000))))))

(deftest a-timed-out-thread-read-keeps-its-title-and-retries-next-tick
  (fs/with-temp-dir [dir {}]
    (let [known {:id thread-a :title "known" :url "https://t3.example/a" :read-at "2026-12-03T16:49:00Z"}
          prev  {:runs   [{:id "r1" :by {:label (str "t3 " thread-a)}} {:id "r2" :by {:label (str "t3 " thread-b)}}]
                 :agents [known]}
          hung  (agent-tick prev (fake-t3 dir "exec sleep 30"))
          read  (agent-tick hung (fake-t3 dir (str "printf '{\"thread\":{\"title\":\"thread %s\","
                                                   "\"link\":\"https://t3.example/%s\"}}' \"$3\" \"$3\"")))]
      (is (= [[[thread-a "known" "https://t3.example/a"] [thread-b nil nil]]
              [[thread-a (str "thread " thread-a)] [thread-b (str "thread " thread-b)]]]
             [(mapv (juxt :id :title :url) (:agents hung)) (mapv (juxt :id :title) (:agents read))])))))

(deftest hung-thread-reads-do-not-starve-the-others
  (fs/with-temp-dir [dir {}]
    (let [t3  (fake-t3 dir (str "case \"$3\" in *c) printf '{\"thread\":{\"title\":\"c\"}}';; *) exec sleep 30;; esac"))
          cfg {:serve "http://127.0.0.1:9" :runner "http://127.0.0.1:9" :repo "/nonexistent"
               :runtime-dir "/nonexistent" :t3 t3 :read-timeout-ms 300 :tick-budget-ms 400}
          raw {:runs (mapv #(hash-map :id % :by {:label (str "t3 " %)}) [thread-a thread-b thread-c])}
          now (Instant/parse "2026-12-03T17:00:00Z")
          raw (nth (iterate #(sources/tick! % cfg now) raw) 3)]
      (is (= "c" (:title (some #(when (= thread-c (:id %)) %) (:agents raw))))))))

(deftest unresolved-commits-are-not-branch-deploys
  (fs/with-temp-dir [dir {}]
    (let [git (fn [& args]
                (:out (apply p/shell {:dir (str dir) :out :string :err :string} "git" args)))]
      (git "init" "-b" "main")
      (git "-c" "user.email=tower@example.test" "-c" "user.name=Tower"
           "commit" "--allow-empty" "-m" "root")
      (is (string? (:error (sources/behind! (str dir) "refs/heads/main" "missing-object")))))))

(deftest a-failed-read-keeps-the-last-good-value
  (let [prev   (fixtures/snapshot "calm")
        closed "http://127.0.0.1:9"
        raw    (sources/tick! prev {:serve closed :runner closed :repo "/nonexistent" :public "/nonexistent"
                                    :runtime-dir (str (fs/create-temp-dir)) :t3 "false"}
                              (Instant/parse (:at prev)))]
    (is (= (select-keys prev [:ledger :runs :deploys :runner :main :git :inventory])
           (select-keys raw [:ledger :runs :deploys :runner :main :git :inventory])))
    (is (= {:serve  [false (get-in prev [:sources :serve :read-at])]
            :runner [false (get-in prev [:sources :runner :read-at])]}
           (update-vals (select-keys (:sources raw) [:serve :runner]) (juxt :ok? :read-at))))))
