(ns nixcfg.tower.sources
  "Reads the fleet's sources: Swamp serve over its HTTP read route, the land runner, git, the host
  inventory, Prometheus, T3 and the deploy connect files. Each read returns plain data that survives a
  JSON round trip. The ledger's outbox and approval code hashes never leave serve."
  (:require
   [babashka.fs :as fs]
   [babashka.http-client :as http]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [nixcfg.tower.derive :as derive])
  (:import
   [java.net URI]
   [java.time Duration Instant]
   [java.util.concurrent Semaphore]))

(def ^:private timeout-ms 5000)
(def ^:private ^:dynamic *read-timeout-ms* timeout-ms)
(def ^:private ^:dynamic *deadline* Long/MAX_VALUE)
(def ^:private read-slots (Semaphore. 8))

(defn- remaining-ms []
  (min *read-timeout-ms* (max 0 (quot (- *deadline* (System/nanoTime)) 1000000))))

(defn- shell! [cmd args]
  (let [ms (remaining-ms)]
    (when-not (pos? ms) (throw (ex-info "source read timed out" {})))
    (apply p/shell {:out :string :err :discard :continue true}
           "timeout" "--signal=KILL" (str (/ (double ms) 1000) "s") cmd args)))

(def intervals
  "The least time between two reads of each source that has no change signal, in seconds."
  {:sweeps 30 :nixbot 30 :builds 15 :boots 60 :agents 600})

(defn- elapsed-ms [start] (quot (- (System/nanoTime) start) 1000000))

(defn- now-text [] (str (Instant/now)))

(def ^:private client
  "Serve answers 400 to the HTTP/2 upgrade the default client asks for."
  (delay (http/client {:version :http1.1 :connect-timeout timeout-ms})))

(defn- public-url [s]
  (when (string? s)
    (try
      (let [u (URI. s)]
        (when (and (#{"http" "https"} (.getScheme u)) (.getHost u) (nil? (.getRawUserInfo u)))
          (str (.getScheme u) "://" (.getRawAuthority u) (.getRawPath u))))
      (catch Exception _ nil))))

(defn- read-json! [body limit]
  (let [bytes (.readNBytes body (inc limit))]
    (when (> (alength bytes) limit)
      (throw (ex-info "source reply too large" {})))
    (json/parse-string (String. bytes "UTF-8") true)))

(defn- http-json!
  "Sends `req` and returns its JSON body with keyword keys. Throws on a status other than 200."
  [req]
  (let [ms (remaining-ms)]
    (when-not (pos? ms) (throw (ex-info "source read timed out" {})))
    (let [{:keys [status body]} (http/request (merge {:client @client :timeout ms :as :stream :throw false} req))]
      (with-open [body body]
        (when-not (= 200 status)
          (throw (ex-info "unexpected HTTP status" {:http-status status})))
        (read-json! body (* 4 1024 1024))))))

(defn request!
  "Sends one request of `type` with `payload` to serve at `url` and returns its data. Throws with the
  request type when Serve refuses it."
  [url type payload]
  (let [reply (http-json! {:method :post :uri (str url "/api/v1/request")
                           :body   (json/generate-string {:type type :id "tower" :payload payload})})]
    (let [data (get-in reply [:payload :data])]
      (when-not (and (= type (:type reply)) (map? data))
        (throw (ex-info (str "invalid Serve reply for " type) {:type type})))
      data)))

(defn- rows! [url predicate select]
  (let [rows (get-in (request! url "data.query" {:predicate predicate :select select}) [:projected :rows])]
    (when-not (vector? rows)
      (throw (ex-info "missing query rows" {})))
    rows))

(defn ledger-model-id!
  "Returns the id of the land-queue definition. Workflows make other models of that name, so tower reads
  the ledger by this id."
  [url]
  (let [id (:modelId (request! url "data.list" {:modelIdOrName "land-queue"}))]
    (when-not (and (string? id) (not (str/blank? id)))
      (throw (ex-info "missing ledger model id" {})))
    id))

(defn- deploy-predicate [specs]
  (str "modelType == \"@ramblurr/fleet-deploy\" && specName in " (json/generate-string specs)))

(def ^:private version-select
  "{\"model\": modelName, \"name\": name, \"spec\": specName, \"version\": version}")

(defn versions!
  "Returns the version of the ledger and of each newest deploy record. Two queries: serve scans every
  record for a predicate joined with `||`, ten times slower."
  [url ledger-id]
  (->> (concat (rows! url (str "modelId == \"" ledger-id "\" && name == \"ledger\"") version-select)
               (rows! url (deploy-predicate ["inflight" "hold" "run"]) version-select))
       (sort-by (juxt :model :spec :name))
       vec))

(defn- side [s] (some-> s (select-keys [:branch]) (assoc :count (get-in s [:commits :count]))))

(defn- submission [s]
  (-> (select-keys s [:id :by :kind :state :submittedAt :finishedAt :runId :attempts :candidateBranch
                      :history :checks :landed :reason])
      (update :history #(mapv (fn [h] (select-keys h [:at :from :to :note])) %))
      (update :checks #(some-> % (select-keys [:kind :build :url]) (update :url public-url)))
      (assoc :public (side (:public s)) :private (side (:private s)))))

(defn ledger
  "Returns the parts of ledger attributes `attrs` that tower uses, without approval code hashes."
  [{:keys [queue submissions hosts]}]
  {:queue       (cond-> (select-keys queue [:paused :intent :public :private])
                  (:paused queue) (update :paused select-keys [:reason :detail :by :since]))
   :submissions (mapv submission submissions)
   :hosts       (walk/postwalk #(if (map? %) (dissoc % :codeHash) %)
                               (mapv #(select-keys % [:name :hold :owed]) hosts))})

(defn ledger!
  "Reads the ledger at its newest version. Serve sends only the queue, submissions and hosts."
  [url ledger-id]
  (let [[row] (rows! url (str "modelId == \"" ledger-id "\" && name == \"ledger\"")
                     (str "{\"version\": version, \"queue\": attributes.queue, "
                          "\"submissions\": attributes.submissions, \"hosts\": attributes.hosts}"))]
    (when-not (and (number? (:version row)) (map? (:queue row))
                   (vector? (:submissions row)) (vector? (:hosts row)))
      (throw (ex-info "missing ledger fields" {})))
    (assoc (ledger row) :version (:version row))))

(defn- actor [by] (some-> by (select-keys [:actor :label])))

(defn- public-deploy [{:keys [spec] :as row}]
  (update row :attributes
          (fn [{:keys [run hold released]}]
            (case spec
              "inflight" {:run (some-> run (select-keys [:id :machine :target :action :reached :startedAt :by])
                                       (update :by actor))}
              "hold" {:hold (some-> hold (select-keys [:reason :run :since :note]))
                      :released (some-> released (select-keys [:at :by :reason :was])
                                        (update :by actor)
                                        (update :was select-keys [:run]))}))))

(defn deploys!
  "Reads the newest inflight and hold record of every deploy definition."
  [url]
  (mapv public-deploy
        (rows! url (deploy-predicate ["inflight" "hold"])
               "{\"model\": modelName, \"spec\": specName, \"version\": version, \"attributes\": attributes}")))

(defn- run-summary [attrs]
  (-> attrs
      (select-keys [:id :target :machine :kind :action :by :startedAt :finishedAt :reached :outcome :collected
                    :amended :error])
      (update :by actor)
      (assoc :sha (get-in attrs [:revision :sha])
             :rebootPending (get-in attrs [:checks :rebootPending])
             :bootId (get-in attrs [:systems :before :bootId])
             :afterBootId (get-in attrs [:systems :after :bootId]))))

(defn runs!
  "Reads every kept version of every deploy run record, each as the fields tower uses."
  [url]
  (->> (rows! url (str "modelType == \"@ramblurr/fleet-deploy\" && specName == \"run\" "
                       "&& (isLatest || !isLatest)")
              "{\"version\": version, \"attributes\": attributes}")
       (map #(assoc (run-summary (:attributes %)) :version (:version %)))
       (sort-by (juxt :id :version))
       vec))

(defn land-run!
  "Reads land workflow run `run-id` with the status and times of each step."
  [url run-id]
  (let [run (request! url "workflow.history.get" {:workflowIdOrName run-id :exactRun true})]
    (when-not (and (= run-id (:id run)) (string? (:status run)) (vector? (:jobs run)))
      (throw (ex-info "invalid workflow run" {})))
    (-> (select-keys run [:id :status :startedAt :completedAt])
        (assoc :steps (vec (for [job (:jobs run) step (:steps job)]
                             (-> (select-keys step [:name :status :startedAt :completedAt])
                                 (assoc :artifacts (mapv :name (:dataArtifacts step))))))))))

(defn sweeps!
  "Reads the newest runs of the fleet-deploy-collect workflow, newest first."
  [url n]
  (->> (:results (request! url "workflow.history.search" {:workflow "fleet-deploy-collect"}))
       (sort-by :startedAt #(compare %2 %1))
       (take n)
       (mapv #(select-keys % [:runId :status :startedAt :completedAt]))))

(defn method-log!
  "Reads the retained log of the newest method run of definition `model`."
  [url model]
  (let [data (request! url "model.method.history.logs" {:outputIdOrModelName model})]
    (case (:type data)
      "log" (let [lines (get-in data [:log :lines])]
              (when-not (and (vector? lines) (every? string? lines))
                (throw (ex-info "missing method log lines" {})))
              lines)
      ("empty_log" "no_log_file") []
      (throw (ex-info "invalid method log" {})))))

(defn nixbot!
  "Reads the newest probe of nixbot by the land queue's `lq-nixbot` definition: whether nixbot answered,
  and when."
  [url]
  (let [[probe] (rows! url "modelName == \"lq-nixbot\" && specName == \"probe\""
                       "{\"reachable\": attributes.reachable, \"at\": attributes.at}")]
    (when (and probe (not (and (boolean? (:reachable probe)) (string? (:at probe)))))
      (throw (ex-info "invalid nixbot probe" {})))
    probe))

(defn runner!
  "Reads the land runner's status."
  [url]
  (let [s (http-json! {:method :get :uri (str url "/status")})]
    (when-not (string? (:state s))
      (throw (ex-info "missing runner state" {})))
    (-> (select-keys s [:state :detail :held? :generation])
        (assoc :current (some-> (:current s) (select-keys [:id :kind])))
        (assoc :lastRun (some-> (:last-run s) (select-keys [:at :exit]) (assoc :id (get-in s [:last-run :input :id])))))))

(defn- git! [repo & args]
  (let [{:keys [exit out]} (shell! "git" (into ["-C" repo] args))]
    (when-not (zero? exit) (throw (ex-info "git read failed" {:exit exit})))
    (str/trim out)))

(defn main!
  "Reads private main in `repo` and the public commit its flake.lock pins."
  [repo]
  (let [main (git! repo "rev-parse" "--verify" "refs/heads/main^{commit}")
        lock (json/parse-string (git! repo "show" (str main ":flake.lock")) true)]
    {:main main :pin (get-in lock [:nodes :nixcfg :locked :rev])}))

(def behind-cap 200)

(defn behind!
  "Reads, for deployed commit `sha`, whether main contains it and the private main commits after it, at
  most `behind-cap` of them."
  [repo main sha]
  (let [{:keys [exit]} (shell! "git" ["-C" repo "merge-base" "--is-ancestor" sha main])]
    (case exit
      0 (let [revs (str/split-lines (git! repo "rev-list" (str "--max-count=" (inc behind-cap)) (str sha ".." main)))]
          {:sha sha :ancestor? true :revs (vec (take behind-cap revs)) :truncated? (> (count revs) behind-cap)})
      1 {:sha sha :ancestor? false :revs []}
      {:sha sha :error "git ancestry unavailable"})))

(defn inventory!
  "Evaluates the hosts and guests of the public repository in `public` at commit `rev`."
  [public rev]
  (let [{:keys [exit out]}
        (shell! "nix" ["eval" "--json" (str "git+file://" public "?rev=" rev "#lib.nixcfg")
                       "--apply" "x: { hosts = builtins.attrNames x.hosts; guestHosts = x.guestHosts; }"])]
    (when-not (zero? exit) (throw (ex-info "nix eval failed" {:exit exit})))
    (let [{:keys [hosts guestHosts]} (json/parse-string out true)]
      {:rev    rev
       :hosts  (vec (sort hosts))
       :guests (vec (sort-by :name (for [[g h] guestHosts] {:name (name g) :host h})))})))

(def ^:private boot-query
  "node_boot_time_seconds * on(instance) group_left(nodename) node_uname_info")

(defn boots!
  "Reads from Prometheus at `url` when each host that exports node_boot_time_seconds last booted."
  [url]
  (let [reply (http-json! {:method :get :uri (str url "/api/v1/query") :query-params {"query" boot-query}})]
    (->> (get-in reply [:data :result])
         (mapv (fn [{:keys [metric value]}]
                 {:host (:nodename metric)
                  :at   (str (Instant/ofEpochSecond (long (parse-double (second value)))))}))
         (sort-by :host)
         vec)))

(defn agent!
  "Reads the title and link of T3 thread `id`."
  [t3 id]
  (let [{:keys [exit out]} (shell! t3 ["thread" "show" id "--messages" "0" "--json"])]
    (when-not (zero? exit) (throw (ex-info "t3 thread read failed" {:exit exit})))
    (let [thread (:thread (json/parse-string out true))]
      {:id id :title (:title thread) :url (public-url (:link thread))})))

(defn builds!
  "Reads the newest nixbot builds of `repo` with `nixbot-cli`, newest first, each with the branch it
  built."
  [nixbot-cli repo]
  (let [{:keys [exit out]} (shell! nixbot-cli ["builds" "-R" repo "--limit" "30" "--json"])]
    (when-not (zero? exit) (throw (ex-info "nixbot builds read failed" {:exit exit})))
    (let [items (:items (json/parse-string out true))]
      (when-not (vector? items) (throw (ex-info "invalid nixbot builds" {})))
      (mapv #(select-keys % [:number :status :branch]) items))))

(defn links
  "Returns the URL prefixes tower links builds and queue branches with, from settings `config`."
  [{:keys [nixbot github]}]
  (cond-> {}
    (:url nixbot)     (assoc :nixbot (str (:url nixbot) "/repos/" (:repo nixbot) "/builds/"))
    (:public github)  (assoc :public (str "https://github.com/" (:public github) "/tree/"))
    (:private github) (assoc :private (str "https://github.com/" (:private github) "/tree/"))))

(defn- alive? [pid] (fs/exists? (str "/proc/" pid)))

(defn connects!
  "Reads the connect files of deploys that wait to reach a machine, with whether each process lives."
  [runtime-dir]
  (let [dir (fs/path runtime-dir "nixcfg-deploy")]
    (if (fs/directory? dir)
      (vec (for [f (sort (fs/glob dir "connect-*.json"))
                 :let [pid (second (re-find #"connect-(\d+)\.json$" (str f)))
                       c   (when (fs/regular-file? f {:nofollow-links true})
                             (try (with-open [in (io/input-stream (str f))]
                                    (let [data (read-json! in 8192)]
                                      (when-not (and (map? data) (string? (:machine data)) (string? (:since data)))
                                        (throw (ex-info "invalid connect record" {})))
                                      data))
                                  (catch java.io.FileNotFoundException e
                                    (when (fs/exists? f) (throw e)))))]
                 :when c]
             (-> (select-keys c [:machine :alias :by :action :since])
                 (assoc :pid (parse-long pid) :alive? (alive? pid)))))
      [])))

(defn- attempt
  "Runs `f` and returns `[value status]`, where status records when it ran and how it ended."
  [f]
  (let [start (System/nanoTime)
        ms    (remaining-ms)
        fail  (fn [error] [::failed {:ok? false :error error :ms (elapsed-ms start)}])]
    (if (pos? ms)
      (let [task (future
                   (if (.tryAcquire read-slots)
                     (try
                       [(f) {:ok? true :read-at (now-text) :error nil :ms (elapsed-ms start)}]
                       (catch Exception e
                         (fail (if-let [status (:http-status (ex-data e))]
                                 (str "HTTP " status)
                                 "source read failed")))
                       (finally (.release read-slots)))
                     (fail "source readers busy")))]
        (try (deref task ms (fail "source read timed out"))
             (finally (when-not (realized? task) (future-cancel task)))))
      (fail "source read budget exhausted"))))

(defn- older-than? [read-at seconds now]
  (or (nil? read-at)
      (.isAfter now (.plus (Instant/parse read-at) (Duration/ofSeconds seconds)))))

(defn- read-source
  "Reads source `k` with `f` into `raw`. On failure the last good value stays, with its read time, and
  the status records the error."
  [raw k f]
  (let [[v status] (attempt f)]
    (cond-> (assoc-in raw [:sources k] (merge (get-in raw [:sources k]) status))
      (not= ::failed v) (assoc k v))))

(defn- t3-ids [raw]
  (->> (concat (map :by (:runs raw))
               (map #(get-in % [:attributes :run :by]) (:deploys raw))
               (map :by (get-in raw [:ledger :submissions])))
       (keep #(derive/thread-id (if (map? %) (:label %) %)))
       distinct))

(defn- read-agents
  "Reads each T3 thread a deployer label names, once when first seen and again every ten minutes. A
  thread that cannot be read keeps what tower last knew of it and stays due. Due threads are tried least
  recently tried first, so threads whose reads hang cannot starve the rest."
  [raw t3 now]
  (let [known (into {} (map (juxt :id identity)) (:agents raw))
        due   (->> (t3-ids raw)
                   (filter #(older-than? (get-in known [% :read-at]) (:agents intervals) now))
                   (sort-by #(some-> (get-in known [% :tried-at]) Instant/parse)))]
    (reduce (fn [raw id]
              (if-not (pos? (remaining-ms))
                (reduced raw)
                (let [[v status] (attempt #(agent! t3 id))
                      entry      (cond-> (assoc (get known id {:id id}) :tried-at (str now))
                                   (not= ::failed v) (merge v {:read-at (str now)}))]
                  (-> raw
                      (update-in [:sources :t3] merge status)
                      (update :agents #(->> (remove (comp #{id} :id) %) (cons entry) (sort-by :id) vec))))))
            raw due)))

(defn- read-part
  "Reads serve part `k` with `f` when its `versions` differ from those of its last good read."
  [raw k versions f]
  (if (= versions (get-in raw [:seen k]))
    (assoc-in raw [:sources k] (get-in raw [:sources :serve]))
    (let [raw (read-source raw k f)]
      (cond-> raw (get-in raw [:sources k :ok?]) (assoc-in [:seen k] versions)))))

(defn- unavailable [raw k dependency]
  (update-in raw [:sources k] merge {:ok? false :error (str (name dependency) " unavailable")}))

(defn- read-serve
  "Reads serve: the versions every tick, then each part whose versions moved."
  [raw {:keys [serve]}]
  (let [raw (if (:ledger-id raw) raw (read-source raw :ledger-id #(ledger-model-id! serve)))]
    (if-let [ledger-id (:ledger-id raw)]
      (let [[versions status] (attempt #(versions! serve ledger-id))
            raw               (update-in raw [:sources :serve] merge status)
            of                (fn [pred] (vec (filter pred versions)))]
        (if (= ::failed versions)
          (reduce #(unavailable %1 %2 :serve) raw [:ledger :deploys :runs])
          (-> raw
              (read-part :ledger (of #(= "ledger" (:spec %))) #(ledger! serve ledger-id))
              (read-part :deploys (of #(#{"inflight" "hold"} (:spec %))) #(deploys! serve))
              (read-part :runs (of #(= "run" (:spec %))) #(runs! serve)))))
      (-> (update-in raw [:sources :serve] merge (dissoc (get-in raw [:sources :ledger-id]) :read-at))
          (unavailable :ledger :serve)
          (unavailable :deploys :serve)
          (unavailable :runs :serve)))))

(defn- when-current [raw dependency k f]
  (if (get-in raw [:sources dependency :ok?])
    (f raw)
    (unavailable raw k dependency)))

(defn- landing-run-id [raw]
  (some #(when (= "landing" (:state %)) (:runId %)) (get-in raw [:ledger :submissions])))

(defn- read-land-run [raw {:keys [serve]}]
  (let [id (or (landing-run-id raw)
               (when (= "running" (get-in raw [:land-run :status])) (get-in raw [:land-run :id])))]
    (if id (read-source raw :land-run #(land-run! serve id)) raw)))

(defn- read-land-history [raw serve now]
  (let [active (landing-run-id raw)
        ids    (->> (get-in raw [:ledger :submissions]) reverse (mapcat derive/landing-run-ids) distinct vec)
        kept   (select-keys (into {} (map (juxt :id identity)) (:land-runs raw)) ids)
        due    (->> ids
                    (remove #{active})
                    (remove #(contains? #{"succeeded" "failed" "cancelled" "interrupted"} (:status (kept %))))
                    (filter #(older-than? (:checked-at (kept %)) 30 now))
                    (take 2))]
    (->> due
         (reduce (fn [runs id]
                   (if-not (pos? (remaining-ms))
                     (reduced runs)
                     (let [[run _] (attempt #(land-run! serve id))]
                       (assoc runs id (assoc (if (= ::failed run) (get runs id {:id id}) run)
                                             :checked-at (str now))))))
                 kept)
         vals
         (sort-by :id)
         vec
         (assoc raw :land-runs))))

(defn- in-flight-models [raw]
  (keep #(when (and (= "inflight" (:spec %)) (get-in % [:attributes :run])) (:model %)) (:deploys raw)))

(defn- read-logs [raw {:keys [serve]}]
  (read-source raw :logs #(vec (for [m (in-flight-models raw)] {:model m :lines (method-log! serve m)}))))

(defn- read-git
  "Reads main and the commits behind it of each deployed commit, again only when main or the deployed
  commits move."
  [raw {:keys [repo]}]
  (let [raw  (read-source raw :main #(main! repo))
        main (get-in raw [:main :main])
        shas (sort (distinct (keep :sha (derive/deployed-runs (:runs raw)))))
        git  (:git raw)]
    (cond
      (not (get-in raw [:sources :main :ok?])) (unavailable raw :git :main)
      (not (get-in raw [:sources :runs :ok?])) (unavailable raw :git :runs)
      (and (= (:main git) main) (= shas (map :sha (:behind git))) (not-any? :error (:behind git)))
      (assoc-in raw [:sources :git] (get-in raw [:sources :main]))
      :else (read-source raw :git #(hash-map :main main :behind (mapv (partial behind! repo main) shas))))))

(defn- read-inventory [raw {:keys [public]}]
  (let [pin (get-in raw [:main :pin])]
    (cond
      (not (get-in raw [:sources :main :ok?])) (unavailable raw :inventory :main)
      (nil? pin) (unavailable raw :inventory :pin)
      (= pin (get-in raw [:inventory :rev])) (assoc-in raw [:sources :inventory] (get-in raw [:sources :main]))
      :else (read-source raw :inventory #(inventory! public pin)))))

(defn- read-runner
  "Reads the land runner, with `:since`, when it entered its state as tower saw it."
  [raw {:keys [runner]} now]
  (let [prev (:runner raw)
        raw  (read-source raw :runner #(runner! runner))
        cur  (:runner raw)]
    (if (identical? prev cur)
      raw
      (assoc-in raw [:runner :since] (if (and (:since prev) (= (:state prev) (:state cur)))
                                       (:since prev)
                                       (str now))))))

(defn- read-every [raw k now f]
  (let [{:keys [checked-at read-at]} (get-in raw [:sources k])]
    (if (and (pos? (remaining-ms)) (older-than? (or checked-at read-at) (intervals k) now))
      (assoc-in (read-source raw k f) [:sources k :checked-at] (str now))
      raw)))

(defn tick!
  "Reads every source due at `now` into `prev`, the raw reads of the last tick, and returns the new raw
  reads. A source that fails keeps its last value."
  [prev {:keys [serve prometheus runtime-dir t3 nixbot nixbot-cli read-timeout-ms tick-budget-ms]
         :or {read-timeout-ms timeout-ms tick-budget-ms 8000} :as config} now]
  (binding [*read-timeout-ms* read-timeout-ms
            *deadline* (+ (System/nanoTime) (* tick-budget-ms 1000000))]
    (-> (assoc prev :at (str now) :links (links config))
        (read-source :connects #(connects! runtime-dir))
        (read-runner config now)
        (read-serve config)
        (read-git config)
        (read-inventory config)
        (when-current :ledger :land-run #(read-land-run % config))
        (when-current :deploys :logs #(read-logs % config))
        (when-current :serve :sweeps #(read-every % :sweeps now (fn [] (sweeps! serve 20))))
        (when-current :serve :nixbot #(read-every % :nixbot now (fn [] (nixbot! serve))))
        (cond-> prometheus (read-every :boots now #(boots! prometheus)))
        (cond-> (:repo nixbot) (read-every :builds now #(builds! nixbot-cli (:repo nixbot))))
        (when-current :ledger :land-runs #(read-land-history % serve now))
        (read-agents t3 now))))
