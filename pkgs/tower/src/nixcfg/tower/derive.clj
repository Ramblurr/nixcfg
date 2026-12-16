(ns nixcfg.tower.derive
  "Works out the state tower pushes from the raw reads of one tick. Pure. Every value survives a JSON
  round trip: times are ISO texts and kinds are strings."
  (:require
   [clojure.set :as set]
   [clojure.string :as str]
   [nixcfg.deploy.human :as human]))

(def activating
  "The actions after which a machine runs or boots the deployed system."
  #{"switch" "boot" "rollback"})

(defn latest-runs
  "Returns the latest version of each run, ordered by run id."
  [runs]
  (->> runs
       (sort-by (juxt :id :version))
       (partition-by :id)
       (mapv last)))

(defn deployed-runs
  "Returns, of `runs` in time order, the newest succeeded run of each target that changed its system."
  [runs]
  (->> (latest-runs runs)
       (filter #(and (= "succeeded" (:outcome %)) (activating (:action %))))
       (reduce #(assoc %1 (:target %2) %2) {})
       vals
       (sort-by :target)))

(defn thread-id
  "Returns the T3 thread id that deployer label `label` names, or nil."
  [label]
  (second (re-matches #"t3 (\S+)" (str label))))

(defn- after? [a b] (let [a (human/instant a) b (human/instant b)] (boolean (and a b (.isAfter a b)))))

(defn agent-of
  "Returns the T3 thread of deployer label `label` as `{:id :title :url}`, or nil."
  [raw label]
  (when-let [id (thread-id label)]
    (or (some-> (some #(when (= id (:id %)) %) (:agents raw)) (select-keys [:id :title :url]))
        {:id id :title nil :url nil})))

(defn agent-links
  "Returns the link to the T3 thread of deployer label `label`, when tower knows its URL."
  [raw label]
  (let [a (agent-of raw label)]
    (if (:url a) [{:label (str "t3: " (or (:title a) (:id a))) :url (:url a)}] [])))

(defn- source-status [raw]
  (into {} (for [k [:serve :ledger :deploys :runs :land-run :logs :runner :main :git :inventory :boots :t3 :connects
                    :sweeps :nixbot :builds]
                 :let [s (get-in raw [:sources k])]
                 :when s]
             [k (select-keys s [:ok? :read-at :error])])))

(def stages
  "The landing pipeline: each stage and the land workflow steps it folds, by name prefix. The rebase stage
  folds the stacking steps, and the rebase steps of runs from before batches."
  [["start" #{"observe-" "begin"}]
   ["rebase" #{"stack-" "stacked" "ready" "rebase-" "rebased"}]
   ["pin" #{"pin" "commit-pin"}]
   ["lint" #{"lint-" "quick-checks"}]
   ["nixbot" #{"push-candidate-" "nixbot" "build-" "verified"}]
   ["promote" #{"plan" "fast-forward-" "push-main-" "promoted"}]])

(defn- stage-of [step-name]
  (some (fn [[stage prefixes]]
          (when (some #(if (str/ends-with? % "-") (str/starts-with? step-name %) (= step-name %)) prefixes)
            stage))
        stages))

(def ^:private failed-steps #{"failed" "cancelled" "interrupted"})

(defn- stage-status [steps]
  (let [ss (set (map :status steps))]
    (cond (some failed-steps ss)                     "failed"
          (= #{"skipped"} ss)                        "skipped"
          (set/subset? ss #{"succeeded" "skipped"}) "ok"
          (or (ss "running") (ss "succeeded"))      "running"
          :else                                      "pending")))

(defn- times [steps]
  {:started  (first (sort (keep :startedAt steps)))
   :finished (when (every? :completedAt steps) (last (sort (keep :completedAt steps))))})

(defn pipeline
  "Returns the stages of land run `run` with their status and times."
  [run]
  (let [by-stage (group-by (comp stage-of :name) (:steps run))]
    (vec (for [[stage _] stages
               :let [steps (by-stage stage)]]
           (merge {:stage stage :status (if (seq steps) (stage-status steps) "pending")}
                  (times steps))))))

(defn queue-branch
  "Returns the queue branch the land queue pushed for submission `s`'s latest attempt, or nil. Every
  member of a batch shares its leader's branch; a landing from before batches has none recorded, and its
  own id and attempt name it."
  [s]
  (or (:candidateBranch s)
      (when (:attempts s) (str "queue/" (:id s) "-" (:attempts s)))))

(defn- batch
  "Returns the submissions landing on one candidate with landing `s`, in submit order, the leader first."
  [raw s]
  (if-let [branch (:candidateBranch s)]
    (->> (get-in raw [:ledger :submissions])
         (filter #(and (= "landing" (:state %)) (= branch (:candidateBranch %))))
         (sort-by :submittedAt)
         vec)
    [s]))

(defn landing-run-ids
  "Returns the workflow ids named by a submission and its recorded attempts."
  [s]
  (distinct (keep identity
                  (cons (:runId s)
                        (for [{:keys [to note]} (:history s) :when (= "landing" to)]
                          (second (re-matches #"run ([0-9a-f-]{36})" (str note))))))))

(defn- left-at
  "Returns when submission `s` left the landing of run `run-id`, rejected or sent back, or nil."
  [s run-id]
  (let [[_ next] (drop-while #(not (and (= "landing" (:to %)) (= (str "run " run-id) (:note %)))) (:history s))]
    (when (#{"queued" "rejected"} (:to next)) (:at next))))

(defn dropped-at
  "Returns when submission `s` left the batch of run `run-id` while another member went on, or nil. Stacking
  drops a member that way; the members of a batch that failed whole leave together and keep its build."
  [raw s run-id]
  (when-let [t (left-at s run-id)]
    (when (some #(and (not= (:id s) (:id %))
                      (some #{run-id} (landing-run-ids %))
                      (let [u (left-at % run-id)] (or (nil? u) (after? u t))))
                (get-in raw [:ledger :submissions]))
      t)))

(defn submission-build
  "Returns the nixbot build of submission `s` as `{:n :url}`: its recorded checks, else the newest build
  nixbot lists for its queue branch, unless its batch went on without it. Nil before nixbot starts one.
  A member sent back keeps its branch but not its run id, so its latest run is read from its history."
  [raw s]
  (when-let [n (or (when (= "nixbot" (get-in s [:checks :kind])) (get-in s [:checks :build]))
                   (when-not (dropped-at raw s (or (:runId s) (last (landing-run-ids s))))
                     (when-let [b (queue-branch s)] (some #(when (= b (:branch %)) (:number %)) (:builds raw)))))]
    {:n n :url (some-> (get-in raw [:links :nixbot]) (str n))}))

(defn- queue-url
  "Returns the GitHub URL of the queue branch of submission `s` while it lands and once the run pushed it,
  in the public repository when it changes that one. The queue deletes the branch when the landing ends."
  [raw s]
  (let [run (when (= (:runId s) (get-in raw [:land-run :id])) (:land-run raw))]
    (when (and (= "landing" (:state s))
               (some #(and (str/starts-with? (str (:name %)) "push-candidate") (= "succeeded" (:status %)))
                     (:steps run))
               (not-any? #(and (str/starts-with? (str (:name %)) "delete-candidate") (= "succeeded" (:status %)))
                         (:steps run)))
      (some-> (get-in raw [:links (if (some :public (batch raw s)) :public :private)])
              (str (queue-branch s))))))

(defn submission-links
  "Returns the links of submission `s`: its nixbot build, then its queue branch on GitHub."
  [raw s]
  (let [{:keys [n url]} (submission-build raw s)
        branch          (queue-url raw s)]
    (cond-> []
      url    (conj {:label (str "nixbot build #" n) :url url})
      branch (conj {:label (queue-branch s) :url branch}))))

(defn- submission-view [raw s]
  {:id     (:id s)
   :by     (:by s)
   :agent  (agent-of raw (:by s))
   :state  (:state s)
   :since  (:at (last (:history s)))
   :build  (submission-build raw s)
   :links  (submission-links raw s)})

(defn landing
  "Returns the batch now landing as its leader, with its pipeline and every member, or nil."
  [raw]
  (when-let [s (->> (get-in raw [:ledger :submissions])
                    (filter #(= "landing" (:state %)))
                    (sort-by :submittedAt)
                    first)]
    (let [members (batch raw s)
          s       (first members)
          run     (when (= (:runId s) (get-in raw [:land-run :id])) (:land-run raw))]
      (assoc (submission-view raw s)
             :attempt (:attempts s)
             :branch  (queue-branch s)
             :members (mapv #(submission-view raw %) members)
             :started (:at (last (filter #(= "landing" (:to %)) (:history s))))
             :stages  (pipeline run)))))

(defn waiting
  "Returns the queued and parked submissions in the order they were submitted."
  [raw]
  (->> (get-in raw [:ledger :submissions])
       (filter #(#{"queued" "parked"} (:state %)))
       (sort-by :submittedAt)
       (mapv #(submission-view raw %))))

(defn machine-of
  "Returns the machine whose deploy definition is `model`."
  [model]
  (str/replace-first model #"^deploy-" ""))

(def ^:private log-prefix #"^(\S+) \[\w+\] model·method·run·[^:]+: (.*)$")

(def ^:private quiet-labels #{"disposition" "deploy:" "deploy"})

(defn deploy-lines
  "Returns the engine lines of run `run-id` in method log `lines`, each as `{:at :label :text}`."
  [lines run-id]
  (let [parsed (keep #(when-let [[_ at line] (re-find log-prefix %)]
                        (let [[label text] (human/parse-line line)] {:at at :label label :text text}))
                     lines)
        match? #(and (= "run" (:label %)) (= (first (str/split (:text %) #"\s+")) run-id))
        [start & following] (drop-while (complement match?) parsed)]
    (if start
      (into [start] (comp (take-while #(not= "run" (:label %))) (remove #(quiet-labels (:label %)))) following)
      [])))

(defn- inflight-runs [raw]
  (keep #(when (= "inflight" (:spec %)) (some-> (get-in % [:attributes :run]) (assoc :model (:model %))))
        (:deploys raw)))

(defn deploys
  "Returns the deploys in flight, oldest first, with their latest engine lines."
  [raw]
  (let [logs (into {} (map (juxt :model :lines)) (:logs raw))]
    (->> (inflight-runs raw)
         (sort-by :startedAt)
         (mapv (fn [r]
                 {:machine (:machine r)
                  :target  (:target r)
                  :run     (:id r)
                  :action  (:action r)
                  :by      (:by r)
                  :agent   (agent-of raw (get-in r [:by :label]))
                  :reached (:reached r)
                  :started (:startedAt r)
                  :lines   (deploy-lines (logs (:model r)) (:id r))})))))

(defn- holds [raw]
  (into {} (keep #(when (= "hold" (:spec %))
                    (when-let [h (get-in % [:attributes :hold])] [(machine-of (:model %)) h])))
        (:deploys raw)))

(defn- run-view [raw r]
  {:run     (:id r)
   :action  (:action r)
   :outcome (:outcome r)
   :at      (or (:finishedAt r) (:startedAt r))
   :by      (:by r)
   :agent   (agent-of raw (get-in r [:by :label]))
   :sha     (:sha r)})

(defn reboot
  "Returns whether host runs `runs`, in time order, leave a reboot pending, and what settled it. `boot` is
  when the host last booted, from Prometheus, or nil. A later run with action `reboot` that saw the host
  on a new boot, whatever its checks found, or a later run on another boot, also proves a reboot."
  [runs boot]
  (let [p (last (filter #(and (= "succeeded" (:outcome %)) (activating (:action %))) runs))]
    (if-not (and p (or (= "boot" (:action p)) (:rebootPending p)))
      {:pending? false :since-run nil :source nil}
      (let [later (drop-while #(not= (:id p) (:id %)) runs)
            seen  (cond
                    (after? boot (:finishedAt p))
                    "boot-time"
                    (some #(and (= "reboot" (:action %)) (:afterBootId %) (not= (:afterBootId %) (:bootId %))) later)
                    "reboot-run"
                    (some #(and (:bootId %) (:bootId p) (not= (:bootId %) (:bootId p))) later)
                    "boot-id")]
        {:pending? (nil? seen) :since-run (:id p) :source (or seen (if boot "boot-time" "runs"))}))))

(defn behind
  "Returns how many landings private main holds after deployed commit `sha`, from git's `behind` read and
  the ledger's landed `submissions`. `:more?` says the ledger keeps too few landings to count them all."
  [sha behind submissions]
  (when-let [{:keys [ancestor? revs truncated? error]} (some #(when (= sha (:sha %)) %) behind)]
    (let [revs    (set revs)
          ;; The members of a batch share one landed pair: one landing on main.
          landed  (distinct (keep #(get-in % [:landed :private]) (filter #(= "landed" (:state %)) submissions)))
          counted (filter revs landed)]
      (if error
        {:n nil :more? false :off-main? nil :error error}
        {:n         (count counted)
         :more?     (boolean (and ancestor? (or truncated? (revs (first landed)))))
         :off-main? (not ancestor?)}))))

(defn- machine-entry [raw kind name ctx]
  (let [runs (get-in ctx [:runs name])
        p    (get-in ctx [:deployed name])]
    (cond-> {:name       name
             :kind       kind
             :last       (some->> (last runs) (run-view raw))
             :deploying? (contains? (:deploying ctx) name)
             :behind     (when p (behind (:sha p) (get-in raw [:git :behind]) (get-in raw [:ledger :submissions])))}
      (= "host" kind) (assoc :hold (get-in ctx [:holds name])
                             :reboot (reboot runs (get-in ctx [:boots name]))))))

(defn fleet
  "Returns every host in name order, each with its guests in name order."
  [raw]
  (let [ctx    {:runs      (group-by :target (latest-runs (:runs raw)))
                :deployed  (into {} (map (juxt :target identity)) (deployed-runs (:runs raw)))
                :deploying (set (map :target (inflight-runs raw)))
                :holds     (holds raw)
                :boots     (into {} (map (juxt :host :at)) (:boots raw))}
        guests (group-by :host (get-in raw [:inventory :guests]))]
    (vec (for [h (get-in raw [:inventory :hosts])]
           (assoc (machine-entry raw "host" h ctx)
                  :guests (mapv #(machine-entry raw "guest" (:name %) ctx) (sort-by :name (guests h))))))))

(defn- nixbot-health
  "Returns nixbot's health from the newest direct observation: the land queue's last probe of nixbot, or a
  pause because a landing could not reach it. Builds and rejections are landing history, not health. With
  neither observation, health is unknown."
  [raw]
  (let [{:keys [reachable at]} (:nixbot raw)
        paused                 (get-in raw [:ledger :queue :paused])]
    (or (last (sort-by (comp human/instant :as-of)
                       (cond-> []
                         (= "nixbot-unreachable" (:reason paused)) (conj {:ok? false :as-of (:since paused)})
                         at (conj {:ok? reachable :as-of at}))))
        {:ok? nil :as-of nil})))

(defn health
  "Returns the one-line health facts: queue, land runner, nixbot, serve, last sweep and main."
  [raw]
  (let [paused  (get-in raw [:ledger :queue :paused])
        sweep   (first (:sweeps raw))]
    {:queue  {:paused paused :promoting? (some? (get-in raw [:ledger :queue :intent]))}
     :runner (select-keys (:runner raw) [:state :detail :current :held? :lastRun])
     :nixbot (nixbot-health raw)
     :serve  (select-keys (get-in raw [:sources :serve]) [:ok? :ms])
     :sweep  (when sweep {:at (:startedAt sweep) :status (:status sweep)})
     :main   {:private (get-in raw [:main :main]) :public (get-in raw [:main :pin])}}))

(defn state
  "Returns the state tower pushes, from the raw reads `raw` of one tick."
  [raw]
  {:as-of     (:at raw)
   :sources   (source-status raw)
   :health    (health raw)
   :landing   (landing raw)
   :waiting   (waiting raw)
   :deploys   (deploys raw)
   :fleet     (fleet raw)
   :agents    (mapv #(select-keys % [:id :title :url]) (:agents raw))
   :submission-links (into {} (for [s (get-in raw [:ledger :submissions])
                                    :let [ls (submission-links raw s)]
                                    :when (seq ls)]
                                [(:id s) ls]))
   :needs-you []})
