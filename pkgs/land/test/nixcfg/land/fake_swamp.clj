(ns nixcfg.land.fake-swamp
  "A fake `swamp` with the two commands `land` runs: `data get land-queue ledger` and `behavior run
  land-queue submit`. Its state is in `$LAND_FAKE`: `ledger.json`, the queue's ledger; `script.edn`, the
  steps the queue takes, one on each ledger read; `calls.edn`, each call. As the real queue does, a
  submit reads the branch tips and starts `queued`, refuses an archived id, and repeats nothing for an
  id it has with the same request. `begin` parks a submission while the queue is paused, else starts it
under the run its argument names, `run-1` by default; `requeue` sends a landing back to the queue, as a
failed batch does; `requeue-begin` does both before `land` reads again. A landing
  rebases the recorded tips onto main in `<repo>/.worktrees/main`, and promotes public main, then pins
  and promotes private main.

  Files that change a submit: `move-before-submit` names a repository whose branch gets a commit before
  the queue reads the tips; `commit-after-submit` names one that gets a commit after it. `hold-submit`
  makes the submit create `submit-held` and wait for `release-submit` before it reads the ledger;
  `hold-reply` does the same after the ledger write, before the reply. Each is used once. A file lock
  keeps concurrent calls from losing writes."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str])
  (:import
   (java.nio.channels FileChannel)
   (java.nio.file OpenOption StandardOpenOption)))

(def ^:private dir (System/getenv "LAND_FAKE"))

(defn- file [name] (str (fs/path dir name)))

(defn- locked
  "Returns `(f)` while this process holds the lock of the fake's state."
  [f]
  (with-open [ch (FileChannel/open (fs/path dir "lock")
                                   (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/WRITE]))]
    (.lock ch)
    (f)))

(defn- take-file!
  "Returns the content of file `name` and deletes it, or nil when there is none."
  [name]
  (let [f (file name)]
    (when (fs/exists? f)
      (let [text (slurp f)] (fs/delete f) text))))

(defn- repo [side] (str (fs/path (System/getenv "HOME") (if (= :public side) "nixcfg" "nixcfg-private"))))

(defn- git [d & args]
  (let [{:keys [exit out err]} (apply p/shell {:dir (str d) :out :string :err :string :continue true} "git" args)]
    (when-not (zero? exit) (throw (ex-info (str "git " (str/join " " args) ": " err) {})))
    (str/trim out)))

(defn read-ledger []
  (if (fs/exists? (file "ledger.json"))
    (json/parse-string (slurp (file "ledger.json")) true)
    {:queue {:paused nil} :submissions [] :ids []}))

(defn- write-ledger! [ledger] (spit (file "ledger.json") (json/generate-string ledger)))

(defn- fail! [message]
  (println "21:02:11 INF land-queue·submit: failed")
  (binding [*out* *err*] (println (json/generate-string {:error message})))
  (System/exit 1))

(defn- commits [wt from to]
  (let [lines (remove str/blank? (str/split-lines (git wt "log" "--format=%H%x09%cs%x09%s" (str from ".." to))))]
    {:count  (count lines)
     :newest (vec (for [l lines :let [[sha date subject] (str/split l #"\t" 3)]] {:sha sha :date date :subject subject}))}))

(defn- main-wt [side] (str (fs/path (repo side) ".worktrees" "main")))

(defn- promote
  "Rebases the tip `s` records for `side` onto main and moves main there, as the queue's candidate and
  promotion do; the private side then gets the pin of a pair. Returns `s` with what main gained."
  [s side]
  (let [wt     (main-wt side)
        before (git wt "rev-parse" "HEAD")
        tip    (get-in s [side :tip])]
    (when tip
      (let [picks (remove str/blank? (str/split-lines (git wt "rev-list" "--reverse" "--no-merges" "--cherry-pick"
                                                           "--right-only" (str "HEAD..." tip))))]
        (when (seq picks) (apply git wt "cherry-pick" picks))))
    (when (and (= :private side) (:public s))
      (git wt "commit" "--allow-empty" "-m" (str "flake: update nixcfg for " (:id s))))
    (let [after (git wt "rev-parse" "HEAD")]
      (-> s
          (assoc-in [:landed side] after)
          (assoc-in [:landedCommits side] (when (not= before after) (commits wt before after)))
          (update :promoted (fnil conj []) (name side))))))

(defn- move [s state note]
  (-> s (assoc :state state) (update :history conj {:from (:state s) :to state :note note})))

(defn- newest-open [ledger]
  (some (fn [i] (when (#{"queued" "landing" "parked"} (get-in ledger [:submissions i :state])) i))
        (reverse (range (count (:submissions ledger))))))

(def ^:private batch-failed "batch of 2 failed (Nixbot failed: build 9 failed.); trying alone")

(defn- begin [s run] (-> s (move "landing" (str "run " run)) (assoc :runId run :reason nil)))

(defn- requeue [s] (-> s (move "queued" batch-failed) (assoc :reason batch-failed)))

(defn- step
  "Returns `ledger` after queue step `[op & args]`, or nil when the step needs an open submission and
  there is none."
  [ledger [op arg]]
  (let [i  (newest-open ledger)
        on (fn [f] (when i (update-in ledger [:submissions i] f)))]
    (case op
      "begin"          (if (get-in ledger [:queue :paused])
                         (on #(move % "parked" (str "queue paused: " (get-in ledger [:queue :paused :reason]))))
                         (on #(begin % (or arg "run-1"))))
      "requeue"        (on requeue)
      "requeue-begin"  (on #(begin (requeue %) arg))
      "freeze"         (assoc-in ledger [:queue :paused] {:reason "frozen" :by "casey" :detail arg :since "now"})
      "push-pending"   (assoc-in ledger [:queue :paused] {:reason "push-pending" :by "queue" :detail arg :since "now"})
      "unpause"        (-> (assoc-in ledger [:queue :paused] nil)
                           (update :submissions (fn [ss] (mapv #(if (= "parked" (:state %)) (move % "queued" "not paused") %) ss))))
      "promote-public" (on #(promote % :public))
      "landed"         (on (fn [s]
                             (let [s (reduce (fn [s side]
                                               (if (some #{(name side)} (:promoted s)) s (promote s side)))
                                             s [:public :private])]
                               (-> (move s "landed" "") (dissoc :promoted) (assoc :reason "Landed.")))))
      "rejected"       (on #(-> % (move "rejected" "") (assoc :reason arg)))
      "withdrawn"      (on #(-> % (move "withdrawn" "") (assoc :reason "Withdrawn by casey.")))
      "archive"        (update ledger :submissions (fn [ss] (vec (remove #(= arg (:id %)) ss)))))))

(defn step!
  "Takes the next step of the script on `ledger` and returns the ledger it leaves."
  [ledger]
  (let [script (when (fs/exists? (file "script.edn")) (edn/read-string (slurp (file "script.edn"))))]
    (if-let [next-ledger (when (seq script) (step ledger (first script)))]
      (do (spit (file "script.edn") (pr-str (vec (rest script))))
          (doto next-ledger write-ledger!))
      ledger)))

(defn- request [s] [(:by s) (get-in s [:public :branch]) (get-in s [:private :branch])])

(defn- hold!
  "Waits up to 20 seconds for `release-submit` when file `name` exists, after creating `submit-held`."
  [name]
  (when (take-file! name)
    (spit (file "submit-held") "")
    (loop [n 0]
      (when (and (< n 400) (not (fs/exists? (file "release-submit"))))
        (Thread/sleep 50)
        (recur (inc n))))))

(defn- submit!
  "Records the submission `input` asks for and returns the reply."
  [input]
  (let [ledger   (read-ledger)
        {:keys [id by]} input
        existing (some #(when (= id (:id %)) %) (:submissions ledger))
        fields   {:id id :by by
                  :public (when (:public input) {:branch (:public input)})
                  :private (when (:private input) {:branch (:private input)})}]
    (cond
      existing (if (= (request existing) (request fields))
                 {:message (str id " already submitted")}
                 (fail! (str "Id " id " is already used by a different request")))
      (some #{id} (:ids ledger)) (fail! (str "Id " id " was used by a submission now archived"))
      :else
      (let [_   (when-let [d (take-file! "move-before-submit")] (git d "commit" "--allow-empty" "-m" "moved"))
            tip (fn [side branch]
                  (let [{:keys [exit out]} (p/shell {:dir (repo side) :out :string :err :string :continue true}
                                                    "git" "rev-parse" "--verify" (str "refs/heads/" branch))]
                    (if (zero? exit) (str/trim out) (fail! (str "No branch " branch " in " (repo side))))))
            s   (cond-> (assoc fields :state "queued" :reason nil :runId nil
                               :history [{:from nil :to "queued" :note (str "submitted by " by)}])
                  (:public fields)  (assoc-in [:public :tip] (tip :public (:public input)))
                  (:private fields) (assoc-in [:private :tip] (tip :private (:private input))))]
        (when-let [d (take-file! "commit-after-submit")] (git d "commit" "--allow-empty" "-m" "later work"))
        (write-ledger! (-> ledger (update :submissions conj s) (update :ids conj id)))
        {:message (str id " queued")}))))

(defn -main [& args]
  (spit (file "calls.edn") (str (pr-str {:args (vec args) :cwd (str (fs/cwd))}) "\n") :append true)
  (cond
    (= ["data" "get" "land-queue" "ledger" "--json"] (vec args))
    (println (json/generate-string {:name "ledger" :content (locked #(step! (read-ledger)))}))

    (and (= ["behavior" "run" "land-queue" "submit"] (take 4 args))
         (= ["--server" "ws://127.0.0.1:9090"] (take 2 (drop 4 args))))
    (let [input (json/parse-string (nth args 7) true)
          _     (hold! "hold-submit")
          reply (locked #(submit! input))]
      (hold! "hold-reply")
      (println "21:02:11 INF land-queue·submit: done")
      (println (json/generate-string reply)))

    :else
    (do (binding [*out* *err*] (println "fake swamp does not know" (pr-str args)))
        (System/exit 2))))
