(ns nixcfg.deploy.fake-swamp
  "A fake `swamp` for the fake world: the `@ramblurr/fleet-deploy` methods and their data, as contract
  v2 has them, over files in `$W/swamp/deploy-<machine>/`.
  `deploy` runs the real engine it is given. Each machine's lock is a directory naming its holder."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(def ^:private w (System/getenv "W"))

(defn- dir [definition] (fs/path w "swamp" definition))

(defn- machine-of [definition] (subs definition (count "deploy-")))

(defn- read-json [f] (when (fs/exists? f) (json/parse-string (slurp (str f)) true)))

(defn- write-json! [f v] (spit (str f) (json/generate-string v)))

(defn- log! [line] (spit (str (fs/path w "log")) (str line "\n") :append true))

(defn- say
  "Prints a line the method logs, as Swamp does: indented, under its chrome."
  [line]
  (println (str (apply str (repeat 14 " ")) line))
  (flush))

(defn- exit! [code & err-lines]
  (binding [*out* *err*] (doseq [l err-lines] (println l)))
  (flush)
  (System/exit code))

(defn- runs [definition] (vec (read-json (fs/path (dir definition) "runs.json"))))

(defn- hold [definition] (:hold (read-json (fs/path (dir definition) "hold.json"))))

(defn- store-run!
  "Stores `record` unless its run id is stored, and holds the machine for an `unknown` one."
  [definition record]
  (when-not (some #(= (:id record) (:id %)) (runs definition))
    (write-json! (fs/path (dir definition) "runs.json") (conj (runs definition) record))
    (say (format "run       %s %s %s" (:id record) (:target record) (:outcome record)))
    (when (and (= "unknown" (:outcome record)) (nil? (hold definition)))
      (write-json! (fs/path (dir definition) "hold.json")
                   {:hold {:reason "unknown" :run (:id record) :since "2026-12-02T12:00:00Z" :note (:error record)}}))))

(defn- direct-dir [] (fs/path (System/getenv "XDG_STATE_HOME") "nixcfg-deploy" "direct"))

(defn- import-direct!
  "Stores each finished direct record of the machine and moves its file to `imported/`."
  [definition]
  (doseq [f (when (fs/exists? (direct-dir)) (sort (fs/glob (direct-dir) "*.json")))
          :let [r (try (read-json f) (catch Exception _ nil))]
          :when (and (= (machine-of definition) (:machine r)) (:finishedAt r))]
    (store-run! definition r)
    (fs/create-dirs (fs/path (direct-dir) "imported"))
    (fs/move f (fs/path (direct-dir) "imported" (fs/file-name f)) {:replace-existing true})))

(defn- stat
  "Returns field `n` of this process's `/proc/self/stat` after its name: 2 its process group, 4 its
  controlling terminal, 0 for none."
  [n]
  (let [s (String. (java.nio.file.Files/readAllBytes (fs/path "/proc/self/stat")))]
    (nth (str/split (str/trim (subs s (inc (str/last-index-of s ")")))) #" ") n)))

(defn- pid [] (str (.pid (java.lang.ProcessHandle/current))))

(def ^:private held-lock
  "Releases the lock this run holds, or nil."
  (atom nil))

(def ^:private running
  "The definition this run's method is of, once known."
  (atom nil))

(def ^:private signalled
  "How many SIGINT, SIGTERM or SIGHUP this run has had."
  (atom 0))

(defn- stop-as-swamp-does!
  "Handles SIGINT, SIGTERM and SIGHUP as Swamp a0b6d948 does: the first only aborts a signal that neither
  its lock wait nor the method checks, so the run goes on, and the run then exits 1 once it has printed
  its result; a second releases the lock it holds and exits 130. Says each signal in `$W/swamp-signals`
  as `<pid> <signal>`, after what it prints for it. When the test made `garbles-on-int` in the run's
  definition, the first also prints a disposition line that is not JSON. A SIGHUP, as a terminal sends
  when the command that started Swamp ends, makes `$W/swamp-hup`."
  []
  (let [handler (reify sun.misc.SignalHandler
                  (handle [_ signal]
                    (let [n    (swap! signalled inc)
                          name (.getName ^sun.misc.Signal signal)]
                      (when (= "HUP" name) (spit (str (fs/path w "swamp-hup")) ""))
                      (when (and (= 1 n) @running (fs/exists? (fs/path (dir @running) "garbles-on-int")))
                        (say "disposition {not json}"))
                      (spit (str (fs/path w "swamp-signals")) (str (pid) " " name "\n") :append true)
                      (when (< 1 n)
                        (some-> @held-lock (apply []))
                        (System/exit 130)))))]
    (doseq [signal ["INT" "TERM" "HUP"]]
      (sun.misc.Signal/handle (sun.misc.Signal. signal) handler))))

(defn- lock!
  "Takes the machine's lock, waiting up to SWAMP_LOCK_TIMEOUT_MS as Swamp does, or exits 75 naming the holder."
  [definition]
  (let [lock     (fs/path (dir definition) "lock")
        timeout  (or (some-> (System/getenv "SWAMP_LOCK_TIMEOUT_MS") parse-long) 60000)
        deadline (+ (System/currentTimeMillis) timeout)]
    (loop []
      (if (try (fs/create-dir lock) true (catch java.nio.file.FileAlreadyExistsException _ false))
        (do (spit (str (fs/path lock "pid")) (pid))
            (reset! held-lock #(fs/delete-tree lock)))
        (if (< (System/currentTimeMillis) deadline)
          (do (Thread/sleep 100) (recur))
          (exit! 75 (format "Error: Lock \"%s/.lock\" held by tester@t-quine (pid %s) — timed out after %dms"
                            (dir definition) (str/trim (or (try (slurp (str (fs/path lock "pid"))) (catch Exception _ nil)) "?"))
                            timeout)))))
    @held-lock))

(defn- answer!
  "Prints the method's disposition line, and ends the method as Swamp does: failed unless its answer is
  one of `ok`, by default only `succeeded`."
  [disposition & [ok]]
  (say (str "disposition " (json/generate-string disposition)))
  (if ((or ok #{"succeeded"}) (:disposition disposition))
    (say "deploy succeeded")
    (do (say (str "deploy failed: " (:reason disposition)))
        (throw (ex-info (str "Error: " (or (:reason disposition) (str "answered " (:disposition disposition))) "; log: /x/raw")
                        {:exit 1})))))

(defn- engine-lines
  "Runs the engine with `args`, says each event it prints, and returns its last line parsed."
  [engine args]
  (let [proc (apply p/process {:dir "/" :out :stream :err :inherit} engine args)
        last (atom nil)]
    (doseq [line (line-seq (io/reader (:out proc)))
            :let [v (try (json/parse-string line true) (catch Exception _ nil))]]
      (reset! last v)
      (when (:label v) (say (format "%-9s %s" (:label v) (:text v)))))
    @proc
    @last))

(defn- commit-line [revision]
  (cond (:short revision) (str/join " " ((juxt :short :date :subject) revision))
        (:sha revision)   (str (:sha revision) " (date and subject not recorded)")
        :else             "unknown"))

(defn- host-rollback
  "Returns where a rollback of host `target` goes, as the model picks it under the lock from every stored
  run: `:undone`, the newest succeeded switch, boot or test, `:to`, the system before it, and `:revision`,
  that of the newest succeeded run that left the host on `:to`. Nil without such a change."
  [definition target]
  (let [mine     (->> (runs definition)
                      (filter #(and (= target (:target %)) (= "succeeded" (:outcome %))))
                      (sort-by (juxt :startedAt :id) #(compare %2 %1)))
        undone   (some #(when (#{"switch" "boot" "test"} (:action %)) %) mine)
        to       (get-in undone [:systems :before :current])
        made     #(get-in % [:systems :after (if (= "boot" (:action %)) :profile :current)])
        producer (some #(when (and (#{"switch" "boot" "test" "rollback"} (:action %)) (= to (made %))) %) mine)]
    (when to {:undone undone :to to :revision (:revision producer)})))

(defn- forced
  "Returns the answer the test set for `definition`'s next deploy or collect, or nil."
  [definition]
  (not-empty (str/trim (or (try (slurp (str (fs/path (dir definition) "answer"))) (catch Exception _ nil)) ""))))

(defn- hold!
  "Waits, when the test made `$W/hold-<step>`, until it makes `$W/release-<step>`, saying so with `$W/<step>-held`."
  [step]
  (when (fs/exists? (fs/path w (str "hold-" step)))
    (fs/delete (fs/path w (str "hold-" step)))
    (spit (str (fs/path w (str step "-held"))) "")
    (while (not (fs/exists? (fs/path w (str "release-" step)))) (Thread/sleep 100))))

(defn- collect
  "Imports the machine's direct records, as the model's collect does when no orphan waits; or answers
  what the test forced, which only a failure ends as failed."
  [definition]
  (hold! (str "collect-" definition))
  (if-let [answer (forced definition)]
    (answer! {:disposition answer :runId nil :record nil :reason (str "forced " answer)} #{"succeeded" "busy" "needs-casey"})
    (do (import-direct! definition) (answer! {:disposition "succeeded" :runId nil :record nil}))))

(defn- deploy [definition {:keys [targetJson action revision by approval reason engine]}]
  (let [target (json/parse-string targetJson true)
        forced (forced definition)]
    (import-direct! definition)
    (when forced (answer! {:disposition forced :runId nil :record nil :reason (str "forced " forced)}))
    (when-let [h (hold definition)]
      (answer! {:disposition "busy" :runId (:run h) :record nil
                :reason (str (machine-of definition) " is held since " (:since h) " by run " (:run h) ": " (:note h))}))
    (when (and (= "casey" (:approval target)) (nil? approval))
      (answer! {:disposition "needs-casey" :runId nil :record nil :reason (str (:name target) " needs Casey's approval")}))
    (log! (str "swamp-engine " engine))
    (let [back     (when (and (= "rollback" action) (= "host" (:kind target)))
                     (or (host-rollback definition (:name target))
                         (answer! {:disposition "failed" :runId nil :record nil
                                   :reason (str "no succeeded switch, boot or test of " (:name target)
                                                " with the system before it in its history")})))
          rollback (when back {:of (get-in back [:undone :id]) :to (:to back)})
          revision (if back (:revision back) revision)
          id       (str (.format (.withZone (java.time.format.DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss'Z'") java.time.ZoneOffset/UTC)
                                 (java.time.Instant/now))
                        "-" (:name target) "-" (format "%04x" (rand-int 0x10000)))
          file     (str (fs/path (dir definition) (str id ".target.json")))]
      (when back
        (say (str "undo      run " (get-in back [:undone :id]) ", " (get-in back [:undone :action]) " at "
                  (commit-line (get-in back [:undone :revision]))))
        (say (str "to        " (:to back))))
      (write-json! (fs/path (dir definition) "inflight.json")
                   {:run (cond-> {:id id :target (:name target) :machine (:machine target) :action action :revision revision
                                  :by by :startedAt "2026-12-02T12:00:00Z" :reached "lock"}
                           rollback (assoc :rollback rollback))})
      (say (str "run       " id))
      (spit file (if back
                   (json/generate-string (assoc target :system {:out (:to back) :drv nil} :rollback rollback))
                   targetJson))
      (let [attended (when approval ["--attended"])
            answer   (engine-lines engine (concat ["engine" "--target-json" file "--action" action "--run-id" id
                                                   "--by" (:label by) "--actor" (:actor by) "--revision" (json/generate-string revision)
                                                   "--path" "swamp"]
                                                  (when reason ["--reason" reason])
                                                  attended))
            record   (some-> (:record answer) (assoc :approval approval))]
        (when record (store-run! definition record))
        (when (fs/exists? (fs/path (dir definition) "extra-disposition"))
          (say (str "disposition " (json/generate-string {:disposition "succeeded" :runId id :record nil}))))
        ;; A run that never submitted has no unit to clear, as the model has it.
        (when-not (= "failed-before-activation" (:outcome record))
          (engine-lines engine (concat ["engine-clear" "--machine" (:machine target) "--ssh" (:ssh target) "--run-id" id]
                                       (when (= "casey" (:approval target)) ["--approval" "casey"])
                                       attended)))
        (fs/delete-if-exists (fs/path (dir definition) "inflight.json"))
        (answer! {:disposition (:disposition answer "failed") :runId id :record record
                  :reason (when-not (= "succeeded" (:disposition answer)) (str "run " id " " (:outcome record)))})))))

(defn- status [definition]
  (hold! (str "status-" definition))
  (let [{:keys [run]} (read-json (fs/path (dir definition) "inflight.json"))
        h             (hold definition)]
    (say (if run (str "inflight  " (:id run) " " (:action run) " " (:target run) " by " (get-in run [:by :label])) "inflight  none"))
    (say (if h (str "hold      since " (:since h) " by run " (:run h) ": " (:note h)) "hold      none"))
    (doseq [r (vals (into (sorted-map) (map (juxt :target identity)) (runs definition)))]
      (say (str "last      " (:target r) " " (:id r) " " (:action r) " " (:outcome r))))))

(defn- release [definition {:keys [reason by]}]
  (hold! "release")
  (if-let [h (hold definition)]
    (do (write-json! (fs/path (dir definition) "hold.json") {:hold nil :released {:by by :reason reason :was h}})
        (say (str "released  " (machine-of definition) ", held since " (:since h) " by run " (:run h))))
    (say (str "released  " (machine-of definition) " was not held"))))

(defn- run-method [[definition method & flags]]
  (reset! running definition)
  (spit (str (fs/path w "swamp-groups"))
        (str definition " " method " " (stat 2) " " (pid) " " (fs/read-link "/proc/self/fd/0") " " (stat 4) "\n") :append true)
  (let [input-file (second (drop-while #(not= "--input-file" %) flags))
        _          (hold! "input")
        input      (some-> input-file slurp (json/parse-string true))]
    (when-not (fs/exists? (dir definition)) (exit! 1 (str "Error: Behavior not found: " definition)))
    (println (str "   Resolved   " definition " (@ramblurr/fleet-deploy)"))
    (let [unlock (when-not (= "status" method) (lock! definition))]
      (try
        (println (str "  Executing   " method " · 12:00:00 UTC"))
        (when-not (= "status" method) (say (str method ": log: /x/raw")))
        (try
          (case method
            "deploy"  (deploy definition input)
            "collect" (collect definition)
            "release" (release definition input)
            "status"  (status definition))
          (println (str "  Completed   " method " on " definition " succeeded"))
          ;; `fails-after-method`: as Swamp a0b6d948 fails a command whose publish after the method fails.
          (if (fs/exists? (fs/path (dir definition) "fails-after-method"))
            (do (binding [*out* *err*] (println "Error: Failed to push data: datastore unreachable")) 1)
            (when (pos? @signalled) 1))
          (catch clojure.lang.ExceptionInfo e
            (println (str "     Failed   " method " on " definition))
            (binding [*out* *err*] (println (ex-message e)))
            (:exit (ex-data e))))
        (finally (when unlock (unlock)))))))

(defn- definitions [] (when (fs/exists? (fs/path w "swamp")) (sort (map (comp str fs/file-name) (fs/list-dir (fs/path w "swamp"))))))

(defn- run-versions
  "Returns the stored runs of `definition` as Swamp has their data: one data name for each target, a
  version for each run of it, in the order stored."
  [definition]
  (for [[target rs] (group-by :target (runs definition))
        [i r]       (map-indexed vector rs)]
    {:model definition :name target :version (inc i) :content r}))

(defn- data-query
  "Answers a data query of the definitions `predicate` names: their run records, every version with
  `version >= 0`, else the newest of each target; or their `inflight` and `hold`. A definition where the
  test made `query-fails` fails it, and one where it made `query-hangs` makes it wait for ever, its pid in
  `$W/query-pids`."
  [predicate]
  (let [definitions (distinct (re-seq #"deploy-[a-z0-9-]+" predicate))]
    (when (some #(fs/exists? (fs/path (dir %) "query-fails")) definitions)
      (exit! 1 (json/generate-string {:error "Failed to read data: boom"} {:pretty true})))
    (when (some #(fs/exists? (fs/path (dir %) "query-hangs")) definitions)
      (spit (str (fs/path w "query-pids")) (str (pid) "\n") :append true)
      (while true (Thread/sleep 100)))
    (println (json/generate-string
              {:results (for [d definitions
                              row (cond (str/includes? predicate "version >= 0")
                                        (run-versions d)
                                        (str/includes? predicate "specName == \"run\"")
                                        (vals (into {} (map (juxt :name identity)) (run-versions d)))
                                        :else
                                        (for [[name file] [["inflight" "inflight.json"] ["hold" "hold.json"]]
                                              :let [content (read-json (fs/path (dir d) file))]
                                              :when content]
                                          {:model d :name name :content content}))]
                          row)}))))

(defn- dispatch [args]
  (when (fs/exists? (fs/path w "swamp-broken")) (exit! 1 "Error: failed to load extension @ramblurr/fleet-deploy"))
  (let [[group command & more] args]
    (case [group command]
      ["behavior" "run"]    (when-let [code (run-method more)] (System/exit code))
      ["behavior" "search"] (println (json/generate-string {:results (for [d (definitions)] {:name d :type "@ramblurr/fleet-deploy"})}))
      ["data" "query"]      (data-query (first more))
      (exit! 2 (str "fake swamp cannot " group " " command)))
    (System/exit 0)))

(defn- repo-dir
  "Returns the repository Swamp works in, as it resolves it: `--repo-dir`, else `SWAMP_REPO_DIR`, else the cwd.
  Returns `args` without `--repo-dir` with it."
  [args]
  (let [[before [_ dir & after]] (split-with #(not= "--repo-dir" %) args)]
    [(or dir (not-empty (System/getenv "SWAMP_REPO_DIR")) (System/getProperty "user.dir")) (concat before after)]))

(defn -main [& args]
  (stop-as-swamp-does!)
  (let [[repo args] (repo-dir args)]
    (log! (str "swamp " (str/join " " args) " cwd=" (System/getProperty "user.dir") " repo=" repo
               " env=" (str/join "," (sort (filter #(str/starts-with? % "SWAMP_") (keys (System/getenv)))))
               " lock-timeout=" (System/getenv "SWAMP_LOCK_TIMEOUT_MS")))
    (when-not (fs/exists? (fs/path repo ".swamp.yaml")) (exit! 1 (str "Error: not a swamp repository: " repo)))
    (dispatch args)))
