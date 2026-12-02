(ns nixcfg.deploy.swamp
  "Runs the `@ramblurr/fleet-deploy` Swamp model for the `deploy` command: one `deploy-<machine>`
  definition per machine, run locally in the worktree that has `main` checked out, named to Swamp
  with `--repo-dir` whatever the environment says."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(defn definition [machine] (str "deploy-" machine))

(defn main-worktree
  "Returns the worktree of the current checkout that has `main` checked out, or nil."
  []
  (let [{:keys [exit out]} (p/shell {:out :string :err :string :continue true} "git" "worktree" "list" "--porcelain")]
    (when (zero? exit)
      (some (fn [block]
              (let [lines (str/split-lines block)]
                (when (some #{"branch refs/heads/main"} lines)
                  (some #(second (re-matches #"worktree (.+)" %)) lines))))
            (str/split out #"\n\n")))))

(defn- error-of
  "Returns what Swamp's stderr `err` says went wrong, in one line."
  [err]
  (or (some->> (str/split-lines (str err)) (keep #(second (re-matches #"Error: (.*)" %))) last
               (#(str/replace % #"; log: \S+$" "")))
      (some->> (str/split-lines (str err)) (remove str/blank?) last str/trim)
      "no output"))

(def ^:private kept
  "The `SWAMP_*` settings Swamp keeps: where its own home and configuration are."
  #{"SWAMP_HOME" "SWAMP_CONFIG_DIR"})

(defn- env
  "Returns the environment Swamp runs in: this process's without any `SWAMP_*` setting but [[kept]], as
  one could send it to another repository, server or lock, and without shell startup files, then `extra`."
  [extra]
  (merge (into {} (remove (fn [[k]] (or (#{"BASH_ENV" "ENV"} k) (and (str/starts-with? k "SWAMP_") (not (kept k))))))
               (System/getenv))
         extra))

(defn- swamp
  "Starts `swamp` with `args` through `start`, or throws a Swamp error when it cannot start."
  [start & args]
  (try (apply start "swamp" args)
       (catch java.io.IOException e
         (throw (ex-info (str "cannot run swamp: " (ex-message e)) {:swamp true})))))

(defn- read!
  "Runs read-only Swamp command `args` in `repo` and returns its JSON output, nil when it found
  nothing. Throws what Swamp says on any other failure."
  [repo & args]
  (let [{:keys [exit out err]} (apply swamp (partial p/shell {:dir repo :env (env {}) :out :string :err :string :continue true})
                                      (concat args ["--repo-dir" repo "--json"]))]
    (cond (zero? exit) (json/parse-string out true)
          (str/includes? err "not_found") nil
          :else (throw (ex-info (error-of err) {:swamp true})))))

(defn machines
  "Returns the machines that have a deploy definition, sorted."
  [repo]
  (sort (for [{:keys [name type]} (:results (read! repo "behavior" "search"))
              :when (= "@ramblurr/fleet-deploy" type)
              :let [m (second (re-matches #"deploy-(.+)" name))]
              :when m]
          m)))

(defn machine-state
  "Returns the deploy in flight and the hold of each of `machines`, as `{machine {:inflight :hold}}`.
  Takes no lock."
  [repo machines]
  (let [names (json/generate-string (map definition machines))
        rows  (:results (read! repo "data" "query"
                               (str "modelName in " names " && (name == \"inflight\" || name == \"hold\")")
                               "--select" "{\"model\": modelName, \"name\": name, \"content\": content}"))]
    (reduce (fn [state {:keys [model name content]}]
              (let [m (subs model (count "deploy-"))]
                (case name
                  "inflight" (assoc-in state [m :inflight] (:run content))
                  "hold"     (assoc-in state [m :hold] (:hold content))
                  state)))
            (zipmap machines (repeat {}))
            rows)))

(defn runs
  "Returns the newest runs of `machine`, newest first, as its deploy history report has them."
  [repo machine]
  (vec (get-in (read! repo "report" "get" "@ramblurr/deploy-history" "--model" (definition machine)) [:json :runs])))

(def ^:private chrome
  "Lines of a method's own log that the command does not show: where the log is and the method's end,
  which its disposition says better."
  #"^(deploy|collect|release)(: log: .*| succeeded| failed: .*)$")

(defn run-method!
  "Runs `method` of `machine`'s definition in `repo` with `input` as data, waiting up to `timeout-ms`
  for the machine's lock. Passes each line the method logs to `on-line`, and says when it holds the lock.
  Returns `{:exit :disposition :error}`: Swamp's exit code, the method's disposition line parsed, if
  it printed one, and what Swamp said went wrong."
  [repo machine method input {:keys [timeout-ms skip-reports? say on-line]}]
  (let [file (when input (fs/create-temp-file {:prefix "deploy-input." :suffix ".json"}))]
    (try
      (when file (spit (str file) (json/generate-string input)))
      (let [proc        (apply swamp (partial p/process {:dir repo
                                                          :env (env {"SWAMP_LOCK_TIMEOUT_MS" (str timeout-ms)})
                                                          :in  ""
                                                          :out :stream
                                                          :err :string})
                               "behavior" "run" (definition machine) method "--no-color"
                               (concat (when file ["--literal-inputs" "--input-file" (str file)])
                                       (when skip-reports? ["--skip-reports"])
                                       ["--repo-dir" repo]))
            disposition (atom nil)]
        (doseq [line (line-seq (io/reader (:out proc)))]
          (cond
            (re-find #"^\s*Executing\s" line)
            (when (not= method "status") (say "lock" (str (definition machine) " taken")))
            :else
            (when-let [text (second (re-matches #" {6,}(\S.*)" line))]
              (if-let [answer (second (re-matches #"disposition (\{.*\})\s*" text))]
                (reset! disposition (json/parse-string answer true))
                (when-not (re-matches chrome text) (on-line text))))))
        (let [{:keys [exit err]} @proc]
          {:exit exit :disposition @disposition :error (when-not (zero? exit) (error-of err))}))
      (finally (when file (fs/delete-if-exists file))))))
