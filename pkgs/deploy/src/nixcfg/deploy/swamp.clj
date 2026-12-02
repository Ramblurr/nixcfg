(ns nixcfg.deploy.swamp
  "Runs the `@ramblurr/fleet-deploy` Swamp model for the `deploy` command: one `deploy-<machine>`
  definition per machine, run locally in the worktree that has `main` checked out, named to Swamp
  with `--repo-dir` whatever the environment says."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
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
  "Runs read-only Swamp command `args` in `repo` and returns its JSON output. Throws what Swamp says
  went wrong otherwise: the `error` of the JSON it prints on stderr, else its last error line."
  [repo & args]
  (let [{:keys [exit out err]} (apply swamp (partial p/shell {:dir repo :env (env {}) :out :string :err :string :continue true})
                                      (concat args ["--repo-dir" repo "--json"]))]
    (if (zero? exit)
      (json/parse-string out true)
      (throw (ex-info (or (:error (try (json/parse-string err true) (catch Exception _ nil))) (error-of err))
                      {:swamp true})))))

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

(def ^:private history-report "@ramblurr/deploy-history")

(defn runs
  "Returns the newest runs of `machine`, newest first, as its deploy history report has them: none when
  no method of its definition has written the report yet."
  [repo machine]
  (try (vec (get-in (read! repo "report" "get" history-report "--model" (definition machine)) [:json :runs]))
       (catch clojure.lang.ExceptionInfo e
         (if (= (str "Report not found: " history-report) (ex-message e)) [] (throw e)))))

(def ^:private chrome
  "Lines of a method's own log that the command does not show: where the log is and the method's end,
  which its disposition says better."
  #"^(deploy|collect|release)(: log: .*| succeeded| failed: .*)$")

(def ^:private own-group
  "Shell that runs its arguments in a process group of their own, in this session, and exits as they do.
  A Ctrl-C at the terminal reaches the group of the `deploy` command, this shell's, which ignores it, and
  not Swamp's. Swamp keeps the terminal, which tells an engine Casey is there."
  "set -m; trap '' INT; (trap - INT; exec \"$@\") & wait $!")

(defn- follow!
  "Calls `on-line` with each line written to `file` as it comes, until `proc` has ended and every line is
  read."
  [file proc on-line]
  (with-open [in (java.io.BufferedInputStream. (java.io.FileInputStream. (str file)))]
    (let [line (java.io.ByteArrayOutputStream.)
          emit #(do (on-line (.toString line "UTF-8")) (.reset line))]
      (loop [ended? false]
        (let [b (.read in)]
          (cond (= 10 b) (do (emit) (recur ended?))
                (<= 0 b) (do (.write line b) (recur ended?))
                ended?   (when (pos? (.size line)) (emit))
                :else    (do (Thread/sleep 50) (recur (not (p/alive? proc))))))))))

(defn run-method!
  "Runs `method` of `machine`'s definition in `repo` with `input` as data, waiting up to `timeout-ms`
  for the machine's lock. Passes each line the method logs to `on-line`, and says when it holds the lock.
  Swamp runs in a process group of its own and writes to files, so it finishes the method and records
  it even when this command ends first. Returns `{:exit :disposition :error}`: Swamp's exit code, the
  method's disposition line parsed, if it printed one, and what Swamp said went wrong. Throws when the
  method printed more than one disposition line."
  [repo machine method input {:keys [timeout-ms skip-reports? say on-line]}]
  (let [dir (fs/create-temp-dir {:prefix "deploy-swamp."})
        [file out err] (for [n ["input.json" "out" "err"]] (fs/file dir n))]
    (doseq [f [dir file out err]] (.deleteOnExit (fs/file f)))
    (try
      (when input (spit file (json/generate-string input)))
      (let [proc         (apply p/process {:dir repo
                                           :env (env {"SWAMP_LOCK_TIMEOUT_MS" (str timeout-ms)})
                                           :in  ""
                                           :out :write :out-file out
                                           :err :write :err-file err}
                                  "bash" "--noprofile" "--norc" "-c" own-group "bash"
                                  "swamp" "behavior" "run" (definition machine) method "--no-color"
                                  (concat (when input ["--literal-inputs" "--input-file" (str file)])
                                          (when skip-reports? ["--skip-reports"])
                                          ["--repo-dir" repo]))
            dispositions (atom [])]
        (follow! out proc
                 (fn [line]
                   (cond
                     (re-find #"^\s*Executing\s" line)
                     (when (not= method "status") (say "lock" (str (definition machine) " taken")))
                     :else
                     (when-let [text (second (re-matches #" {6,}(\S.*)" line))]
                       (if-let [answer (second (re-matches #"disposition (\{.*\})\s*" text))]
                         (swap! dispositions conj (json/parse-string answer true))
                         (when-not (re-matches chrome text) (on-line text)))))))
        (let [{:keys [exit]} @proc
              err            (slurp err)]
          (when (< 1 (count @dispositions))
            (throw (ex-info (str "Swamp's " method " method printed " (count @dispositions) " disposition lines; it prints one") {})))
          {:exit        exit
           :disposition (first @dispositions)
           :error       (cond (zero? exit) nil
                              (= 127 exit) "cannot run swamp: not found"
                              :else (error-of err))}))
      (finally (fs/delete-tree dir)))))
