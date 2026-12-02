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
  "Shell that ignores SIGINT, runs the rest of its arguments in a process group of its own, in this
  session, writes that group's id to the file `$1`, and exits as they do once they have ended, not when
  they stop. A Ctrl-C at the terminal reaches the group of the `deploy` command, this shell's, and not
  Swamp's. Swamp keeps the terminal, which tells an engine Casey is there."
  "trap '' INT; f=$1; shift; set -m; (trap - INT; exec \"$@\") & echo $! > \"$f.new\"; mv \"$f.new\" \"$f\"; wait -f $!")

(defn runtime-dir
  "Returns this user's runtime directory."
  []
  (or (not-empty (System/getenv "XDG_RUNTIME_DIR"))
      (str "/run/user/" (str/trim (:out (p/shell {:out :string} "id" "-u"))))))

(def ^:private input-ttl-ms (* 24 3600 1000))

(defn- input-file!
  "Writes `input` of `method` of `machine` to a new file and returns it. Swamp opens it some time after it
  starts, maybe after this command has ended, so no run deletes it; each removes those a day old."
  [machine method input]
  (let [dir    (fs/path (runtime-dir) "nixcfg-deploy" "swamp-input")
        cutoff (- (System/currentTimeMillis) input-ttl-ms)]
    (fs/create-dirs dir)
    (doseq [f (fs/list-dir dir)]
      (try (when (< (.toMillis (fs/last-modified-time f)) cutoff) (fs/delete-if-exists f))
           (catch java.nio.file.NoSuchFileException _ nil)))
    (let [file (fs/create-temp-file {:dir dir :prefix (str (definition machine) "." method ".") :suffix ".json"})]
      (spit (str file) (json/generate-string input))
      (str file))))

(defn- handed-off?
  "Waits until the shell of [[own-group]] that `proc` delivers has started Swamp and said so in `started`,
  or has ended without it, and returns whether it did. Nil delivered is a shell never started."
  [proc started]
  (let [proc @proc]
    (loop []
      (cond (fs/exists? started)               true
            (or (nil? proc) (not (p/alive? proc))) (fs/exists? started)
            :else                              (do (Thread/sleep 10) (recur))))))

(defn- watching
  "Calls `f` with a promise of the process it starts in [[own-group]] with `started`. A Ctrl-C at the
  terminal reaches only this command. Once the shell has started Swamp, the first says the deploy goes on,
  and the second ends this command, 130, while Swamp still finishes the deploy and records it. Before
  that, the Ctrl-C ended the shell, so Swamp never starts, and `f` sees it end. Returns what `f` returns
  and whether a Ctrl-C stopped it before Swamp started."
  [say started f]
  (let [int  (sun.misc.Signal. "INT")
        proc (promise)
        n    (atom 0)
        cut  (atom false)
        old  (sun.misc.Signal/handle int (reify sun.misc.SignalHandler
                                           (handle [_ _]
                                             (if (handed-off? proc started)
                                               (if (= 1 (swap! n inc))
                                                 (say "interrupt" "the deploy keeps running under Swamp; Ctrl-C again to stop watching")
                                                 (System/exit 130))
                                               (reset! cut true)))))]
    (try (let [result (f proc)] [result @cut])
         (finally (sun.misc.Signal/handle int old)))))

(def ^:private foreground
  "The Swamp processes of method runs this command started and has not seen end, and whether a Ctrl-C
  came. Changes only under its lock."
  (atom {:procs #{} :interrupted? false}))

(defn interrupted?
  "Returns whether a Ctrl-C reached this command since [[handle-ctrl-c!]]."
  []
  (:interrupted? @foreground))

(defn handle-ctrl-c!
  "Handles SIGINT for the rest of this command. A Ctrl-C never ends it and starts no Swamp method run
  after it: the command waits for the Swamp runs it started to end. The first says so with `say`. Swamp
  stops a run at its next step on the first SIGINT, SIGTERM or SIGHUP, and at once on the second. With
  `forward?`, as when no terminal sent the SIGINT to Swamp too, each SIGINT goes on to each Swamp process
  as SIGTERM."
  [say forward?]
  (sun.misc.Signal/handle
   (sun.misc.Signal. "INT")
   (reify sun.misc.SignalHandler
     (handle [_ _]
       (let [{:keys [procs first?]} (locking foreground
                                      (let [first? (not (interrupted?))]
                                        (assoc (swap! foreground assoc :interrupted? true) :first? first?)))]
         (when first? (say "interrupt" "waiting for Swamp to stop; Ctrl-C again stops it at once"))
         (when forward? (run! #(.destroy ^Process %) procs)))))))

(defn- launch!
  "Starts a Swamp process with `start` and keeps it among those a Ctrl-C reaches, unless a Ctrl-C has
  come. Returns the process, or nil when it started none."
  [start]
  (locking foreground
    (when-not (interrupted?)
      (let [proc (start)]
        (swap! foreground update :procs conj (:proc proc))
        proc))))

(defn- ended!
  "Waits until Swamp process `proc` has ended, then forgets it."
  [proc]
  @proc
  (locking foreground (swap! foreground update :procs disj (:proc proc))))

(defn fate
  "Returns what became of a method run that a Ctrl-C reached, from what [[run-method!]] returned:
  `:unstarted` when Swamp never printed its `Executing` line, which it prints once it holds the lock,
  before the method runs; `:ended` when the method ended and Swamp said how; else `:unknown`, as when
  Swamp stopped at once on a second signal."
  [{:keys [executing? disposition exit]}]
  (cond (not executing?)              :unstarted
        (or disposition (< exit 128)) :ended
        :else                         :unknown))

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
  Swamp writes to files. With `detach?`, it runs in a process group of its own, and finishes the method
  and records it even when this command ends first. Without, it runs in this command's process group,
  which a Ctrl-C at the terminal reaches, and this returns only once it has ended, whatever happens; no
  run starts after a Ctrl-C (see [[handle-ctrl-c!]]).
  Returns `{:exit :disposition :error :executing? :interrupted?}`: Swamp's exit code, nil when no run
  started, the method's disposition line parsed, if it printed one, what Swamp said went wrong, whether
  Swamp printed its `Executing` line, and whether a Ctrl-C stopped a detached run before Swamp started.
  Throws when the method printed more than one disposition line."
  [repo machine method input {:keys [timeout-ms skip-reports? detach? say on-line]}]
  (let [dir (fs/create-temp-dir {:prefix "deploy-swamp."})
        [out err started] (for [n ["out" "err" "started"]] (fs/file dir n))
        argv (concat ["swamp" "behavior" "run" (definition machine) method "--no-color"]
                     (when input ["--literal-inputs" "--input-file" (input-file! machine method input)])
                     (when skip-reports? ["--skip-reports"])
                     ["--repo-dir" repo])
        start (fn [args] (apply p/process {:dir repo
                                           :env (env {"SWAMP_LOCK_TIMEOUT_MS" (str timeout-ms)})
                                           :in  ""
                                           :out :write :out-file out
                                           :err :write :err-file err}
                                args))]
    (doseq [f [dir out err started]] (.deleteOnExit (fs/file f)))
    (try
      (let [dispositions (atom [])
            executing?   (atom false)
            follow       (fn [proc]
                           (follow! out proc
                                    (fn [line]
                                      (cond
                                        (re-find #"^\s*Executing\s" line)
                                        (do (reset! executing? true)
                                            (when (not= method "status") (say "lock" (str (definition machine) " taken"))))
                                        :else
                                        (when-let [text (second (re-matches #" {6,}(\S.*)" line))]
                                          (if-let [answer (second (re-matches #"disposition (\{.*\})\s*" text))]
                                            (swap! dispositions conj (json/parse-string answer true))
                                            (when-not (re-matches chrome text) (on-line text)))))))
                           (:exit @proc))
            [exit interrupted?]
            (if detach?
              (watching say started
                        (fn [promised]
                          (let [proc (try (start (concat ["bash" "--noprofile" "--norc" "-c" own-group "bash" (str started)] argv))
                                          (catch Throwable e (deliver promised nil) (throw e)))]
                            (deliver promised proc)
                            (follow proc))))
              [(when-let [proc (launch! #(apply swamp (fn [& args] (start args)) (rest argv)))]
                 (try (follow proc) (finally (ended! proc))))
               false])]
        (when (< 1 (count @dispositions))
          (throw (ex-info (str "Swamp's " method " method printed " (count @dispositions) " disposition lines; it prints one") {})))
        {:exit         exit
         :disposition  (first @dispositions)
         :executing?   @executing?
         :interrupted? (and interrupted? (not (fs/exists? started)))
         :error        (cond (contains? #{nil 0} exit) nil
                             (= 127 exit)             "cannot run swamp: not found"
                             :else                    (error-of (slurp err)))})
      (finally (fs/delete-tree dir)))))
