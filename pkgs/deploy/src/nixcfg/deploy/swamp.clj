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
  "The Swamp runs a Ctrl-C stops, each `{:proc :started :stop}`, the SIGINT handler there was before the
  first, and whether a Ctrl-C stopped them. Changes only under its lock."
  (atom {:runs #{} :before nil :stopping? false}))

(defn- stopping? [] (:stopping? @foreground))

(defn- stat
  "Returns the state and process group id of process `pid`, from `/proc`, or nil when there is none."
  [pid]
  (when-let [s (try (String. (java.nio.file.Files/readAllBytes (fs/path "/proc" (str pid) "stat")))
                    (catch java.io.IOException _ nil))]
    (let [[state _ppid pgrp] (str/split (str/trim (subs s (inc (str/last-index-of s ")")))) #" ")]
      {:state state :pgrp pgrp})))

(defn- live?
  "Returns whether `stat` is of a process that can still run: a stopped one can, a zombie cannot."
  [stat]
  (boolean (and stat (not (#{"Z" "X"} (:state stat))))))

(defn- group-left?
  "Returns whether a live process of process group `pgid` is left."
  [pgid]
  (boolean (some #(let [st (stat (fs/file-name %))] (and (live? st) (= pgid (:pgrp st))))
                 (filter #(re-matches #"\d+" (str (fs/file-name %))) (fs/list-dir "/proc")))))

(defn- kill-group!
  "Sends `signal` to process group `pgid`."
  [signal pgid]
  (p/shell {:continue true :out :string :err :string} "kill" signal "--" (str "-" pgid)))

(defn- empty-group!
  "SIGKILLs process group `pgid` until no live process of it is left. SIGKILL also ends a stopped one."
  [pgid]
  (while (group-left? pgid)
    (kill-group! "-KILL" pgid)
    (Thread/sleep 20)))

(defn- stop-group!
  "Stops `run`'s Swamp, when its shell started one: SIGINT to its process group, up to 2 s for Swamp to
  end, then SIGKILL to the group whether Swamp ended or not, as a process it started may stay in the
  group. Returns once no live process of the group is left. Swamp a0b6d948 only marks a first SIGINT, and
  a lock wait or method it reached goes on, so the SIGKILL is what stops it."
  [{:keys [proc started]}]
  ;; Swamp's telemetry sender starts a session of its own, so it can outlive this command. It runs no method.
  (when (handed-off? proc started)
    (let [pgid     (str/trim (slurp (str started)))
          deadline (+ (System/currentTimeMillis) 2000)]
      (kill-group! "-INT" pgid)
      (while (and (live? (stat pgid)) (< (System/currentTimeMillis) deadline)) (Thread/sleep 20))
      (empty-group! pgid))))

(def ^:private stop-all
  "SIGINT handler that stops every Swamp run of [[foreground]], once, each apart: it delivers each run's
  `:stop` a future of what its stop returned or threw."
  (reify sun.misc.SignalHandler
    (handle [_ _]
      (let [runs (locking foreground
                   (when-not (stopping?) (:runs (swap! foreground assoc :stopping? true))))]
        (doseq [run runs]
          (deliver (:stop run) (future (try (stop-group! run) (catch Throwable e e)))))))))

(defn- failed-stop
  "Returns the exception the stop of `run` threw, once it has, or nil."
  [{:keys [stop]}]
  (when (and (realized? stop) (realized? @stop) (instance? Throwable @@stop))
    (ex-info (str "cannot stop Swamp: " (ex-message @@stop)) {} @@stop)))

(defn- ended!
  "Waits until `run`'s shell has ended, which it does after Swamp, then SIGKILLs any live process left in
  Swamp's process group and waits until none is. Throws when a stop of `run` failed meanwhile."
  [{:keys [proc started] :as run}]
  (when-let [shell @proc]
    (while (= ::running (deref shell 50 ::running))
      (some-> (failed-stop run) throw)))
  (when (fs/exists? started) (empty-group! (str/trim (slurp (str started))))))

(defn- stoppable
  "Calls `launch` with the promise of `run`'s process, with `run` among the runs a Ctrl-C stops until it
  has ended (see [[ended!]]), and handles SIGINT with [[stop-all]] while there are any. Waits for the stop
  of `run` when a Ctrl-C stopped it, and throws when that stop failed. Returns what `launch` returns, or
  nil without calling it when a Ctrl-C already stopped this command's runs."
  [run launch]
  (let [int (sun.misc.Signal. "INT")
        go? (locking foreground
              (when-not (stopping?)
                (when (empty? (:runs @foreground)) (swap! foreground assoc :before (sun.misc.Signal/handle int stop-all)))
                (swap! foreground update :runs conj run)
                true))]
    (if-not go?
      (do (deliver (:proc run) nil) nil)
      (let [stopped? (atom false)]
        (try (launch (:proc run))
             (finally
               (try (ended! run)
                    (finally
                      (reset! stopped? (locking foreground
                                         (let [{:keys [runs before stopping?]} (swap! foreground update :runs disj run)]
                                           (when (empty? runs) (sun.misc.Signal/handle int before))
                                           stopping?)))))
               (when @stopped?
                 @@(:stop run)
                 (some-> (failed-stop run) throw))))))))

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
  Swamp runs in a process group of its own and writes to files. With `detach?`, it finishes the method
  and records it even when this command ends first. Without, a Ctrl-C stops it (see [[stop-group!]]),
  and once no process of its group is left this says whether the method may have run and throws, exit
  130: Swamp prints its `Executing` line once it holds the lock, before the method runs.
  Returns `{:exit :disposition :error :interrupted?}`: Swamp's exit code, the method's disposition line
  parsed, if it printed one, what Swamp said went wrong, and whether a Ctrl-C stopped a detached run
  before Swamp started. Throws when the method printed more than one disposition line."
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
                           @proc)
            launch       (fn [promised]
                           (let [proc (try (start (concat ["bash" "--noprofile" "--norc" "-c" own-group "bash" (str started)] argv))
                                           (catch Throwable e (deliver promised nil) (throw e)))]
                             (deliver promised proc)
                             (follow proc)))
            [{:keys [exit]} interrupted?]
            (if detach?
              (watching say started launch)
              (let [result (stoppable {:proc (promise) :started started :stop (promise)} launch)]
                (when (stopping?)
                  (say "interrupt" (cond (not @executing?)  (str ({"collect" "import"} method method) " of " machine " did not start")
                                         (= "status" method) (str "status of " machine " may have completed")
                                         :else              (str ({"collect" "import"} method method)
                                                                 " may have completed; check deploy status " machine)))
                  (throw (ex-info "interrupted" {:exit 130 :said true})))
                [result false]))
            err (slurp err)]
        (when (< 1 (count @dispositions))
          (throw (ex-info (str "Swamp's " method " method printed " (count @dispositions) " disposition lines; it prints one") {})))
        {:exit         exit
         :disposition  (first @dispositions)
         :interrupted? (and interrupted? (not (fs/exists? started)))
         :error        (cond (zero? exit) nil
                             (= 127 exit) "cannot run swamp: not found"
                             :else (error-of err))})
      (finally (fs/delete-tree dir)))))
