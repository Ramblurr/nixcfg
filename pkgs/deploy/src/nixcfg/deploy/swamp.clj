(ns nixcfg.deploy.swamp
  "Runs the `@ramblurr/fleet-deploy` Swamp model for the `deploy` command: one `deploy-<machine>`
  definition per machine, run locally in the worktree that has `main` checked out, named to Swamp
  with `--repo-dir` whatever the environment says."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.string :as str]
   [nixcfg.deploy.remote :as remote]))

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

(defn- cannot-run-why
  "Returns why Swamp could not start, from the IOException `e` that starting it threw."
  [e]
  (if (re-find #"error=2," (str (ex-message e)))
    "cannot run swamp: not found"
    (str "cannot run swamp: " (ex-message e))))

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

(defn- swamp-env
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

(defn- answer-of
  "Returns the JSON output `out` of a read-only Swamp command that exited with `exit`. Throws what Swamp
  says went wrong otherwise: the `error` of the JSON it prints on stderr `err`, else its last error line."
  [exit out err]
  (if (zero? exit)
    (json/parse-string out true)
    (throw (ex-info (or (:error (try (json/parse-string err true) (catch Exception _ nil))) (error-of err))
                    {:swamp true}))))

(defn- read!
  "Runs read-only Swamp command `args` in `repo` and returns its JSON output, as [[answer-of]] does."
  [repo & args]
  (let [{:keys [exit out err]} (apply swamp (partial p/shell {:dir repo :env (swamp-env {}) :out :string :err :string :continue true})
                                      (concat args ["--repo-dir" repo "--json"]))]
    (answer-of exit out err)))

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

(def ^:private chrome
  "Lines of a method's own log that the command does not show: where the log is and the method's end,
  which its disposition says better."
  #"^(deploy|collect|release)(: log: .*| succeeded| failed: .*)$")

(def ^:private own-session
  "Shell that ignores SIGINT and SIGHUP, runs the rest of its arguments in a session of its own, with no
  controlling terminal, writes their pid to the file `$1`, and exits as they do once they have ended.
  Neither a Ctrl-C nor a hangup at the terminal reaches them, and nothing they start can stop on
  reading or writing it. When the `deploy` command that started it has ended by then, it closes the
  SSH control connections that command opened in `$DEPLOY_SSH_CONTROL_DIR`, each within 5 s, which
  that command closes otherwise. One that neither closes ends by itself ([[remote/persist-ms]])."
  (let [opts (-> (str/join " " (map remote/quote-arg (remote/ssh-opts "@C@")))
                 (str/replace (remote/quote-arg "ControlPath=@C@") "\"ControlPath=$c\""))]
    (str "trap '' INT HUP; f=$1; shift; (trap - INT HUP; exec setsid \"$@\" < /dev/null) & echo $! > \"$f.new\"; mv \"$f.new\" \"$f\"; wait $!; s=$?\n"
         "d=$DEPLOY_SSH_CONTROL_DIR\n"
         "if [ -n \"$d\" ] && ! kill -0 \"$PPID\" 2>/dev/null; then\n"
         "  for c in \"$d\"/cm-*; do [ ! -e \"$c\" ] || SSH_ASKPASS_REQUIRE=never timeout -k 1 5 setsid -w ssh " opts
         " -O exit deploy < /dev/null > /dev/null 2>&1; done\n"
         "  rm -rf \"$d\"\n"
         "fi\n"
         "exit $s")))

(defn- own-scope
  "Returns command `argv` run in a scope of its own, `<machine>` ([[remote/scoped]]). When the user's
  systemd manager does not answer, says with `say` what that risks and returns `argv` alone, before
  anything runs."
  [say machine argv]
  (or (remote/scoped machine argv)
      (do (say "warning" (str "no systemd user manager to run Swamp in; this deploy would not survive a restart of"
                              " the service or session that runs this command"))
          argv)))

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
  "Waits until the shell of [[own-session]] that `proc` delivers has started Swamp and said so in `started`,
  or has ended without it, and returns whether it did. Nil delivered is a shell never started."
  [proc started]
  (let [proc @proc]
    (loop []
      (cond (fs/exists? started)               true
            (or (nil? proc) (not (p/alive? proc))) (fs/exists? started)
            :else                              (do (Thread/sleep 10) (recur))))))

(defn- watching
  "Calls `f` with a promise of the process it starts in [[own-session]] with `started`. A Ctrl-C at the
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
  "The Swamp processes of method runs this command started and has not seen end, the signals that came
  (`:int`, `:term`), and whether [[handle-signals!]] has run. Changes only under its lock."
  (atom {:procs #{} :signals #{} :handling? false}))

(defn signals
  "Returns the signals that reached this command since [[note-sigint!]] or [[handle-signals!]]: `:int`,
  `:term`, or none."
  []
  (:signals @foreground))

(defn interrupted?
  "Returns whether a SIGINT or SIGTERM reached this command since [[note-sigint!]] or [[handle-signals!]]."
  []
  (boolean (seq (signals))))

(defn- on-signal
  "Notes `signal` under the lock and returns the state before and after, as `swap-vals!` does."
  [signal]
  (locking foreground (swap-vals! foreground update :signals conj signal)))

(defn note-sigint!
  "Notes each SIGINT for [[interrupted?]] instead of ending this command, until [[handle-signals!]] takes
  over or [[end-on-sigint!]] gives back the handler this replaced. Called first in `-main`, so that no
  SIGINT queues babashka's handler, which ends the command, before the command knows how it takes one."
  []
  (let [old (sun.misc.Signal/handle (sun.misc.Signal. "INT")
                                    (reify sun.misc.SignalHandler (handle [_ _] (on-signal :int))))]
    (locking foreground (swap! foreground assoc :old-int old))))

(defn end-on-sigint!
  "Gives back the SIGINT handler [[note-sigint!]] replaced, if it ran, and ends this command with 130
  when a SIGINT came meanwhile, as that handler would have."
  []
  (when-let [old (:old-int @foreground)]
    (sun.misc.Signal/handle (sun.misc.Signal. "INT") old)
    (when (interrupted?) (System/exit 130))))

(defn handle-signals!
  "Handles SIGINT and SIGTERM for the rest of this command; a later call does nothing. Neither ends it:
  after either, it starts no Swamp method run and waits for those it started to end. Swamp stops a run
  at its next step on the first SIGINT or SIGTERM; on the second it settles pending writes, releases its
  locks and exits. A Ctrl-C reaches Swamp already, as a terminal sends it to the whole foreground job, so
  no SIGINT goes on to Swamp; the first says with `say` that the command waits. Each SIGTERM goes on to
  each Swamp process not yet ended, and says so."
  [say]
  (when-not (:handling? (first (locking foreground (swap-vals! foreground assoc :handling? true))))
    (sun.misc.Signal/handle
     (sun.misc.Signal. "INT")
     (reify sun.misc.SignalHandler
       (handle [_ _]
         (let [[before] (on-signal :int)]
           (when (empty? (:signals before))
             (say "interrupt" "waiting for Swamp to end; Ctrl-C again makes it settle pending writes, release its locks and exit"))))))
    (sun.misc.Signal/handle
     (sun.misc.Signal. "TERM")
     (reify sun.misc.SignalHandler
       (handle [_ _]
         (let [[_ after] (on-signal :term)]
           (say "interrupt" "SIGTERM sent on to Swamp; waiting for it to end")
           (run! #(.destroy ^Process %) (:procs after))))))))

(defn- launch!
  "Starts a Swamp process with `start` and keeps it among those a SIGTERM goes on to, unless a signal
  has come. Returns the process, or nil when it started none. `start` must start no thread after the
  process, so that nothing can fail between the start and keeping it."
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

(def ^:private stop-grace-ms
  "How long a Swamp read that ran out of time has to end after SIGTERM, before SIGKILL."
  1000)

(defn- ended-within?
  "Waits until process `jp` has ended, at most `timeout-ms` and only until a signal comes, and returns
  whether it has ended."
  [^Process jp timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond (.waitFor jp 50 java.util.concurrent.TimeUnit/MILLISECONDS) true
            (or (interrupted?) (<= deadline (System/currentTimeMillis))) false
            :else (recur)))))

(defn- read-within!
  "Runs read-only Swamp command `args` in `repo` and returns its JSON output, as [[read!]] does, but
  waits at most `timeout-ms` for it, and only until a signal comes. Then it stops it, SIGTERM and after
  [[stop-grace-ms]] SIGKILL, and waits until it has ended. A SIGTERM that reaches this command goes on to
  it, as to a method run (see [[handle-signals!]]). Throws a Swamp error when it did not end in time, when
  a signal came, or as [[answer-of]] does."
  [repo timeout-ms & args]
  (let [dir (fs/create-temp-dir {:prefix "deploy-swamp-read."})
        [out err] (for [n ["out" "err"]] (fs/file dir n))]
    (try
      ;; Files as output, unlike strings, start no thread after the process, as [[launch!]] needs.
      (let [proc (or (launch! #(apply swamp (partial p/process {:dir repo :env (swamp-env {}) :in (fs/file "/dev/null")
                                                                :out :write :out-file out :err :write :err-file err})
                                      (concat args ["--repo-dir" repo "--json"])))
                     (throw (ex-info "not read: a signal came first" {:swamp true})))
            ^Process jp (:proc proc)
            done? (try (ended-within? jp timeout-ms)
                       (finally
                         (when (.isAlive jp)
                           (.destroy jp)
                           (when-not (.waitFor jp stop-grace-ms java.util.concurrent.TimeUnit/MILLISECONDS)
                             (.destroyForcibly jp)))
                         (ended! proc)))]
        (when-not done?
          (throw (ex-info (if (interrupted?)
                            "not read: a signal came"
                            (format "Swamp did not answer within %.1f s" (/ timeout-ms 1000.0)))
                          {:swamp true})))
        (answer-of (.exitValue jp) (slurp out) (slurp err)))
      (finally (fs/delete-tree dir)))))

(defn last-runs
  "Returns the stored run record of each target of `machines`, the newest of each, as `{machine [record]}`.
  Reads within `timeout-ms`, as [[read-within!]] does. Takes no lock."
  [repo machines timeout-ms]
  (let [rows (:results (read-within! repo timeout-ms "data" "query"
                                     (str "modelName in " (json/generate-string (map definition machines)) " && specName == \"run\"")
                                     "--select" "{\"model\": modelName, \"content\": content}"))]
    (reduce (fn [runs {:keys [model content]}] (update runs (subs model (count "deploy-")) (fnil conj []) content))
            {}
            rows)))

(defn runs
  "Returns every run of `machine` Swamp has stored, newest first: the newest version of each run, as a run
  stored `unknown` and settled later has two. Reads within `timeout-ms`, as [[read-within!]] does. Takes
  no lock."
  [repo machine timeout-ms]
  (let [rows (:results (read-within! repo timeout-ms "data" "query"
                                     (str "modelName == " (json/generate-string (definition machine))
                                          " && specName == \"run\" && version >= 0")
                                     "--select" "{\"version\": version, \"content\": content}"))]
    (->> (sort-by :version #(compare %2 %1) rows)
         (reduce (fn [runs {r :content}] (if (contains? runs (:id r)) runs (assoc runs (:id r) r))) {})
         vals
         (sort-by :id #(compare %2 %1))
         vec)))

(defn fate
  "Returns what became of a method run that a signal reached, from what [[run-method!]] returned, by what
  Swamp printed: `:not-launched` when this command started no Swamp, as a signal came first;
  `:unstarted` when Swamp never printed its `Executing` line, which it prints once it holds the lock,
  before the method runs; `:ended` when Swamp printed the method's result, a disposition line or its
  `Completed` or `Failed` line, whatever it exited with; else `:unknown`, as when Swamp stopped on a
  second signal."
  [{:keys [launched? executing? disposition result]}]
  (cond (not launched?)         :not-launched
        (not executing?)        :unstarted
        (or disposition result) :ended
        :else                   :unknown))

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

(defn- rendered
  "Returns what Swamp's gutter `line` says of how `method` of `definition` ended: `succeeded` for its
  `Completed` line, `failed` for its `Failed` line, else nil."
  [line method definition]
  (when-let [[_ status m d] (re-matches #" {0,10}(Completed|Failed) {3}(\S+) on (\S+)(?: .*)?" line)]
    (when (and (= method m) (= definition d))
      ({"Completed" "succeeded" "Failed" "failed"} status))))

(defn- disposition-of
  "Returns the one disposition of `method` in `answers`, the texts of its disposition lines, parsed, or
  nil without any. Throws when there is more than one, or one is not JSON."
  [method answers]
  (when (< 1 (count answers))
    (throw (ex-info (str "Swamp's " method " method printed " (count answers) " disposition lines; it prints one") {})))
  (some-> (first answers) (json/parse-string true)))

(defn run-method!
  "Runs `method` of `machine`'s definition in `repo` with `input` as data, waiting up to `timeout-ms`
  for the machine's lock. Passes each line the method logs to `on-line`, and says when it holds the lock.
  Swamp writes to files and reads `/dev/null`, with `env` added to its environment. With `detach?`, it
  runs in a session of its own, with no terminal, and in a systemd scope of its own ([[own-scope]]), and
  finishes the method and records it even when this command, or the service that runs it, ends first.
  Without, it runs in this command's process group, which a Ctrl-C at the terminal
  reaches, and this returns only once it has ended, whatever happens; no run starts after a signal (see
  [[handle-signals!]]).
  Returns `{:exit :disposition :result :error :executing? :launched? :interrupted?}`: Swamp's exit
  code, nil when no run started; the method's disposition line parsed, if it printed one; `succeeded`
  or `failed`, as Swamp's `Completed` or `Failed` line said, if it printed one; what Swamp said went
  wrong, nil when it exited 0, or said the method succeeded and a signal came; whether Swamp
  printed its `Executing` line; whether this command started Swamp; and whether a Ctrl-C stopped a
  detached run before Swamp started. Throws, once Swamp has ended, when the method printed more than one
  disposition line, or one that is not JSON."
  [repo machine method input {:keys [timeout-ms skip-reports? detach? say on-line env]}]
  (let [dir (fs/create-temp-dir {:prefix "deploy-swamp."})
        [out err started] (for [n ["out" "err" "started"]] (fs/file dir n))
        argv (concat ["swamp" "behavior" "run" (definition machine) method "--no-color"]
                     (when input ["--literal-inputs" "--input-file" (input-file! machine method input)])
                     (when skip-reports? ["--skip-reports"])
                     ["--repo-dir" repo])
        ;; A file as input, unlike text, starts no thread to copy it after the process.
        start (fn [args] (apply p/process {:dir repo
                                           :env (merge (swamp-env {"SWAMP_LOCK_TIMEOUT_MS" (str timeout-ms)}) env)
                                           :in  (fs/file "/dev/null")
                                           :out :write :out-file out
                                           :err :write :err-file err}
                                args))]
    (doseq [f [dir out err started]] (.deleteOnExit (fs/file f)))
    (try
      (let [answers    (atom [])
            cannot-run (atom nil)
            result     (atom nil)
            executing? (atom false)
            follow     (fn [proc]
                         (follow! out proc
                                  (fn [line]
                                    (if (re-find #"^\s*Executing\s" line)
                                      (do (reset! executing? true)
                                          (when (not= method "status") (say "lock" (str (definition machine) " taken"))))
                                      (if-let [said (rendered line method (definition machine))]
                                        (reset! result said)
                                        (when-let [text (second (re-matches #" {6,}(\S.*)" line))]
                                          (if-let [answer (second (re-matches #"disposition (\{.*\})\s*" text))]
                                            (swap! answers conj answer)
                                            (when-not (re-matches chrome text) (on-line text))))))))
                         (:exit @proc))
            [exit launched? interrupted?]
            (if detach?
              (let [[exit cut] (watching say started
                                         (fn [promised]
                                           (let [proc (try (start (own-scope say machine (concat ["bash" "--noprofile" "--norc" "-c" own-session "bash" (str started)] argv)))
                                                           (catch Throwable e (deliver promised nil) (throw e)))]
                                             (deliver promised proc)
                                             (follow proc))))]
                ;; A shell a SIGINT ended exits 130. Its handler may not have run yet; the exit says it.
                [exit true (or cut (= 130 exit))])
              (let [proc (try (launch! #(start argv)) (catch java.io.IOException e e))]
                (cond
                  (nil? proc)                           [nil false false]
                  (instance? java.io.IOException proc) (do (reset! cannot-run (cannot-run-why proc)) [127 true false])
                  :else                                 [(try (follow proc) (finally (ended! proc))) true false])))]
        {:exit         exit
         :disposition  (disposition-of method @answers)
         :result       @result
         :executing?   @executing?
         :launched?    launched?
         :interrupted? (and interrupted? (not (fs/exists? started)))
         ;; After a signal Swamp exits 1 even when the method succeeded; without one, its exit decides.
         :error        (cond (contains? #{nil 0} exit)                         nil
                             (and (= "succeeded" @result) (seq (signals)))     nil
                             @cannot-run                                       @cannot-run
                             :else                                             (error-of (slurp err)))})
      (finally (fs/delete-tree dir)))))
