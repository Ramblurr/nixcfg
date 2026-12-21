(ns nixcfg.deploy.main
  "The `deploy` command: who, which commit, which targets, build, then each
  target through its machine's Swamp definition, or with `--direct` the engine
  itself."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.string :as str]
   [nixcfg.deploy.engine :as engine]
   [nixcfg.deploy.human :as human]
   [nixcfg.deploy.remote :as remote]
   [nixcfg.deploy.swamp :as swamp])
  (:import
   [java.time Instant ZoneOffset]
   [java.time.format DateTimeFormatter]))

(def usage
  "Usage: deploy <command> <target>... [options]

Commands
  switch          Activate now and make the boot default.
  boot            Make the boot default without activating.
  test            Activate without making the boot default.
  dry-activate    Show what activation would change.
  install         Guests: install the runner on the VM host and start the guest.
  rollback        A guest: restart onto the old runner. A host: switch to the
                  system it ran before its newest succeeded switch, boot or
                  test, as its Swamp history has it when the lock is taken.
                  A repeat does nothing.
  reboot          Reboot a host, or restart a guest's MicroVM on its VM host,
                  into what it boots now, and check its new boot. Deploys no
                  commit.
  diff            Build, copy and compare with the running system.
  build           Build only.
  status [T...]   Each machine's deploy in flight, hold, last runs and direct
                  records; all machines without targets.
  history [T] [-n N]   The newest runs of T: of a machine, its guests' too; of
                       every machine without T.
  history RUN     One run's record.
  release M --reason TEXT    Clear machine M's hold.
  import          Import the direct records waiting, into Swamp.
  --direct collect M    Finish the record of an activation a dead run left on M.

A change takes the Swamp lock of the target's machine, deploy-<machine>, in
the worktree that has main checked out. A busy or held machine is refused
before anything is built. Ctrl-C leaves a running deploy or rollback to
Swamp, which finishes and records it; a second Ctrl-C stops watching. On
release, import and status, Ctrl-C or SIGTERM starts no further Swamp run
and waits for Swamp, which stops at its next step. A second Ctrl-C makes
Swamp settle pending writes, release its locks and exit. Each SIGTERM goes
on to Swamp. Then deploy says what each run did.

For the Swamp method, each ending with a JSON disposition line
  engine          Deploy one evaluated target.
  engine-clear    Clear a run's ended activation unit once its record is stored.
  engine-fence    Refuse a run any later activation, unless it has one already.
  collect M --record-only    Read a leftover activation without clearing it. With no
                             activation, --target T --revision SHA tells what T runs
                             and whether M shows T's system (persisted). --ssh ALIAS
                             [--approval casey] route it as the run recorded.
On a target that needs Casey, each answers needs-casey and connects to
nothing, unless given --attended (a deploy Casey approved at the terminal) or,
without --unattended, run at a terminal. The Swamp method gives each one of
the two. engine-clear, engine-fence, and collect with --ssh, learn that the
target needs Casey from --approval casey.

Options, before or after the command and targets; all after -- are targets
  --wait [DUR]    Wait up to DUR (default 10m; 90s, 10m, 1h) for a busy machine.
  --direct        Deploy without Swamp: no Swamp lock, no Swamp record.
  --reason TEXT   Why Swamp is bypassed. Required with --direct.
  --rev SHA       Deploy this commit of main instead of its tip.
  --max-jobs N --cores N --show-trace    Passed to nix build.
  --format F      human: tables and progress for a person; plain: one labelled
                  fact per line, for agents and scripts. Default: human when
                  output is a terminal, else plain. NO_COLOR and TERM=dumb
                  turn colour off.
  --full          human: show package names and versions uncut, however wide.

Run from a nixcfg-private checkout. Exit codes: 0 succeeded, 1 failed,
2 needs Casey, 75 busy.")

(def changes #{"switch" "boot" "test" "dry-activate" "install" "rollback" "reboot"})

(def spec
  (merge (zipmap [:reason :rev :target-json :action :run-id :by :actor :revision :path :machine :ssh :approval :target
                  :format]
                 (repeat {:coerce :string}))
         {:max-jobs {} :cores {} :n {:coerce :long} :wait {:coerce :duration}
          :direct {:coerce :boolean} :full {:coerce :boolean} :attended {:coerce :boolean} :unattended {:coerce :boolean} :record-only {:coerce :boolean} :show-trace {:coerce :boolean}
          :help {:alias :h :coerce :boolean}}))

(defn run-id?
  "Returns whether `id` can name a run: it goes into the activation unit's Description and a file name."
  [id]
  (boolean (and (string? id) (re-matches #"[A-Za-z0-9][A-Za-z0-9._:-]*" id))))

(def ^:dynamic *json-events*
  "True in an engine command, whose output is JSON lines for the Swamp method."
  false)

(def ^:private drawing
  "The [[human/printer]] state while this command draws for a person, else nil."
  (atom nil))

(defn- print-lines [lines]
  (when (seq lines)
    (print (str (str/join "\n" lines) "\n"))
    (flush)))

(defn- draw!
  "Draws what `f` of the drawing returns, `[state lines]`, over its live line, and keeps its state."
  [f]
  (locking drawing
    (let [before @drawing
          [state lines] (f before)]
      (reset! drawing state)
      (print (human/screen before state lines))
      (flush))))

(defn say
  "Prints `text` labelled `label` as one line, in one write, so that no other line can split it. Drawing
  for a person, prints what [[human/emit]] makes of it instead. The engine forwards transient events
  to Swamp, but plain output omits them."
  [label text]
  (cond
    *json-events*            (do (print (str (json/generate-string {:label label :text text}) "\n")) (flush))
    @drawing                 (draw! #(human/emit % label text))
    (human/transient? label) nil
    :else                    (do (print (str (format "%-9s" label) " " text "\n")) (flush))))

(defn- finish-drawing!
  "Prints what the drawing still holds back."
  []
  (when @drawing
    (draw! human/finish)))

(def dispositions
  "The exit code of each answer an engine command ends with."
  {"succeeded" 0 "cleared" 0 "fenced" 0 "no-unit" 0 "failed" 1 "unknown" 1 "needs-casey" 2 "busy" 75})

(def ^:private method-exits
  "The exit code of a Swamp method's answer, by its disposition: any but these is 1."
  {"succeeded" 0 "needs-casey" 2 "busy" 75})

(defn- answer
  "Returns an engine command's answer: as `:line`, its `disposition` of run `run-id` with run `record`
  and the `:facts` of the machine, and as `:exit`, `exit`, by default the disposition's.
  [[engine-command]] prints it as the command's last line."
  [disposition run-id record & {:keys [exit facts]}]
  {:line (merge {:disposition disposition :runId run-id :record record} facts)
   :exit (or exit (dispositions disposition))})

(defn- stop! [exit & lines]
  (doseq [[label text] (partition 2 lines)] (say label text))
  (throw (ex-info "stop" {:exit exit :said true})))

(defn- sh [& args]
  (apply p/shell {:out :string :err :string :continue true} args))

(defn- terminal? [] (zero? (:exit (p/shell {:in :inherit :continue true} "test" "-t" "0"))))

(defn- who
  "Works out who is deploying from the environment, or refuses. An empty DEPLOY_BY or T3CODE_THREAD_ID
  is unset; a DEPLOY_BY that is empty as an [[engine/by-label]] is refused, and so is a
  T3CODE_THREAD_ID that holds whitespace."
  []
  (let [by     (System/getenv "DEPLOY_BY")
        thread (some-> (System/getenv "T3CODE_THREAD_ID") str/trim)]
    (cond
      (and (seq by) (str/blank? by)) (stop! 1 "refused" "DEPLOY_BY is blank; set it to who is deploying")
      (seq by)     {:actor (engine/actor-of by) :label (engine/by-label by)}
      (seq thread) (if (re-matches #"\S+" thread)
                     {:actor "agent" :label (str "t3 " thread)}
                     (stop! 1 "refused" "T3CODE_THREAD_ID holds whitespace; set DEPLOY_BY"))
      (terminal?)  {:actor "casey" :label "casey"}
      :else        (stop! 1 "refused" "cannot tell who is deploying; set DEPLOY_BY"))))

(defn- approve!
  "Refuses a deploy of a target that needs Casey without a terminal. Such a target asks for a hardware
  key touch, which is the real check; this only keeps background runs from raising that prompt."
  [target]
  (when (= "casey" (:approval target))
    (let [n (:name target)]
      (when-not (terminal?)
        (stop! 2 "refused" (str n " needs Casey") "next" (str "ask Casey to run this deploy of " n)))
      {:by "casey" :via "terminal"})))

(def ^:private private-marker
  "The path, from the top of a checkout, that only a nixcfg-private checkout has: its fleet-deploy
  definitions."
  "models/@ramblurr/fleet-deploy")

(defn- private-checkout!
  "Stops unless this runs in a checkout of nixcfg-private: a git worktree with [[private-marker]] at its
  top."
  []
  (let [{:keys [exit out]} (sh "git" "rev-parse" "--show-toplevel")]
    (when-not (and (zero? exit) (fs/directory? (fs/path (str/trim out) private-marker)))
      (stop! 1 "refused" "run deploy from a nixcfg-private checkout"))))

(defn- git [& args]
  (let [{:keys [exit out err]} (apply sh "git" args)]
    (when-not (zero? exit) (stop! 1 "error" (str/trim err)))
    (str/trim out)))

(defn revision
  "Returns the commit of main to deploy, as `{:sha :short :date :subject}`."
  [rev]
  (let [main (git "rev-parse" "--verify" "main^{commit}")
        sha  (if rev (git "rev-parse" "--verify" (str rev "^{commit}")) main)]
    (when-not (zero? (:exit (sh "git" "merge-base" "--is-ancestor" sha main)))
      (stop! 1 "refused" (str rev " is not a commit of main")))
    (zipmap [:sha :short :date :subject] (str/split (git "log" "-1" "--abbrev=8" "--format=%H%x00%h%x00%cs%x00%s" sha) #"\x00"))))

(defn- nix-eval [flake attr & args]
  (let [{:keys [exit out err]} (apply sh "nix" "eval" (str flake "#" attr) args)]
    (when-not (zero? exit)
      (stop! 1 "error" (if (str/includes? err "does not provide attribute")
                         "this checkout cannot deploy (no deployTargets output)"
                         (str "evaluating " attr " failed: " (last (str/split-lines (str/trim err)))))))
    out))

(defn- flake-url [rev]
  (str "git+file://" (git "rev-parse" "--show-toplevel") "?rev=" (:sha rev)))

(defn- targets
  "Reads each named target at commit `rev`. Refuses an unknown name, or skips it if `skip-unknown?`."
  [rev names & [skip-unknown?]]
  (let [flake (flake-url rev)
        known (set (json/parse-string (nix-eval flake "deployTargets" "--json" "--apply" "builtins.attrNames")))]
    (when-let [unknown (and (not skip-unknown?) (seq (remove known names)))]
      (stop! 1 "error" (str "unknown target " (str/join ", " unknown) "; known: " (str/join " " (sort known)))))
    (pmap #(json/parse-string (nix-eval flake (str "deployTargets." %) "--raw") true) (filter known names))))

(defn- installables [flake target steps]
  (let [attrs {[:system]        "system.build.toplevel"
               [:guest :switch]  "microvm.deploy.sshSwitch"
               [:guest :install] "microvm.deploy.installOnHost"}]
    (map #(str flake "#nixosConfigurations." (:name target) ".config." (attrs %) "^out")
         (if steps (engine/artifact-paths steps) [[:system]]))))

(defn- build! [paths opts]
  (when (seq paths)
    (let [start (System/currentTimeMillis)
          flags (concat (when-let [j (:max-jobs opts)] ["--max-jobs" (str j)])
                        (when-let [c (:cores opts)] ["--cores" (str c)])
                        (when (:show-trace opts) ["--show-trace"]))
          {:keys [exit]} (apply p/shell {:out :string :err :inherit :continue true}
                                "nix" "build" "--no-link" "--print-out-paths"
                                (concat flags paths))]
      (when-not (zero? exit) (stop! 1 "error" "build failed"))
      (say "build" (format "%.1f s" (/ (- (System/currentTimeMillis) start) 1000.0))))))

(defn run-id [target]
  (str (.format (.withZone (DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss'Z'") ZoneOffset/UTC) (Instant/now))
       "-" target "-" (format "%04x" (rand-int 0x10000))))

(def direct-dir
  (str (fs/path (or (System/getenv "XDG_STATE_HOME") (fs/path (fs/home) ".local" "state")) "nixcfg-deploy" "direct")))

(defn- direct-file [id] (str (fs/path direct-dir (str id ".json"))))

(defn- say-saved [id] (say "DIRECT" (str "saved " (str/replace (direct-file id) (str (fs/home)) "~"))))

(defn save-direct! [record]
  (fs/create-dirs direct-dir)
  (let [file (direct-file (:id record))
        tmp  (fs/create-temp-file {:dir direct-dir :prefix (str "." (:id record) ".") :suffix ".tmp"})]
    (spit (str tmp) (json/generate-string record {:pretty true}))
    (fs/move tmp file {:replace-existing true :atomic-move true})))

(defn- direct-record-in
  "Returns the direct record in `file`, or nil when it is not a run record ([[engine/run-record?]])
  whose id is the file's name."
  [file]
  (let [record (try (json/parse-string (slurp (str file)) true) (catch Exception _ nil))]
    (when (and (engine/run-record? record) (= (str (fs/file-name file)) (str (:id record) ".json")))
      record)))

(defn- read-direct-file
  "Returns the direct record in `file`, or nil when [[direct-record-in]] takes none. Says so and leaves
  such a file in place, for a person to look at."
  [file]
  (or (direct-record-in file)
      (do (say "warning" (str "ignoring direct record " file ": not a run record named for its run id")) nil)))

(defn- read-direct [id]
  (when (fs/exists? (direct-file id)) (read-direct-file (direct-file id))))

(defn- save-collected!
  "Saves `record` as collect finishes it. Moves a file of its run that is no run record aside first, to
  `<id>.json.invalid`, for a person to look at. When anything has that name, it stops, saving nothing."
  [record]
  (let [file   (direct-file (:id record))
        backup (str file ".invalid")
        taken  #(stop! 1 "error" (str "cannot keep the invalid record of run " (:id record) ": " backup
                                      " exists; move it away, then collect again"))]
    (when (and (fs/exists? file) (nil? (direct-record-in file)))
      (when (fs/exists? backup {:nofollow-links true}) (taken))
      (try (java.nio.file.Files/move (fs/path file) (fs/path backup) (make-array java.nio.file.CopyOption 0))
           (catch java.nio.file.FileAlreadyExistsException _ (taken)))
      (say "DIRECT" (str "kept the invalid record as " (str/replace backup (str (fs/home)) "~"))))
    (save-direct! record)))

(defn- unfinished-direct
  "Returns the direct records of runs on `machine` that have no verdict and were not collected."
  [machine]
  (for [f (when (fs/exists? direct-dir) (sort (map str (fs/glob direct-dir "*.json"))))
        :let [r (read-direct-file f)]
        :when (and r (= machine (:machine r)) (contains? #{nil "unknown"} (:outcome r)) (nil? (:collected r)))]
    r))

(defn- make-io [say save clear?]
  (let [interrupts (atom 0) watching (atom nil)]
    (sun.misc.Signal/handle (sun.misc.Signal. "INT")
                            (reify sun.misc.SignalHandler
                              (handle [_ _]
                                (let [n (swap! interrupts inc)]
                                  (cond (and (= 1 n) @watching)
                                        (say "interrupt" (str "activation keeps running on " @watching "; Ctrl-C again to stop watching"))
                                        (and (< 1 n) (not @watching)) (System/exit 130))))))
    {:say say :save save :clear? clear? :interrupts interrupts :watching watching}))

(defn- swamp-repo
  "Returns the worktree Swamp runs in: the one of this checkout that has main checked out."
  []
  (or (swamp/main-worktree)
      (stop! 1 "error" "no worktree of this checkout has main checked out; Swamp runs there")))

(defn- swamp-read
  "Returns `(f)`, which reads Swamp, or stops with what Swamp said went wrong, and with `next` when given."
  [f & [hint]]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (if (:swamp (ex-data e))
           (apply stop! 1 "swamp" (ex-message e) (when hint ["next" hint]))
           (throw e)))))

(defn- program
  "Returns this program's path, which the Swamp method runs as the engine."
  []
  (let [path (System/getenv "DEPLOY_PROGRAM")]
    (if (and (seq path) (fs/absolute? path))
      path
      (stop! 1 "error" "cannot tell this program's own path; set DEPLOY_PROGRAM"))))

(defn- commit-line [revision]
  (cond (:short revision) (str/join " " ((juxt :short :date :subject) revision))
        (:sha revision)   (str (:sha revision) " (date and subject not recorded)")
        :else             "unknown"))

(defn- holder-lines
  "Returns, as label and text pairs, the deploy `run` in flight on `machine` and what to do next."
  [machine run hint]
  ["busy" machine
   "holder" (str (get-in run [:by :label]) " (" (get-in run [:by :actor]) ")")
   "doing" (str (:action run) " " (:target run))
   "revision" (commit-line (:revision run))
   "since" (str (:startedAt run) ", " (:reached run))
   "run" (:id run)
   "next" hint])

(defn- refuse-busy!
  "Refuses before anything is built when the machine of a target of `ts` is held, or, unless `wait?`,
  has a deploy in flight. `again` is the command line that waits for it."
  [repo ts again wait?]
  (let [machines (distinct (map :machine ts))
        state    (swamp-read #(swamp/machine-state repo machines)
                             (str "if Swamp is broken: " again " --direct --reason \"...\""))]
    (doseq [m machines
            :let [{:keys [inflight hold]} (state m)]]
      (when hold
        (stop! 75 "held" m "run" (:run hold) "since" (:since hold) "why" (or (:note hold) (:reason hold))
               "next" (str "deploy release " m " --reason \"...\"")))
      (when inflight
        (if wait?
          (say "busy" (str m ", run " (:id inflight) "; waiting for it"))
          (apply stop! 75 (holder-lines m inflight (str again " --wait"))))))))

(defn- say-lock-busy
  "Says who holds the lock of `machine`, which Swamp gave up waiting for with `error`, and returns 75."
  [repo machine error again]
  (let [run (try (:inflight (get (swamp/machine-state repo [machine]) machine)) (catch Exception _ nil))]
    (if run
      (doseq [[label text] (partition 2 (holder-lines machine run (str again " --wait")))] (say label text))
      (do (say "busy" (str (swamp/definition machine) ": " error))
          (say "next" (str again " --wait"))))
    75))

(defn- say-line
  "Prints `line` of a Swamp method's log, as [[say]] would its label and text when drawing for a person."
  [line]
  (cond @drawing                                        (apply say (human/parse-line line))
        (human/transient? (first (human/parse-line line))) nil
        :else                                           (do (println line) (flush))))

(defn- on-exit
  "Runs `cleanup` when this process ends, and returns a function that cancels that, unless the process
  is ending already."
  [cleanup]
  (let [hook (Thread. ^Runnable cleanup)]
    (.addShutdownHook (Runtime/getRuntime) hook)
    #(try (.removeShutdownHook (Runtime/getRuntime) hook) (catch IllegalStateException _ nil))))

(defn- with-runtime-file
  "Calls `f` with `content` written atomically to `file`, which warnings call `what`, and removes the file
  when `f` returns or the process ends first. The removal is in place before the file appears, and a
  removal at the end waits for a write in progress and stops any later one. A file it cannot write is a
  warning, and one it cannot remove is a warning on stderr: neither changes what `f` returns."
  [what file content f]
  (let [lock   (Object.)
        ended  (volatile! false)
        remove #(locking lock
                  (vreset! ended true)
                  (try (fs/delete-if-exists file) true
                       (catch Exception e
                         (binding [*out* *err*] (println "warning: cannot remove" what (str file) (ex-message e)))
                         false)))
        cancel (on-exit remove)]
    (try (locking lock
           (when-not @ended
             (try
               (fs/create-dirs (fs/parent file))
               (let [tmp (fs/create-temp-file {:dir (fs/parent file) :prefix (str "." (fs/file-name file) ".") :suffix ".tmp"})]
                 (spit (str tmp) content)
                 (fs/move tmp file {:replace-existing true :atomic-move true}))
               (catch Exception e (say "warning" (str "cannot write " what " " file ": " (ex-message e)))))))
         (f)
         (finally (when (remove) (cancel))))))

(defn- pid [] (.pid (java.lang.ProcessHandle/current)))

(defn- reach!
  "Opens a control connection in [[remote/*control-dir*]] to the machine of each of targets `ts`, a
  guest's VM host, but this host, for `action` by `by`. SSH may ask here for a key touch or show a
  check URL, once per deploy: nothing later can ask. While it may, tower reads who waits from this
  process's connect file in the runtime directory. Stops, before any lock or run, when it cannot open
  one within [[remote/auth-ms]]. This command keeps each in use while it runs ([[remote/keep-open!]]) and closes
  them at its end; one it leaves behind ends by itself once the run's SSH traffic stops."
  [ts action by]
  (doseq [[machine alias] (distinct (map (juxt :machine :ssh) ts))
          :when (not (remote/local? machine))]
    (say "connect" (str machine " as root@" alias))
    (when-let [why (with-runtime-file "the connect file"
                     (fs/path (swamp/runtime-dir) "nixcfg-deploy" (str "connect-" (pid) ".json"))
                     (json/generate-string {:machine machine :alias alias :by (:label by) :action action
                                            :since (str (java.time.Instant/now))})
                     #(remote/open! remote/*control-dir* machine alias))]
      (stop! 1 "refused" (str "could not reach " machine ": " why)))
    (remote/keep-open! remote/*control-dir* alias)))

(defn- with-connections
  "Calls `f` with [[remote/*control-dir*]] bound to a new directory, and closes the connections opened
  there when `f` returns, or with `on-exit?` when this command ends first, or when that close left the
  directory behind. Without it, a Swamp run this
  command leaves behind closes them once it ends ([[swamp/run-method!]]). A connection nobody closes
  ends [[remote/persist-ms]] after its last session."
  [on-exit? f]
  (let [dir    (remote/control-dir!)
        cancel (when on-exit? (on-exit #(remote/close-all! dir)))]
    (try (binding [remote/*control-dir* dir] (f))
         (finally (remote/close-all! dir)
                  (when (and cancel (not (fs/exists? dir))) (cancel))))))

(defn- through-swamp!
  "Deploys `t` with `action` through its machine's Swamp definition and returns the exit code of the
  method's disposition: 0 succeeded, 75 busy or held, 2 needs Casey, else 1. `again` is the command line."
  [repo t action {:keys [rev by approval reason wait-ms engine again]}]
  (let [m     (:machine t)
        input (cond-> {:target (:name t) :action action :revision rev :by by
                       :targetJson (json/generate-string t) :engine engine}
                approval (assoc :approval approval)
                (not (str/blank? reason)) (assoc :reason reason))
        {:keys [exit disposition error interrupted?]} (swamp/run-method! repo m "deploy" input
                                                                         {:timeout-ms wait-ms :detach? true :say say :on-line say-line
                                                                          :env {remote/control-env remote/*control-dir*}})]
    (cond
      interrupted? (do (say "interrupt" "Swamp never started; nothing was deployed") 130)
      disposition (do (when (and (nil? (:record disposition)) (:reason disposition))
                        (say (case (:disposition disposition) "busy" "busy" "needs-casey" "refused" "error") (:reason disposition)))
                      (get method-exits (:disposition disposition) 1))
      (= 75 exit) (say-lock-busy repo m error again)
      :else       (do (say "swamp" error)
                      (say "next" (str "if Swamp is broken: " again " --direct --reason \"...\""))
                      1))))

(defn- deploy! [action names {:keys [direct reason rev wait-ms wait?] :as opts}]
  (when (and direct (changes action) (str/blank? reason))
    (stop! 1 "refused" "--direct needs --reason \"...\""))
  (when (and rev (= "reboot" action))
    (stop! 1 "refused" "a reboot deploys no commit; drop --rev"))
  (let [swamp?   (and (changes action) (not direct))
        repo     (when swamp? (swamp-repo))
        engine   (when swamp? (program))
        again    (str "deploy " action " " (str/join " " names))
        by       (when (not= "build" action) (who))
        reboot?  (= "reboot" action)
        rev      (revision rev)
        _        (when-not reboot? (say "revision" (commit-line rev)))
        ts       (targets rev (distinct names))
        ;; The machine's Swamp definition picks a host rollback's system, under its lock.
        back?    #(and swamp? (= "rollback" action) (not (engine/guest? %)))
        steps    (when (changes action) (mapv #(when-not (back? %) (engine/plan % action)) ts))
        _        (when swamp? (refuse-busy! repo ts again wait?))
        approval (when by (mapv approve! ts))
        flake    (flake-url rev)
        builds   (mapcat (fn [t s] (when-not (back? t) (installables flake t s)))
                         ts (or steps (repeat nil)))]
    (if (= "build" action)
      (do (build! builds opts) 0)
      (with-connections (not swamp?)
        #(do
           (reach! ts action by)
           (when (and (changes action) direct)
             (say "DIRECT" "no Swamp lock, no Swamp record")
             (say "DIRECT" "the activation unit on each machine still guards it"))
           (build! builds opts)
           (cond
             swamp?
             (reduce (fn [_ [t ok]]
                       (say "target" (str (:name t) (if (engine/guest? t) (str " (guest on " (:machine t) ")") " (host)")))
                       (let [exit (through-swamp! repo t action {:rev (when-not reboot? rev) :by by :approval ok :reason reason :wait-ms wait-ms
                                                                 :engine engine :again again})]
                         (if (zero? exit) 0 (reduced exit))))
                     0 (map vector ts approval))
             (changes action)
             (let [io (make-io say save-direct! true)]
               (reduce (fn [_ [t ok]]
                         (say "target" (str (:name t) (when (engine/guest? t) (str " (guest on " (:machine t) ")"))))
                         (let [id (run-id (:name t))
                               {:keys [exit saved?]} (engine/run-target! t action (engine/new-record t action {:id id :rev (when-not reboot? rev) :by by :approval ok
                                                                                                               :path "direct" :reason reason})
                                                                         io)]
                           (say "run" id)
                           (when saved? (say-saved id))
                           (if (zero? exit) 0 (reduced exit))))
                       0 (map vector ts approval)))
             :else
             (do (doseq [t ts] (say "target" (:name t)) (engine/diff! t say)) 0)))))))

(defn- machines-named
  "Returns the machines of `names`: a name with a deploy definition is its machine, any other a target
  evaluated at main for its machine."
  [repo names]
  (let [known     (set (swamp-read #(swamp/machines repo)))
        evaluated (when-let [others (seq (remove known names))]
                    (into {} (map (juxt :name :machine)) (targets (revision nil) (distinct others))))]
    (distinct (map #(if (known %) % (evaluated %)) names))))

(defn- pmap!
  "Returns `(f x)` for each of `xs`, computed in parallel by at most a few threads, ncpu + 2, each taking
  the next `x` when it is free. Waits until every thread it started has ended, however a call ended, even
  when one thread could not start, then throws the first Throwable a call threw, as it was thrown."
  [f xs]
  (let [xs      (vec xs)
        taken   (atom -1)
        results (atom {})
        work    #(loop []
                   (let [i (swap! taken inc)]
                     (when (< i (count xs))
                       (swap! results assoc i (try (f (xs i)) (catch Throwable e e)))
                       (recur))))
        started (volatile! [])]
    (try (dotimes [_ (min (count xs) (+ 2 (.availableProcessors (Runtime/getRuntime))))]
           (vswap! started conj (future (work))))
         (finally (run! deref @started)))
    (mapv #(let [r (@results %)] (if (instance? Throwable r) (throw r) r)) (range (count xs)))))

(defn- say-err
  "Says `text` on stderr, apart from the output a command reads."
  [label text]
  (binding [*out* *err*]
    (if-let [{:keys [err-term]} @drawing]
      (print-lines (second (human/emit (human/printer err-term) label text)))
      (say label text))))

(defn- cut-short?
  "Says with `say`, when a signal reached this command and Swamp printed no result of `run` of `method`
  of `machine`, how far it came. Returns whether it said so. [[swamp/fate]] tells which."
  [say method machine run]
  (when (swamp/interrupted?)
    (when-let [text (case (swamp/fate run)
                      :not-launched "not started (interrupted)"
                      :unstarted    "did not start"
                      :unknown      (str "may have completed; check deploy status " machine)
                      nil)]
      (say "interrupt" (str method " of " machine " " text))
      true)))

(def ^:private status-read-ms
  "How long status waits for the run records it draws commit and age from, for a person."
  3000)

(def ^:private history-read-ms
  "How long history waits for the runs of one machine."
  30000)

(defn- status-read
  "Returns what became of status `run` of `machine`: `:problem`, what went wrong, nil when nothing did, and
  `:cut?`, whether a signal cut it short. Says on stderr how far such a run came."
  [{:keys [machine error unread] :as run}]
  (cond unread                                    {:problem (str "cannot read what Swamp printed: " unread)}
        (cut-short? say-err "status" machine run) {:cut? true}
        :else                                     {:problem error}))

(defn- last-runs
  "Returns the newest run record of each target of machine names `machines`, as [[swamp/last-runs]] does,
  for the commit and age a person's status shows, or nil when Swamp does not give them within
  [[status-read-ms]] or a signal came."
  [repo machines]
  (when-not (swamp/interrupted?)
    (try (swamp/last-runs repo machines status-read-ms) (catch Exception _ nil))))

(defn- status!
  "Says the state of each machine of `names`, or of every machine without any, once every status run has
  ended."
  [names]
  (let [repo     (swamp-repo)
        human?   (some? @drawing)
        machines (if (seq names) (machines-named repo names) (swamp-read #(swamp/machines repo)))
        results  (pmap! (fn [m]
                          (let [lines (atom [])
                                run   (try (swamp/run-method! repo m "status" nil {:timeout-ms 1000 :skip-reports? true
                                                                                   :say say-err
                                                                                   :on-line #(swap! lines conj %)})
                                           (catch Exception e
                                             {:unread (or (some-> (ex-message e) str/split-lines first) (str e))}))]
                            (assoc run :machine m :lines @lines)))
                        machines)
        read     #(merge % (status-read %))]
    (if human?
      (let [results (mapv read results)
            runs    (last-runs repo machines)]
        (print-lines (human/status-lines (:term @drawing) (java.time.Instant/now)
                                         (mapv #(assoc % :runs (get runs (:machine %))) results)
                                         :records? (some? runs)))
        (if (some :problem results) 1 0))
      (reduce (fn [exit {:keys [machine lines] :as run}]
                (say "machine" machine)
                (run! say-line lines)
                (if-let [problem (:problem (read run))]
                  (do (say "swamp" problem) 1)
                  exit))
              0 results))))

(defn- run-facts
  "Returns the facts of run record `r`, one per line, as label and text pairs."
  [r]
  (cond-> [["run" (:id r)]
           ["target" (str (:target r) (when (= "guest" (:kind r)) (str " (guest on " (:machine r) ")")))]
           ["action" (:action r)]
           ["outcome" (:outcome r)]
           ["commit" (commit-line (:revision r))]
           ["by" (get-in r [:by :label])]
           ["path" (:path r)]
           ["started" (str (:startedAt r))]]
    (:rollback r)  (conj ["to" (str (get-in r [:rollback :to]) ", undoing run " (get-in r [:rollback :of]))])
    (:reason r)    (conj ["reason" (:reason r)])
    (:error r)     (conj ["error" (:error r)])
    (:collected r) (conj ["collected" (str "by " (get-in r [:collected :by]) " at " (get-in r [:collected :at]))])))

(defn- run-named?
  "Returns whether `name` names a run, as its id does, not a target."
  [name]
  (boolean (re-matches #"\d{8}T\d{6}Z-.+-[0-9a-f]{4}" (str name))))

(defn- detail-facts
  "Returns what the card of run record `r` adds to its [[run-facts]]: what its checks could not tell, and
  a pending reboot, as label and text pairs."
  [r]
  (cond-> []
    (seq (get-in r [:checks :incomplete])) (conj ["checks" (human/incomplete-text r)])
    (get-in r [:checks :rebootPending])    (conj ["reboot" human/reboot-text])))

(defn- read-runs
  "Returns the stored runs of each of `machines`, as `{:runs}`, or for a machine Swamp cannot read,
  `{:machine :error}`."
  [repo machines]
  (pmap! (fn [m] (try {:runs (swamp/runs repo m history-read-ms)}
                      (catch clojure.lang.ExceptionInfo e
                        (if (:swamp (ex-data e)) {:machine m :error (ex-message e)} (throw e)))))
         machines))

(defn- say-unread
  "Names each machine of `reads` that Swamp could not read, and returns them."
  [reads]
  (let [unread (filter :error reads)]
    (doseq [{:keys [machine error]} unread] (say "swamp" (str machine ": " error)))
    unread))

(defn- history-of-run!
  "Says the record of run `id`, which Swamp has stored for some machine. Looks in every machine it can
  read, and names each it cannot."
  [repo id]
  (let [reads (read-runs repo (swamp-read #(swamp/machines repo)))
        r     (some (fn [{:keys [runs]}] (some #(when (= id (:id %)) %) runs)) reads)]
    (cond
      r       (do (if @drawing
                    (print-lines (human/run-lines (:term @drawing) (java.time.Instant/now) r))
                    (doseq [[label text] (concat (run-facts r) (detail-facts r) (map #(vector "changes" %) (:changes r)))]
                      (say label text)))
                  0)
      :else   (let [unread (say-unread reads)]
                (stop! 1 "error" (str "no run " id (if (seq unread) " on any machine Swamp could read" " on any machine")))))))

(defn- history!
  "Says the newest `n` runs of `name`: every run on it when it is a machine, guests' too, else the runs of
  target `name`; of every machine without a name; or the record of the run `name` names. Names each
  machine Swamp cannot read, and fails only when it can read none."
  [names n]
  (when (< 1 (count names)) (stop! 1 "error" "history takes at most one target"))
  (let [repo   (swamp-repo)
        [name] names]
    (if (run-named? name)
      (history-of-run! repo name)
      (let [known    (swamp-read #(swamp/machines repo))
            machine? (some #{name} known)
            machines (cond (nil? name) known
                           machine?    [name]
                           :else       (distinct (map :machine (targets (revision nil) [name]))))
            reads    (read-runs repo machines)
            unread   (say-unread reads)
            runs     (->> (mapcat :runs reads)
                          (filter #(cond (nil? name) true
                                         machine?    (= name (:machine %))
                                         :else       (= name (:target %))))
                          (sort-by :id #(compare %2 %1))
                          (take (or n 20)))]
        (cond
          (and (seq reads) (every? :error reads)) 1
          (empty? runs) (do (say "history" (if (seq unread) "no runs on the machines Swamp could read" "no runs")) 0)
          @drawing      (do (print-lines (human/history-lines (:term @drawing) (java.time.Instant/now) runs)) 0)
          :else         (do (doseq [[i r] (map-indexed vector runs)]
                              (when (pos? i) (println))
                              (doseq [[label text] (run-facts r)] (say label text)))
                            0))))))

(defn- release! [names {:keys [reason wait-ms]}]
  (when-not (= 1 (count names)) (stop! 1 "error" "use deploy release <machine> --reason \"...\""))
  (when (str/blank? reason) (stop! 1 "refused" "release needs --reason \"...\""))
  (let [[machine] names
        by        (who)
        repo      (swamp-repo)
        {:keys [exit error] :as run} (swamp/run-method! repo machine "release" {:reason reason :by by}
                                                        {:timeout-ms wait-ms :say say :on-line say-line})]
    (cond (cut-short? say "release" machine run) 130
          (nil? error) 0
          (= 75 exit)  (say-lock-busy repo machine error (str "deploy release " machine " --reason \"...\""))
          :else        (do (say "swamp" error) 1))))

(defn- waiting-direct
  "Returns the finished direct records that wait to be imported into Swamp."
  []
  (for [f (when (fs/exists? direct-dir) (sort (map str (fs/glob direct-dir "*.json"))))
        :let [r (direct-record-in f)]
        :when (:outcome r)]
    r))

(defn- import!
  "Imports the waiting direct records into Swamp, through the collect method of each machine they are of,
  naming each machine it could not import. Returns 0 when all are imported, 1 when a collect failed, else
  75 when a machine's lock stayed taken or an orphan still runs there, 2 when one needs Casey."
  [{:keys [wait-ms]}]
  (let [machines (sort (distinct (map :machine (waiting-direct))))]
    (if (empty? machines)
      (do (say "import" "no direct records wait") 0)
      (let [repo  (swamp-repo)
            exits (doall
                   (for [m machines]
                     (let [_ (say "import" m)
                           {:keys [exit disposition error] :as run} (swamp/run-method! repo m "collect" nil
                                                                                       {:timeout-ms wait-ms :say say :on-line say-line})
                           answer (:disposition disposition)
                           why    (str m ": " (or (:reason disposition) answer))]
                       (cond (cut-short? say "import" m run)  130
                             (= "succeeded" answer)           0
                             (#{"busy" "needs-casey"} answer) (do (say "deferred" why) (method-exits answer))
                             disposition                      (do (say "failed" why) 1)
                             (= 75 exit)                      (say-lock-busy repo m error "deploy import")
                             :else                            (do (say "swamp" (str m ": " error)) 1)))))]
        (if (some #{1} exits) 1 (apply max exits))))))

(defn- remind-direct!
  "Says how many finished direct records wait to be imported into Swamp, when any do."
  []
  (let [n (count (waiting-direct))]
    (when (pos? n) (say "direct" (str n (if (= 1 n) " run" " runs") " not in Swamp yet")))))

(defn- duration-ms
  "Returns duration `d`, such as 90s, 10m or 1h, in ms, or nil when `d` is not one."
  [d]
  (when-let [[_ n unit] (re-matches #"(\d+)(ms|s|m|h)" (str d))]
    (* (parse-long n) ({"ms" 1 "s" 1000 "m" 60000 "h" 3600000} unit))))

(def ^:private option-keys
  "The option of [[spec]] each spelling names: `--name`, and `-x` for a one-letter name or alias."
  (into {} (for [[k {:keys [alias]}] spec
                 flag (cond-> [(str "--" (name k))]
                        (= 1 (count (name k))) (conj (str "-" (name k)))
                        alias                  (conj (str "-" (name alias))))]
             [flag k])))

(defn- option-value
  "Returns `{:value}`, the value of option `k`, given as `flag`, from its text `raw`, nil when it has none,
  or `{:error}` when the option does not take `raw`."
  [k flag raw]
  (let [refuse #(hash-map :error (str flag " " %))]
    (case (:coerce (spec k))
      :boolean  (case raw (nil "true") {:value true} "false" {:value false} (refuse "takes true or false"))
      :long     (if-let [n (parse-long (str raw))] {:value n} (refuse "takes a number"))
      :duration (if-let [ms (if (nil? raw) 600000 (duration-ms raw))]
                  {:value ms}
                  (refuse "takes a duration such as 90s, 10m or 1h"))
      {:value raw})))

(defn- parse-command-line
  "Returns command line `args` as `{:args :opts}`. Up to the first `--`, an argument that names an option
  of [[spec]] is that option wherever it stands, and an option that takes a value takes it after `=`, or
  the next argument as it is; `--wait` takes the next only when it is a duration. Any other argument
  that starts with `-` is an error, and every other argument, and all after `--`, are arguments. On an
  error, returns what it read before, with `:error`, what went wrong."
  [args]
  (loop [[a & more :as left] args parsed {:args [] :opts {}}]
    (let [[flag given] (str/split (str a) #"=" 2)
          k            (option-keys flag)
          coerce       (:coerce (spec k))]
      (cond
        (empty? left) parsed
        (= "--" a)    (update parsed :args into more)
        k             (let [takes-next? (and (nil? given) (not= :boolean coerce)
                                             (or (not= :duration coerce) (duration-ms (first more))))]
                        (if (and takes-next? (empty? more))
                          (assoc parsed :error (str flag " needs a value"))
                          (let [{:keys [value error]} (option-value k flag (if takes-next? (first more) given))]
                            (if error
                              (assoc parsed :error error)
                              (recur (if takes-next? (rest more) more) (assoc-in parsed [:opts k] value))))))
        (re-matches #"-.+" a) (assoc parsed :error (str "unknown option " a "; run deploy --help"))
        :else         (recur more (update parsed :args conj a))))))

(defn- output-terminal?
  "Returns whether this process's output `fd`, 1 or 2, is a terminal."
  [fd]
  (zero? (:exit (p/shell {:out :inherit :err :inherit :continue true} "test" "-t" (str fd)))))

(defn- columns
  "Returns the columns of the terminal this process reads from, else of `COLUMNS` in `env`, else 80."
  [env]
  (let [positive #(when (and % (pos? %)) %)]
    (or (some-> (p/shell {:in :inherit :out :string :err :string :continue true} "stty" "size")
                :out str/trim (str/split #" ") second parse-long positive)
        (some-> (get env "COLUMNS") str/trim parse-long positive)
        80)))

(defn- draw-for!
  "Starts drawing for a person when `format` is `human`, or, without one, when output is a terminal,
  as wide as its [[columns]], with package changes uncut when `full?`. Refuses any other format."
  [format full?]
  (when-not (contains? #{nil "human" "plain"} format)
    (stop! 1 "error" "--format takes human or plain"))
  (when (or (= "human" format) (and (nil? format) (output-terminal? 1)))
    (let [env (System/getenv)]
      (reset! drawing (assoc (human/printer (assoc (human/terminal (output-terminal? 1) env)
                                                   :width (columns env) :full? (true? full?)))
                             :err-term (human/terminal (output-terminal? 2) env))))))

(defn- attended?
  "Returns whether someone at a terminal started this. The Swamp method says which: `--attended` for a
  deploy that Casey approved at the terminal, else `--unattended`, whatever terminal it has. With
  neither, as when run by hand, whether this process has a controlling terminal. Refuses both."
  [{:keys [attended unattended]}]
  (when (and (true? attended) (true? unattended))
    (stop! 1 "error" "takes --attended or --unattended, not both"))
  (cond (true? attended)   true
        (true? unattended) false
        :else              (try (.close (java.io.FileInputStream. "/dev/tty")) true (catch Exception _ false))))

(defn- unattended-casey
  "Answers `needs-casey` for run `run-id` when `approval` is Casey's and nobody started this at a
  terminal ([[attended?]] of `opts`), as for a scheduled sweep. Returns nil otherwise."
  [approval what run-id opts]
  (when (and (not (attended? opts)) (= "casey" approval))
    (say "refused" (str what " needs Casey"))
    (answer "needs-casey" run-id nil)))

(def ^:private outcome-dispositions
  {"succeeded" "succeeded" "failed" "failed" "failed-before-activation" "failed" "unknown" "unknown"})

(defn- need!
  "Refuses engine command `command` unless `opts` has each of `ks` as text, and a run id that
  [[run-id?]] takes where it has `:run-id`."
  [command opts & ks]
  (when-let [missing (seq (remove #(and (string? (opts %)) (not (str/blank? (opts %)))) ks))]
    (stop! 1 "error" (str command " needs " (str/join ", " (map #(str "--" (name %)) missing)))))
  (when (and (contains? opts :run-id) (not (run-id? (:run-id opts))))
    (stop! 1 "error" (str command " needs --run-id of letters, digits and . _ : - only"))))

(defn engine-pid-file
  "Returns the file that names the pid of run `id`'s engine on this controller, where the Swamp method
  looks for an engine of a run it finds orphaned, to stop it before it fences the run."
  [id]
  (str (fs/path (swamp/runtime-dir) "nixcfg-deploy" (str "engine-" id ".pid"))))

(defn- with-pid-file
  "Calls `f` with this process's pid in run `id`'s [[engine-pid-file]], removed when `f` returns or the
  process ends first ([[with-runtime-file]])."
  [id f]
  (with-runtime-file "the engine pid file" (fs/path (engine-pid-file id)) (str (pid) "\n") f))

(defn- engine-entry
  "Runs one target for the Swamp method. Prints JSON lines: events, `{progress}` with the run record
  each time it is saved, and the disposition with the final record last. Names its pid in the run's
  [[engine-pid-file]] while it runs."
  [{{:keys [target-json action run-id by actor revision reason] :as opts} :opts}]
  (need! "engine" opts :target-json :action :run-id :by :revision)
  (when-not (changes action) (stop! 1 "error" (str "engine cannot " action)))
  (let [rev (try (json/parse-string revision true) (catch Exception _ ::unread))]
    (when-not (or (:sha rev) (nil? rev))
      (stop! 1 "error" "engine needs --revision with the deployed commit's sha, or null for a host rollback or a reboot"))
    (with-pid-file run-id
      (fn []
        (let [target (json/parse-string (slurp target-json) true)]
          (when-not (or rev (:rollback target) (= "reboot" action))
            (stop! 1 "error" "engine needs --revision with the deployed commit's sha"))
          (or (unattended-casey (:approval target) (:name target) run-id opts)
              (let [record (engine/new-record target action {:id run-id :by {:actor (or actor "agent") :label (engine/by-label by)}
                                                             :rev rev
                                                             :path "swamp" :reason reason})
                    {:keys [record exit disposition]} (engine/run-target! target action record
                                                                          (make-io say #(println (json/generate-string {:progress %})) false))]
                (answer (or disposition (if (= 75 exit) "busy" (outcome-dispositions (:outcome record)))) run-id record :exit exit))))))))

(defn- engine-clear
  "Clears the ended activation unit of a run whose record the Swamp method has stored. Answers
  `cleared` when no unit of that run is left: cleared, none loaded, or another run's."
  [{{:keys [machine ssh run-id approval] :as opts} :opts}]
  (need! "engine-clear" opts :machine :run-id)
  (or (unattended-casey approval machine run-id opts)
      (let [result (engine/clear! machine (or ssh machine) run-id)]
        (say "cleanup" (if result (name result) "unknown"))
        (answer (case result (:cleared :absent :foreign) "cleared" :running "busy" :kept "failed" "unknown") run-id nil))))

(defn- collect [machine]
  (let [by     (who)
        rev    (revision nil)
        [host] (targets rev [machine])
        _      (approve! host)
        {:keys [records exit]} (with-connections true
                                 #(do (reach! [host] "collect" by)
                                      (engine/collect! host {:target-for (fn [t r] (first (targets r [t] true)))
                                                             :record-for read-direct
                                                             :unfinished (fn [] (unfinished-direct machine))}
                                                       {:say say :save save-collected!})))]
    (doseq [r records] (say-saved (:id r)))
    exit))

(defn- engine-command
  "Runs engine command `command` with its command line `parsed` by [[parse-command-line]], for the Swamp
  method: its events print as JSON lines, then the one [[answer]] it returns, last, and it returns that
  answer's exit code. One that throws answers `failed`, with its run id only when [[run-id?]] takes it;
  one whose command line does not parse, without one."
  [command {:keys [opts error] :as parsed}]
  (binding [*json-events* true]
    (let [{:keys [line exit]} (try (if error (stop! 1 "error" error) (command parsed))
                                   (catch Exception e
                                     (when-not (:said (ex-data e)) (say "error" (or (ex-message e) (str e))))
                                     (answer "failed" (when (and (not error) (run-id? (:run-id opts))) (:run-id opts)) nil)))]
      (println (json/generate-string line))
      exit)))

(defn- engine-fence
  "Refuses run `run-id` any later submission on the machine, so that no late engine of an orphaned run
  can activate after the Swamp method has recorded it. Answers `fenced`, or with a unit of the run there,
  `busy` while it runs, else the unit's verdict for the caller to collect."
  [{{:keys [machine ssh run-id approval] :as opts} :opts}]
  (need! "engine-fence" opts :machine :run-id)
  (or (unattended-casey approval machine run-id opts)
      (let [{:keys [result boot-id]} (engine/fence! machine (or ssh machine) run-id)]
        (say "fence" (case result
                       :fenced "no activation of this run can start now"
                       :running "the run's activation is running"
                       (:ended-active :ended-failed) "the run's activation has ended; collect it"
                       "cannot tell whether the run has an activation"))
        (answer (case result :fenced "fenced" :running "busy" :ended-failed "failed" "unknown") run-id nil
                :facts {:bootId boot-id}))))

(defn- collect-record
  "Reads the activation unit a dead run left on machine M for the Swamp method, and leaves it loaded.
  Answers the record of the unit's run, `busy` while it runs, or with no unit, `no-unit` for run
  `--run-id`. Given the run's `--target` and `--revision` (a sha), that answer has what the target runs
  now as the record's systems after, its system as `targetSystem`, and whether the machine shows it as
  `persisted`, and the machine's current boot id; each is null when unknown, and all but the boot id
  are without `--target`. With `--ssh`, reaches M
  through that alias under the run's `--approval`, as engine-clear and engine-fence do, whatever main
  now says of M; else as main has M. Writes no direct record. Refuses `--direct`, and `--record-only`
  other than true, so that no spelling of it can clear a unit."
  [{[command machine & more] :args {:keys [run-id record-only direct target ssh approval] sha :revision :as opts} :opts}]
  (when-not (and (= "collect" command) (true? record-only) (not direct) machine (empty? more))
    (stop! 1 "error" "use deploy collect <machine> --record-only [--run-id ID [--target T --revision SHA]] [--ssh ALIAS [--approval casey]], without --direct"))
  (when (contains? opts :run-id) (need! "collect --record-only" opts :run-id))
  (when (or target sha)
    (need! "collect --record-only" opts :run-id :target :revision)
    (when-not (re-matches #"[0-9a-f]{7,40}" sha)
      (stop! 1 "error" "collect --record-only needs --revision as a commit sha")))
  (let [host (if ssh {:machine machine :ssh ssh :approval approval} (first (targets (revision nil) [machine])))]
    (or (unattended-casey (:approval host) machine run-id opts)
        (let [{:keys [disposition run-id record boot-id persisted target-system]}
              (engine/collect! host {:target-for #(first (targets %2 [%1] true)) :record-for read-direct}
                               {:say say :record-only? true :run-id run-id :target-name target :sha sha})]
          (answer disposition run-id record
                  :facts (when (= "no-unit" disposition)
                           {:bootId boot-id :persisted persisted :targetSystem target-system}))))))

(defn- exit-code
  "Returns the exit code of a command that ended with `exit`: 143 when a SIGTERM reached it, else 130
  when a SIGINT did."
  [exit]
  (cond (:term (swamp/signals)) 143
        (:int (swamp/signals))  130
        :else                   exit))

(def ^:private engine-commands {"engine" engine-entry "engine-clear" engine-clear "engine-fence" engine-fence})

(def ^:private waiting-commands
  "The commands that handle SIGINT and SIGTERM with [[swamp/handle-signals!]]."
  #{"status" "release" "import"})

(defn run
  "Runs the command line `args` and returns the exit code."
  [args]
  (let [parsed (parse-command-line args)]
    (if-let [command (or (engine-commands (first args))
                         (and (contains? (:opts parsed) :record-only) collect-record))]
      (do (swamp/end-on-sigint!) (engine-command command parsed))
      (let [remind? (atom false)]
        (exit-code
         (try
           (let [{:keys [args opts error]} parsed
                 _                         (when error (stop! 1 "error" error))
                 opts                      (assoc opts :wait? (contains? opts :wait) :wait-ms (:wait opts 1000))
                 [command & names]         args]
             (draw-for! (:format opts) (:full opts))
             (when-not (or (:help opts) (nil? command)) (private-checkout!))
             (reset! remind? (not (or (:help opts) (nil? command))))
             (if (waiting-commands command) (swamp/handle-signals! say-err) (swamp/end-on-sigint!))
             (cond
               (not @remind?) (do (println usage) 0)
               (= "collect" command) (if (and (:direct opts) (= 1 (count names)))
                                       (collect (first names))
                                       (stop! 1 "refused" "use deploy --direct collect <machine>"))
               (= "status" command) (status! names)
               (= "history" command) (history! names (:n opts))
               (= "release" command) (release! names opts)
               (= "import" command) (import! opts)
               (not (or (changes command) (#{"diff" "build"} command))) (stop! 1 "error" (str "unknown command " command))
               (empty? names) (stop! 1 "error" (str command " needs a target"))
               :else (deploy! command names opts)))
           (catch clojure.lang.ExceptionInfo e
             (when-not (:said (ex-data e)) (say "error" (ex-message e)))
             (:exit (ex-data e) 1))
           (finally
             (when @remind? (remind-direct!))
             (finish-drawing!))))))))

(defn -main [& args]
  ;; Accepted gap: a SIGINT that comes while the JVM starts, before this line, goes to babashka's own
  ;; handler. If its callback has not run when the first Swamp run starts, it can still end this command
  ;; with 130 while that run goes on.
  (swamp/note-sigint!)
  (System/exit (run args)))
