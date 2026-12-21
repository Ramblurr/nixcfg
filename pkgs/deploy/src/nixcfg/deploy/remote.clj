(ns nixcfg.deploy.remote
  "Runs bash scripts on a machine as root: through sudo when the machine is
  this host, otherwise over SSH. Only [[open!]], which the `deploy` command
  runs once at the terminal, lets SSH ask for anything. Every other SSH uses
  [[ssh-opts]] and runs through [[call!]], where SSH cannot ask: it gets through
  the control connection [[open!]] made, or opens one that needs nothing, or
  fails. Each call ends at its deadline. sudo runs with -n."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(def reconnect-ms 120000)

(def auth-ms
  "How long [[open!]] waits for SSH to authenticate: a key touch, a check URL."
  90000)

(def persist-ms
  "How long a control connection stays open after its last session. One that nobody closes ends by
  itself this long after the run's SSH traffic stops."
  60000)

(def ping-ms
  "How often [[keep-open!]] uses each control connection while this process lives."
  20000)

(def transfer-ms
  "How long a copy to a machine, or a guest runner install, may run before it is stopped."
  1800000)

(def progress-ms
  "How often a copy reports its progress, once it has run twice this long: a fast copy says nothing."
  1000)

(def control-env
  "The variable that names the directory of the run's control connections to the engine run under Swamp."
  "DEPLOY_SSH_CONTROL_DIR")

(def ^:dynamic *control-dir*
  "The directory of the control connections the `deploy` command opened for this run with [[open!]], or
  nil. When set, every SSH of the run uses it."
  (not-empty (System/getenv control-env)))

(defn quote-arg
  "Returns `s` quoted for a POSIX shell."
  [s]
  (str "'" (str/replace (str s) "'" "'\\''") "'"))

(defn now-ms
  "Returns a monotonic clock in milliseconds."
  []
  (quot (System/nanoTime) 1000000))

(defn local?
  "Returns whether `machine` is this host."
  [machine]
  (= machine (str/trim (:out (p/shell {:out :string} "uname" "-n")))))

(defn control-dir!
  "Creates a directory that only this user can enter, for control connections, and returns it."
  []
  (let [base (if (fs/writable? "/dev/shm") "/dev/shm" (str (fs/temp-dir)))]
    (str (fs/create-temp-dir {:dir base :prefix "nixcfg-deploy." :posix-file-permissions "rwx------"}))))

(defn connect
  "Returns a connection to `machine` through SSH alias `alias`. With [[*control-dir*]], it shares the
  control connections there, which the `deploy` command closes; without, it has its own, which
  [[close!]] closes."
  [machine alias]
  (let [local? (local? machine)]
    {:machine machine :alias alias :local? local?
     :shared? (some? *control-dir*)
     :control-dir (when-not local? (or *control-dir* (control-dir!)))}))

(defn control-path
  "Returns the control path of the connections in `dir`."
  [dir]
  (str dir "/cm-%C"))

(defn- persist [] (str "ControlPersist=" (max 1 (quot persist-ms 1000)) "s"))

(def ^:private alive
  "Keeps a connection through [[reconnect-ms]] of silence."
  ["-o" "ConnectTimeout=5" "-o" "ServerAliveInterval=5" "-o" (str "ServerAliveCountMax=" (quot reconnect-ms 5000))])

(defn- batch-opts
  "Returns the SSH options of an SSH that asks for nothing, with control connections at `path` and
  ControlMaster `master`."
  [path master]
  (into ["-o" "BatchMode=yes" "-o" "PubkeyAcceptedAlgorithms=-sk-*" "-o" "HostbasedAcceptedAlgorithms=-sk-*"
         "-o" "KbdInteractiveAuthentication=no" "-o" "PasswordAuthentication=no"]
        (concat alive ["-o" (str "ControlMaster=" master) "-o" (str "ControlPath=" path) "-o" (persist)])))

(defn ssh-opts
  "Returns the SSH options of every SSH a run makes after [[open!]], with control connections at
  `path`. SSH asks for nothing: no prompt, password, keyboard-interactive or security key, which
  waits for a touch even in batch mode. It goes through the control connection at `path`, or opens
  one, which ends [[persist-ms]] after its last session. [[call!]] runs it with no terminal, no
  input to read from one and no askpass."
  [path]
  (batch-opts path "auto"))

(defn- ssh-target [alias] (str "root@" alias))

(defn- ssh-argv
  "Returns the command line of an SSH over `conn` with `args`."
  [conn args]
  (concat ["ssh"] (ssh-opts (control-path (:control-dir conn))) args))

(defn- argv [conn script]
  (if (:local? conn)
    ["sudo" "-n" "bash" "-c" script]
    (ssh-argv conn [(ssh-target (:alias conn)) "--" (str "bash -c " (quote-arg script))])))

(def ^:private quiet-env
  "The environment every SSH after [[open!]] gets on top of this process's: no askpass."
  {"SSH_ASKPASS_REQUIRE" "never"})

(def ^:private stalled {:exit 124 :out "" :err "stalled"})

(defn- kill!
  "Stops `proc` and the processes under it: TERM, then KILL after 2 s. Waits at most 3 s."
  [proc]
  (let [tree (cons (.toHandle ^Process (:proc proc)) (iterator-seq (.iterator (.descendants ^Process (:proc proc)))))]
    (run! #(.destroy ^java.lang.ProcessHandle %) tree)
    (when-not (deref proc 2000 nil)
      (run! #(.destroyForcibly ^java.lang.ProcessHandle %) tree)
      (deref proc 1000 nil))))

(defn- start
  "Starts `cmd` in a session of its own, with no controlling terminal, and the [[quiet-env]] and
  `env`. Its input is /dev/null, or with `pipe?` a pipe from this process; its output a string, or
  with `stream?` a stream to read as it comes; its error output a string, or with `err-stream?` a
  stream."
  [cmd {:keys [env pipe? stream? err-stream?]}]
  (apply p/process (cond-> {:extra-env (merge quiet-env env)}
                     (not err-stream?) (assoc :err :string)
                     (not stream?) (assoc :out :string)
                     (not pipe?)   (assoc :in (fs/file "/dev/null")))
         "setsid" "-w" cmd))

(defn- wait!
  "Returns the result of `proc` once it ends, or stalled after stopping it at `until` or when
  `give-up?` holds. Calls `tick`, if given, every 100 ms while it waits."
  [proc until give-up? & [tick]]
  (loop []
    (or (deref proc 100 nil)
        (if (or (give-up?) (>= (now-ms) until))
          (do (kill! proc) stalled)
          (do (when tick (tick)) (recur))))))

(defn call!
  "Runs `cmd` with [[start]] and returns `{:exit :out :err}`, stalled (exit 124) after stopping it at
  `until` ([[now-ms]]) or once `give-up?` holds. Starts nothing when either holds already."
  [cmd & {:keys [until give-up? env] :or {give-up? (constantly false)}}]
  (if (or (give-up?) (>= (now-ms) until))
    stalled
    (wait! (start cmd {:env env}) until give-up?)))

(def ^:private ready
  "The line a gated script prints before it waits for `go`."
  "nixcfg-deploy-ready")

(defn- gated
  "Returns `script` behind a gate: it prints [[ready]], then runs only once it reads `go`."
  [script]
  (str "printf '%s\\n' " ready "\nIFS= read -r go && [ \"$go\" = go ] || exit 97\n" script))

(defn- gated-attempt
  "Runs `script` once behind [[gated]]: calls `dispatch!` and sends `go` only once the machine has
  printed [[ready]] for this call, before `until` and while `give-up?` does not hold. Returns
  `{:exit :out :err}`."
  [conn script until give-up? dispatch!]
  (let [proc   (start (argv conn (gated script)) {:pipe? true :stream? true})
        lines  (io/reader (:out proc))
        seen   (future (loop [] (when-let [line (.readLine ^java.io.BufferedReader lines)]
                                  (if (= ready line) :ready (recur)))))
        late?  #(or (give-up?) (>= (now-ms) until))
        state  (loop [] (let [s (deref seen 100 ::waiting)] (cond (late?) :late (= ::waiting s) (recur) :else s)))]
    (case state
      :ready (do (dispatch!)
                 (with-open [in ^java.io.OutputStream (:in proc)] (.write in (.getBytes "go\n")))
                 (let [out    (future (slurp lines))
                       result (wait! proc until give-up?)]
                   (assoc result :out (if (= 124 (:exit result)) "" @out))))
      :late  (do (kill! proc) stalled)
      (assoc (wait! proc until give-up?) :out ""))))

(defn- attempt
  "Runs `script` once, through [[gated-attempt]] with `dispatch!`. Ends it as stalled at `until` or
  when `give-up?` holds."
  [conn script until give-up? dispatch!]
  (if dispatch!
    (if (or (give-up?) (>= (now-ms) until)) stalled (gated-attempt conn script until give-up? dispatch!))
    (call! (argv conn script) :until until :give-up? give-up?)))

(defn- exit-master!
  "Closes the control connection at control `path` to SSH alias `alias`. Returns the exit code, 124
  after 5 s, at `until` when sooner, or once `give-up?` holds."
  [path alias & {:keys [until give-up?] :or {until Long/MAX_VALUE}}]
  (:exit (call! (concat ["ssh"] (ssh-opts path) ["-O" "exit" (ssh-target alias)])
                :until (min until (+ (now-ms) 5000)) :give-up? (or give-up? (constantly false)))))

(defn run
  "Runs `script` with bash on the machine and returns `{:exit :out :err}`. An attempt ends after 25 s;
  over SSH a failed or stalled one (exit 255 or 124) is tried again unless `once?`, after closing the
  connection's own control connection, which ends at `deadline` too. Nothing starts past `deadline`
  ([[now-ms]], default 120 s from now) or after `give-up?` holds; then the result is the last
  attempt's. With `dispatch!`, the script runs behind a gate and `dispatch!` is called just before it
  may start: an attempt that never got there is tried again, one that did never is, whatever `once?`
  says, and the result has `:dispatched?`, whether `dispatch!` was called."
  [conn script & {:keys [deadline once? give-up? dispatch!] :or {give-up? (constantly false)}}]
  (let [deadline (or deadline (+ (now-ms) reconnect-ms))
        left     #(- deadline (now-ms))
        sent?    (atom false)
        dispatch (when dispatch! #(do (reset! sent? true) (dispatch!)))]
    (loop [before nil]
      (let [result (if (and before (or (give-up?) (not (pos? (left)))))
                     before
                     (attempt conn script (min (+ (now-ms) 25000) deadline) give-up? dispatch))
            again? (and (not (identical? result before)) (not (:local? conn)) (#{124 255} (:exit result))
                        (pos? (left)) (not (give-up?)) (not @sent?) (or (not once?) dispatch))]
        (if again?
          (let [wake (+ (now-ms) (min 2000 (left)))]
            (when-not (:shared? conn)
              (exit-master! (control-path (:control-dir conn)) (:alias conn) :until deadline :give-up? give-up?))
            (while (and (< (now-ms) wake) (not (give-up?))) (Thread/sleep 100))
            (recur result))
          (cond-> result dispatch (assoc :dispatched? @sent?)))))))

(defn lock!
  "Takes the flock on `file` on the machine without waiting. Returns a function that releases it,
  or nil when another process holds it. Its input is a pipe that holds the lock until closed."
  [conn file]
  (let [holder  (start (argv conn (str "exec 9>>" (quote-arg file) " || exit 1\nflock -n 9 || "
                                       "{ echo busy; exit 0; }\necho held\nexec cat >/dev/null"))
                       {:pipe? true :stream? true})
        release #(do (.close ^java.io.OutputStream (:in holder)) (or (deref holder 5000 nil) (kill! holder)))]
    (case (deref (future (.readLine (io/reader (:out holder)))) 25000 nil)
      "held" release
      "busy" nil
      (do (release) (throw (ex-info (str "cannot take the activation lock on " (:machine conn)) {}))))))

(defn- checked
  "Returns the trimmed stdout of process `result`, or throws `what` failed."
  [{:keys [exit out err]} what]
  (when-not (zero? exit)
    (throw (ex-info (str what ": " (or (last (str/split-lines (str/trim err))) (str "exit " exit))) {})))
  (str/trim out))

(defn exec!
  "Runs `script` like [[run]] and returns its trimmed stdout. Throws when it fails."
  [conn script & {:as opts}]
  (checked (run conn script opts) (str "on " (:machine conn))))

(defn- nix-ssh!
  "Returns the `ssh` that Nix runs over `conn`, written once into its control directory. Nix runs
  `ssh HOST -x NIX_SSHOPTS -oPermitLocalCommand=yes -oLocalCommand='echo started' -S PATH -- CMD`
  and waits for `started`. `PATH` is `none` for an `ssh://` store; for an `ssh-ng://` store Nix first
  starts its own master, `ssh HOST -M -N ... -S PATH`, and every session then names that master's
  socket. Any `-S` replaces the control path of the connection the run shares, so that SSH would
  have to authenticate again, and through a control connection SSH runs no LocalCommand. This `ssh`
  goes only through the shared connection (ControlMaster no, no ProxyCommand, so it opens none),
  drops every `-S` and the LocalCommand, and says `started` itself. Nix's own master would only
  duplicate the shared connection, so for `-M` it says `started` and exits. Some Nix versions skip
  waiting for `started` when `ssh -O check` succeeds, so it answers that check no, and every version
  waits."
  [conn]
  (let [dir  (fs/path (:control-dir conn) "nix-ssh")
        file (fs/path dir "ssh")]
    (when-not (fs/exists? file)
      (fs/create-dirs dir)
      (spit (str file)
            (str "#!/bin/sh\n"
                 "first=1 drop= started= prev= master=\n"
                 "for a in \"$@\"; do\n"
                 "  if [ \"$prev $a\" = '-O check' ]; then exit 255; fi\n"
                 "  prev=$a\n"
                 "  if [ -n \"$first\" ]; then set -- -o ControlMaster=no -o ProxyCommand=false; first=; fi\n"
                 "  if [ -n \"$drop\" ]; then drop=; continue; fi\n"
                 "  case \"$a\" in\n"
                 "    -S) drop=1; continue;;\n"
                 "    -M) master=1; continue;;\n"
                 "    -oPermitLocalCommand=yes) continue;;\n"
                 "    '-oLocalCommand=echo started') started=1; continue;;\n"
                 "  esac\n"
                 "  set -- \"$@\" \"$a\"\n"
                 "done\n"
                 "if [ -n \"$started\" ]; then echo started; fi\n"
                 "if [ -n \"$master\" ]; then exit 0; fi\n"
                 "exec " (quote-arg (str (fs/which "ssh"))) " \"$@\"\n"))
      (fs/set-posix-file-permissions file "rwx------"))
    (str file)))

(defn- sshopts-env
  "Returns the environment of a Nix command over `conn`: `NIX_SSHOPTS` of [[ssh-opts]], and a `PATH`
  whose `ssh` is [[nix-ssh!]]."
  [conn]
  {"NIX_SSHOPTS" (str/join " " (ssh-opts (control-path (:control-dir conn))))
   "PATH"        (str (fs/parent (nix-ssh! conn)) ":" (System/getenv "PATH"))})

(def ^:private act-copy-path 100)
(def ^:private act-copy-paths 103)
(def ^:private res-progress 105)
(def ^:private res-set-expected 106)

(defn copy-event
  "Returns copy `state` after `line` of the error output of `nix copy --log-format internal-json`.
  The state is `{:types :paths :bytes :total :said}`: the type of each activity by id; `[done
  expected]` paths of the copy as a whole (type 103); the NAR bytes copied so far by each path's copy
  (type 100), which Nix reports cumulatively; the bytes the whole copy expects, when Nix says; and the
  last line a person would have read without JSON, of Nix's messages and every line that is not Nix's
  JSON."
  [state line]
  (let [event (when (str/starts-with? line "@nix ")
                (try (json/parse-string (subs line 5) true) (catch Exception _ nil)))
        {:keys [action id type fields]} event
        kind  (get-in state [:types id])
        said  #(if-let [l (last (remove str/blank? (str/split-lines (str/replace (str %) #"\u001b\[[0-9;]*m" ""))))]
                 (assoc state :said l)
                 state)]
    (case (when (map? event) action)
      nil      (said line)
      "start"  (assoc-in state [:types id] type)
      "msg"    (said (:msg event))
      "stop"   (update state :types dissoc id)
      "result" (cond
                 (and (= res-progress type) (= act-copy-paths kind))
                 (assoc state :paths (vec (take 2 fields)))
                 (and (= res-progress type) (= act-copy-path kind))
                 (assoc-in state [:bytes id] (first fields))
                 (and (= res-set-expected type) (= act-copy-path (first fields)))
                 (assoc state :total (second fields))
                 :else state)
      state)))

(defn- size-text [n]
  (loop [v (double n) [unit & more] ["B" "KiB" "MiB" "GiB" "TiB"]]
    (cond (and (<= 1024 v) more) (recur (/ v 1024) more)
          (= "B" unit)           (format "%d B" (long v))
          :else                  (format "%.1f %s" v unit))))

(defn copy-text
  "Returns the progress of a copy in [[copy-event]] `state`, `elapsed-ms` after it started: the time,
  then the paths and bytes copied as far as Nix has said, and nothing it has not."
  [{:keys [paths bytes total]} elapsed-ms]
  (let [s     (quot elapsed-ms 1000)
        [d e] paths
        sent  (reduce + 0 (vals bytes))]
    (str/join ", " (cond-> [(if (< s 60) (str s " s") (format "%dm %02ds" (quot s 60) (mod s 60)))]
                     (and e (pos? e)) (conj (str d "/" e " paths"))
                     (pos? sent)      (conj (str (size-text sent) (when (and total (pos? total)) (str " of " (size-text total)))))))))

(defn copy!
  "Copies store `paths` to the machine, once it answers, within [[transfer-ms]]. Does nothing for this
  host. Calls `progress` with the copy's [[copy-text]] every [[progress-ms]], on this thread, once
  the copy has run twice that long. Throws with the last line Nix said when the copy fails."
  [conn paths & {:keys [progress]}]
  (when (and (seq paths) (not (:local? conn)))
    (exec! conn "true")
    (let [started (now-ms)
          proc    (start (concat ["nix" "copy" "--log-format" "internal-json" "--substitute-on-destination"
                                  "--to" (str "ssh://" (ssh-target (:alias conn)))]
                                 paths)
                         {:env (sshopts-env conn) :err-stream? true})
          state   (atom {})
          drained (future (doseq [line (line-seq (io/reader (:err proc)))] (swap! state copy-event line)))
          due     (atom (+ started (* 2 progress-ms)))
          tick    #(when (and progress (>= (now-ms) @due))
                     (reset! due (+ (now-ms) progress-ms))
                     (progress (copy-text @state (- (now-ms) started))))
          result  (wait! proc (+ started transfer-ms) (constantly false) tick)]
      (deref drained 2000 nil)
      (checked (if (identical? stalled result) result (assoc result :err (str (:said @state))))
               (str "copy to " (:machine conn) " failed")))))

(defn- shim! [dir cmd body]
  (spit (str (fs/path dir cmd)) (str "#!/bin/sh\n" body "\n"))
  (fs/set-posix-file-permissions (fs/path dir cmd) "rwxr-xr-x"))

(defn install-script!
  "Runs the guest `installer` here, once the machine answers, within [[transfer-ms]], and returns the
  script it would run on the machine, to which it copies."
  [conn installer]
  (when-not (:local? conn) (exec! conn "true"))
  (let [dir      (fs/create-temp-dir {:prefix "nixcfg-install."})
        captured (str (fs/path dir "script"))
        real-ssh (if (:local? conn) (str (fs/which "ssh")) (nix-ssh! conn))]
    (try
      (shim! dir "ssh" (str "if [ \"$2 $3 $4\" = '-- bash -e' ]; then exec cat > " (quote-arg captured) "; fi\n"
                            "exec " (str/join " " (map quote-arg (cons real-ssh (rest (ssh-argv conn []))))) " \"$@\""))
      (when (:local? conn)
        (shim! dir "nix" (str "[ \"$1\" = copy ] && exit 0\nexec " (quote-arg (str (fs/which "nix"))) " \"$@\"")))
      (checked (call! [(str installer "/bin/microvm-install-on-host") (ssh-target (:alias conn))]
                      :until (+ (now-ms) transfer-ms)
                      :env (merge (when-not (:local? conn) (sshopts-env conn)) {"PATH" (str dir ":" (System/getenv "PATH"))}))
               "preparing the runner install failed")
      (slurp captured)
      (finally (fs/delete-tree dir)))))

(defn close!
  "Closes the connection's own control connection. One of [[*control-dir*]] is the `deploy` command's
  to close."
  [conn]
  (when-let [dir (and (not (:shared? conn)) (:control-dir conn))]
    (exit-master! (control-path dir) (:alias conn))
    (fs/delete-tree dir)))

(def manager-ms
  "How long [[scoped]] waits for this user's systemd manager to answer."
  3000)

(def ^:private manager?
  "Whether this user's systemd manager answered within [[manager-ms]]. Asked once, so that the
  connections and the Swamp run of a deploy are all in scopes or none is."
  (delay (zero? (:exit (call! ["systemctl" "--user" "show" "--property=Version"] :until (+ (now-ms) manager-ms))))))

(defn scoped
  "Returns command `argv` run in a new transient scope of this user's systemd manager, unit
  `nixcfg-deploy-<name>-<uuid>`, which the manager removes once it is empty, or nil when the manager
  does not answer within [[manager-ms]]. Outside the cgroup of the service or session that runs this
  command, `argv` and what it leaves running survive a stop or restart of it. A scope, unlike a service,
  keeps `argv` a child of this command, with its terminal, environment and files."
  [name argv]
  (when @manager?
    (concat ["systemd-run" "--user" "--scope" "--collect" "--quiet" (str "--unit=nixcfg-deploy-" name "-" (random-uuid)) "--"]
            argv)))

(defn open!
  "Opens a control connection to `machine` through SSH alias `alias` in `dir`, in the foreground, where
  SSH may ask for a key touch, show a check URL or ask anything else at this terminal. This is the one
  SSH of a run that may ask. The connection runs in a scope of its own ([[scoped]], `<machine>-ssh`)
  when it can, so a Swamp run that outlives this command keeps it; there SSH has 5 s more than
  [[auth-ms]] to authenticate, so a prompt nobody answers ends without this command. It stays open while used and
  [[persist-ms]] after. Returns nil once SSH says it is open, else why not: no answer within
  [[auth-ms]], or SSH's exit code. Says nothing; SSH says what went wrong."
  [dir machine alias]
  (let [argv (concat ["ssh" "-o" "ControlMaster=yes" "-o" (str "ControlPath=" (control-path dir)) "-o" (persist)]
                     alive [(ssh-target alias) "true"])
        bounded (concat ["timeout" "--foreground" (str (+ 5 (quot auth-ms 1000)) "s")] argv)
        proc (apply p/process {:in :inherit :out :inherit :err :inherit} (or (scoped (str machine "-ssh") bounded) argv))
        exit (:exit (deref proc auth-ms nil))]
    (cond (nil? exit) (do (kill! proc) (format "no answer within %s s" (quot auth-ms 1000)))
          (pos? exit) (str "ssh exited " exit))))

(def ^:private kept
  "The control connections [[keep-open!]] keeps in use, as `[dir alias]`."
  (atom #{}))

(defn- ping!
  "Runs `true` once through the control connection to SSH alias `alias` in `dir`, and only through it:
  without one, SSH connects nowhere (ProxyCommand false) and opens none (ControlMaster no). It asks
  for nothing ([[batch-opts]]), and ends within 5 s, by `timeout`, even when this process has ended."
  [dir alias]
  (call! (concat ["timeout" "-k" "1" "5" "ssh"] (batch-opts (control-path dir) "no")
                 ["-o" "ProxyCommand=false" (ssh-target alias) "--" "true"])
         :until (+ (now-ms) 7000)))

(def ^:private pinger
  "The thread that runs [[ping!]] on each connection [[kept]] every [[ping-ms]], while this process lives."
  (delay (doto (Thread. ^Runnable (fn []
                                    (loop []
                                      (Thread/sleep (long ping-ms))
                                      (doseq [[dir alias] @kept]
                                        (try (ping! dir alias) (catch Exception _ nil)))
                                      (recur))))
           (.setDaemon true)
           (.start))))

(defn keep-open!
  "Keeps the control connection to SSH alias `alias` in `dir` in use while this process lives, with a
  [[ping!]] every [[ping-ms]]. A ping that finds it gone fails, and nothing opens it again. Once this
  process ends, or [[close-all!]] closes it, the pings stop, and a connection left open ends
  [[persist-ms]] after the run's last session."
  [dir alias]
  (swap! kept conj [dir alias])
  @pinger
  nil)

(defn shell-setting?
  "Returns whether environment variable `k` changes how a shell runs a script: its options, startup
  files or exported functions."
  [k]
  (or (#{"SHELLOPTS" "BASHOPTS" "BASH_ENV" "ENV"} k) (str/starts-with? k "BASH_FUNC_")))

(defn plain-env
  "Returns this process's environment without any [[shell-setting?]], so a shell it starts runs its
  script as written."
  []
  (into {} (remove (comp shell-setting? key)) (System/getenv)))

(def close-dir-command
  "The command line that closes the control connections in the directory given as its next argument,
  each within 5 s, by `timeout`, with no terminal, input or askpass, then removes the directory. It
  runs in [[plain-env]]. Both owners of a run's connections run it: this command, and the shell a
  detached Swamp run outlives it in."
  (let [opts (-> (str/join " " (map quote-arg (ssh-opts "@C@")))
                 (str/replace (quote-arg "ControlPath=@C@") "\"ControlPath=$c\""))]
    ["bash" "--noprofile" "--norc" "-c"
     (str "for c in \"$1\"/cm-*; do [ ! -e \"$c\" ] || SSH_ASKPASS_REQUIRE=never timeout -k 1 5 setsid -w ssh " opts
          " -O exit deploy < /dev/null > /dev/null 2>&1; done\n"
          "rm -rf \"$1\"")
     "close-dir"]))

(defn close-all!
  "Stops the pings of [[keep-open!]] in `dir`, then closes the control connections there and removes
  `dir` with [[close-dir-command]]."
  [dir]
  (swap! kept #(into #{} (remove (comp #{dir} first)) %))
  (let [null (fs/file "/dev/null")]
    @(apply p/process {:env (plain-env) :in null :out :write :out-file null :err :write :err-file null}
            (conj close-dir-command (str dir)))))
