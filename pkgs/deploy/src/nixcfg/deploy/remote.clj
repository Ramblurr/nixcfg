(ns nixcfg.deploy.remote
  "Runs bash scripts on a machine as root: through sudo when the machine is
  this host, otherwise over SSH with a shared control connection."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(def reconnect-ms 120000)

(defn quote-arg
  "Returns `s` quoted for a POSIX shell."
  [s]
  (str "'" (str/replace (str s) "'" "'\\''") "'"))

(defn now-ms
  "Returns a monotonic clock in milliseconds."
  []
  (quot (System/nanoTime) 1000000))

(defn connect
  "Returns a connection to `machine` through SSH alias `alias`."
  [machine alias]
  (let [local? (= machine (str/trim (:out (p/shell {:out :string} "uname" "-n"))))
        base   (if (fs/writable? "/dev/shm") "/dev/shm" (str (fs/temp-dir)))]
    {:machine machine :alias alias :local? local?
     :control-dir (when-not local? (str (fs/create-temp-dir {:dir base :prefix "nixcfg-deploy."})))}))

(defn ssh-opts [{:keys [control-dir]}]
  ["-o" "ConnectTimeout=5" "-o" "ServerAliveInterval=5" "-o" "ServerAliveCountMax=2"
   "-o" "ControlMaster=auto" "-o" (str "ControlPath=" control-dir "/cm-%C")
   "-o" "ControlPersist=300"])

(defn- ssh-target [conn] (str "root@" (:alias conn)))

(defn- argv [conn script]
  (if (:local? conn)
    ["sudo" "bash" "-c" script]
    (concat ["ssh"] (ssh-opts conn) [(ssh-target conn) "--" (str "bash -c " (quote-arg script))])))

(def ^:private stalled {:exit 124 :out "" :err "stalled"})

(defn- kill!
  "Stops `proc` and the processes under it: TERM, then KILL after 2 s. Waits at most 3 s."
  [proc]
  (let [handle (.toHandle ^Process (:proc proc))
        tree   (cons handle (iterator-seq (.iterator (.descendants handle))))]
    (run! #(.destroy ^java.lang.ProcessHandle %) tree)
    (when-not (deref proc 2000 nil)
      (run! #(.destroyForcibly ^java.lang.ProcessHandle %) tree)
      (deref proc 1000 nil))))

(defn- attempt
  "Runs `script` once. Ends it as stalled at `until` or when `give-up?` holds."
  [conn script in until give-up?]
  (let [proc (apply p/process {:in in :out :string :err :string} (argv conn script))]
    (loop []
      (or (deref proc 100 nil)
          (if (or (give-up?) (>= (now-ms) until))
            (do (kill! proc) stalled)
            (recur))))))

(defn- reset-master! [conn ms]
  (apply p/shell {:out :string :err :string :continue true}
         (concat ["timeout" (str (/ ms 1000.0)) "ssh"] (ssh-opts conn) ["-O" "exit" (ssh-target conn)])))

(defn run
  "Runs `script` with bash on the machine and returns `{:exit :out :err}`.
  An attempt ends after 25 s. Over SSH a failed or stalled attempt (exit 255
  or 124) is tried again. Nothing runs past `deadline` ([[now-ms]], default
  120 s from now) or after `give-up?` holds. `once?` makes one attempt only."
  [conn script & {:keys [in deadline once? give-up?] :or {give-up? (constantly false)}}]
  (let [deadline (or deadline (+ (now-ms) reconnect-ms))
        left     #(- deadline (now-ms))]
    (loop []
      (if (or (give-up?) (not (pos? (left))))
        stalled
        (let [result (attempt conn script in (min (+ (now-ms) 25000) deadline) give-up?)]
          (if (and (not once?) (not (:local? conn)) (#{124 255} (:exit result)) (pos? (left)))
            (let [wake (+ (now-ms) (min 2000 (left)))]
              (reset-master! conn (min 2000 (left)))
              (while (and (< (now-ms) wake) (not (give-up?))) (Thread/sleep 100))
              (recur))
            result))))))

(defn release!
  "Ends the lock `holder` of [[lock!]]."
  [holder]
  (.close (:in holder))
  (when-not (deref holder 5000 nil) (kill! holder)))

(defn lock!
  "Takes the flock on `file` on the machine without waiting and holds it until
  [[release!]]. Returns the holder, or nil when another process holds the lock."
  [conn file]
  (let [holder (apply p/process {:err :string}
                      (argv conn (str "exec 9>>" (quote-arg file) " || exit 1\nflock -n 9 || { echo busy; exit 0; }\n"
                                      "echo held\nexec cat >/dev/null")))
        line   (deref (future (.readLine (io/reader (:out holder)))) 25000 nil)]
    (case line
      "held" holder
      "busy" nil
      (do (release! holder) (throw (ex-info (str "cannot take the activation lock on " (:machine conn)) {}))))))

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

(defn copy!
  "Copies store `paths` to the machine. Does nothing for this host."
  [conn paths]
  (when (and (seq paths) (not (:local? conn)))
    (checked (apply p/shell {:extra-env {"NIX_SSHOPTS" (str/join " " (ssh-opts conn))}
                             :out :string :err :string :continue true}
                    "nix" "copy" "--substitute-on-destination" "--to" (str "ssh://" (ssh-target conn)) paths)
             (str "copy to " (:machine conn) " failed"))))

(defn- shim! [dir cmd body]
  (spit (str (fs/path dir cmd)) (str "#!/bin/sh\n" body "\n"))
  (fs/set-posix-file-permissions (fs/path dir cmd) "rwxr-xr-x"))

(defn install-script!
  "Runs the guest `installer` here and returns the script it would run on the
  machine. The installer still copies its derivations there."
  [conn installer]
  (let [dir      (fs/create-temp-dir {:prefix "nixcfg-install."})
        captured (str (fs/path dir "script"))
        real-ssh (str (fs/which "ssh"))]
    (try
      (shim! dir "ssh" (str "if [ \"$2 $3 $4\" = '-- bash -e' ]; then exec cat > " (quote-arg captured) "; fi\n"
                            "exec " (quote-arg real-ssh) " \"$@\""))
      (when (:local? conn)
        (shim! dir "nix" (str "[ \"$1\" = copy ] && exit 0\nexec " (quote-arg (str (fs/which "nix"))) " \"$@\"")))
      (checked (p/shell {:extra-env {"PATH" (str dir ":" (System/getenv "PATH")) "NIX_SSHOPTS" (str/join " " (ssh-opts conn))}
                         :out :string :err :string :continue true}
                        (str installer "/bin/microvm-install-on-host") (ssh-target conn))
               "preparing the runner install failed")
      (slurp captured)
      (finally (fs/delete-tree dir)))))

(defn close!
  "Closes the connection's SSH control masters."
  [conn]
  (when-let [dir (:control-dir conn)]
    (reset-master! conn 2000)
    (fs/delete-tree dir)))
