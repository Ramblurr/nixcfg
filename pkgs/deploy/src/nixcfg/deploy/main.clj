(ns nixcfg.deploy.main
  "The `deploy` command: who, which commit, which targets, build, then the
  engine per target."
  (:require
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.string :as str]
   [nixcfg.deploy.engine :as engine])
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
  rollback        Guests: restart onto the old runner. A repeat does nothing.
  diff            Build, copy and compare with the running system.
  build           Build only.
  collect M       Finish the record of an activation a dead run left on machine M.

Options
  --direct        Deploy without Swamp: no Swamp lock, no Swamp record.
  --reason TEXT   Why Swamp is bypassed. Required with --direct.
  --rev SHA       Deploy this commit of main instead of its tip.
  --max-jobs N --cores N --show-trace    Passed to nix build.

Run from a nixcfg-private checkout. Exit codes: 0 succeeded, 1 failed,
2 needs Casey, 75 busy.")

(def changes #{"switch" "boot" "test" "dry-activate" "install" "rollback"})

(def spec
  (merge (zipmap [:reason :rev :max-jobs :cores :target-json :action :run-id :by :actor :revision :path] (repeat {}))
         {:direct     {:coerce :boolean}
          :show-trace {:coerce :boolean}
          :help       {:alias :h :coerce :boolean}}))

(defn say [label text]
  (println (str (format "%-9s" label) " " text))
  (flush))

(defn- stop!
  ([exit label text] (stop! exit [[label text]]))
  ([exit lines]
   (doseq [[label text] lines] (say label text))
   (throw (ex-info "stop" {:exit exit :said true}))))

(defn- sh [& args]
  (apply p/shell {:out :string :err :string :continue true} args))

(defn- terminal? [] (zero? (:exit (p/shell {:in :inherit :continue true} "test" "-t" "0"))))

(defn- who
  "Works out who is deploying from the environment, or refuses."
  []
  (let [by (System/getenv "DEPLOY_BY") thread (System/getenv "T3CODE_THREAD_ID")]
    (cond
      (seq by)     {:actor (cond (= by "casey") "casey" (str/starts-with? by "land-queue") "land-queue" :else "agent")
                    :label by}
      (seq thread) {:actor "agent" :label (str "t3 " thread)}
      (terminal?)  {:actor "casey" :label "casey"}
      :else        (stop! 1 "refused" "cannot tell who is deploying; set DEPLOY_BY"))))

(defn- approve! [target by]
  (when (= "casey" (:approval target))
    (let [n (:name target)]
      (when-not (and (= "casey" (:actor by)) (terminal?))
        (stop! 2 [["refused" (str n " needs Casey")] ["next" (str "ask Casey to run this deploy of " n)]]))
      (print (format "%-9s %s needs Casey. Type %s to continue: " "approval" n n))
      (flush)
      (when-not (= n (some-> (read-line) str/trim))
        (stop! 2 "refused" (str n " was not confirmed")))
      {:by "casey" :via "terminal"})))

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

(defn- targets
  "Evaluates each named target once at commit `rev` of this checkout."
  [rev names]
  (let [flake (str "git+file://" (git "rev-parse" "--show-toplevel") "?rev=" (:sha rev))
        known (set (json/parse-string (nix-eval flake "deployTargets" "--json" "--apply" "builtins.attrNames")))]
    (when-let [unknown (seq (remove known names))]
      (stop! 1 "error" (str "unknown target " (str/join ", " unknown) "; known: " (str/join " " (sort known)))))
    (pmap #(json/parse-string (nix-eval flake (str "deployTargets." %) "--raw") true) names)))

(defn- build! [paths opts]
  (when (seq paths)
    (let [start (System/currentTimeMillis)
          flags (concat (when-let [j (:max-jobs opts)] ["--max-jobs" (str j)])
                        (when-let [c (:cores opts)] ["--cores" (str c)])
                        (when (:show-trace opts) ["--show-trace"]))
          {:keys [exit]} (apply p/shell {:out :string :err :inherit :continue true}
                                "nix" "build" "--no-link" "--print-out-paths"
                                (concat flags (map #(str % "^out") paths)))]
      (when-not (zero? exit) (stop! 1 "error" "build failed"))
      (say "build" (format "%.1f s" (/ (- (System/currentTimeMillis) start) 1000.0))))))

(defn run-id [target]
  (str (.format (.withZone (DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss'Z'") ZoneOffset/UTC) (Instant/now))
       "-" target "-" (format "%04x" (rand-int 0x10000))))

(defn new-record [target action {:keys [id rev by approval path reason]}]
  {:id id :target (:name target) :machine (:machine target) :kind (:kind target) :action action
   :revision rev :by by :approval approval :path path :reason reason
   :startedAt (str (Instant/now)) :finishedAt nil :reached "prepare" :outcome nil
   :systems nil :checks nil :changes [] :unit nil :collected nil :error nil})

(def direct-dir
  (str (fs/path (or (System/getenv "XDG_STATE_HOME") (fs/path (fs/home) ".local" "state")) "nixcfg-deploy" "direct")))

(defn- direct-file [id] (str (fs/path direct-dir (str id ".json"))))

(defn- say-saved [id] (say "DIRECT" (str "saved " (str/replace (direct-file id) (str (fs/home)) "~"))))

(defn save-direct! [record]
  (let [file (direct-file (:id record))
        tmp  (fs/path direct-dir (str "." (:id record) ".tmp"))]
    (fs/create-dirs direct-dir)
    (spit (str tmp) (json/generate-string record {:pretty true}))
    (fs/move tmp file {:replace-existing true :atomic-move true})))

(defn- read-direct [id]
  (let [file (direct-file id)]
    (when (fs/exists? file) (json/parse-string (slurp file) true))))

(defn- io [say save]
  (let [interrupts (atom 0) watching (atom nil)]
    (sun.misc.Signal/handle (sun.misc.Signal. "INT")
                            (reify sun.misc.SignalHandler
                              (handle [_ _]
                                (let [n (swap! interrupts inc)]
                                  (cond (and (= 1 n) @watching)
                                        (say "interrupt" (str "activation keeps running on " @watching "; Ctrl-C again to stop watching"))
                                        (and (< 1 n) (not @watching)) (System/exit 130))))))
    {:say say :save save :interrupts interrupts :watching watching}))

(defn- deploy! [action names {:keys [direct reason rev] :as opts}]
  (when (and (changes action) (not direct))
    (stop! 1 "refused" "the Swamp path is not built yet; use --direct --reason"))
  (when (and (changes action) (str/blank? reason))
    (stop! 1 "refused" "--direct needs --reason \"...\""))
  (let [by       (when (not= "build" action) (who))
        rev      (revision rev)
        _        (say "revision" (str/join " " ((juxt :short :date :subject) rev)))
        ts       (targets rev (distinct names))
        steps    (when (changes action) (doall (map #(engine/plan % action) ts)))
        approval (when by (doall (map #(approve! % by) ts)))]
    (when (changes action)
      (say "DIRECT" "no Swamp lock, no Swamp record")
      (say "DIRECT" "the activation unit on each machine still guards it"))
    (build! (distinct (mapcat (fn [t s] (map :drv (if s (engine/artifacts t s) [(:system t)])))
                              ts (or steps (repeat nil))))
            opts)
    (if-not (changes action)
      (do (when (= action "diff") (doseq [t ts] (say "target" (:name t)) (engine/diff! t say))) 0)
      (let [io (io say #(save-direct! %))]
        (reduce (fn [_ [t ok]]
                  (say "target" (str (:name t) (when (engine/guest? t) (str " (guest on " (:machine t) ")"))))
                  (let [id (run-id (:name t))
                        {:keys [exit]} (engine/run-target! t action (new-record t action {:id id :rev rev :by by :approval ok
                                                                                          :path "direct" :reason reason})
                                                           io)]
                    (say "run" id)
                    (say-saved id)
                    (if (zero? exit) 0 (reduced exit))))
                0 (map vector ts approval))))))

(defn- engine-entry
  "Runs one target for the Swamp method: JSON events, then the run record."
  [{:keys [target-json action run-id by actor revision path reason]}]
  (let [target (json/parse-string (slurp target-json) true)
        out    #(println (json/generate-string %))
        record (new-record target action {:id run-id :by {:actor (or actor "agent") :label by}
                                          :rev (some-> revision (json/parse-string true))
                                          :path (or path "swamp") :reason reason})
        {:keys [record exit]} (engine/run-target! target action record
                                                  (io (fn [label text] (out {:label label :text text})) (constantly nil)))]
    (out record)
    exit))

(defn- collect [machine]
  (let [by     (who)
        [t]    (targets (revision nil) [machine])
        _      (approve! t by)
        {:keys [record exit]} (engine/collect! machine (:ssh t) read-direct {:say say :save save-direct!})]
    (when record (say-saved (:id record)))
    exit))

(defn run
  "Runs the command line `args` and returns the exit code."
  [args]
  (try
    (let [{:keys [args opts]} (cli/parse-args args {:spec spec :restrict (keys spec)})
          [command & names] args]
      (cond
        (or (:help opts) (nil? command)) (do (println usage) 0)
        (= "engine" command) (engine-entry opts)
        (= "collect" command) (if (and (:direct opts) (= 1 (count names)))
                                (collect (first names))
                                (stop! 1 "refused" "use deploy --direct collect <machine>"))
        (not (or (changes command) (#{"diff" "build"} command))) (stop! 1 "error" (str "unknown command " command))
        (empty? names) (stop! 1 "error" (str command " needs a target"))
        :else (deploy! command names opts)))
    (catch clojure.lang.ExceptionInfo e
      (when-not (:said (ex-data e)) (say "error" (ex-message e)))
      (:exit (ex-data e) 1))))

(defn -main [& args]
  (System/exit (run args)))
