(ns nixcfg.deploy.cli-test
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.string :as str]
   [babashka.classpath :as cp]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [nixcfg.deploy.fake-world :as world]
   [nixcfg.deploy.swamp :as swamp]))

(use-fixtures :each
  (fn [test]
    (let [before (count (world/guard-hits))]
      (test)
      (try (world/end-all!) (catch clojure.lang.ExceptionInfo e (is false (ex-message e))))
      (is (= [] (drop before (world/guard-hits))) "a test reached a command the fake world does not fake"))))

(def as-agent {"T3CODE_THREAD_ID" "thread-1"})

(def direct ["--direct" "--reason" "swamp is down"])

(defn- world-with
  "A world where machine `t-peirce` runs `old` with `units` and its target builds `new`."
  [& {:keys [new-opts target units] :or {units world/healthy}}]
  (let [w   (world/create)
        old (world/system! w "old")
        new (apply world/system! w "new" (mapcat identity new-opts))]
    (world/machine! w "t-peirce" old :units units)
    (world/targets! w [(merge (world/host-target "t-peirce" new) target)])
    {:w w :old old :new new}))

(defn- labelled? [lines]
  (every? #(re-matches #"[A-Za-z]{1,9} +\S.*" %) lines))

(defn- record-of
  "Returns the direct record of the run whose output is `out`."
  [w out]
  (let [id (some #(second (re-find #"^run +(\S+)$" %)) (str/split-lines out))]
    (some #(when (= id (:id %)) %) (world/records w))))

(defn- activation
  "Returns the Description of run `id`'s activation unit, deploying `action` of `target` at main."
  [w action target id & {:keys [by path] :or {by "t3 thread-9" path "swamp"}}]
  (str "deploy " action " " target " rev " (world/git-rev w "main") " run " id " by " by " via " path))

(defn- run-record
  "Returns a direct run record as the engine saves it: every field a run record has, with `fields`."
  [fields]
  (merge {:kind "host" :revision nil :by {:actor "agent" :label "t3 thread-9"} :approval nil :path "direct" :reason nil
          :startedAt "2026-12-02T00:00:00Z" :finishedAt nil :reached "prepare" :outcome nil :systems nil :checks nil
          :changes [] :unit nil :collected nil :error nil}
         fields))

(defn- line [lines label] (some #(when (str/starts-with? % (str (format "%-9s" label) " ")) (subs % 10)) lines))

(deftest help-evaluates-nothing
  (let [{:keys [w]} (world-with)
        {:keys [exit out]} (world/deploy w ["--help"])]
    (is (= 0 exit))
    (is (str/starts-with? out "Usage: deploy"))
    (is (empty? (world/log-lines w)))))

(deftest reaches-no-real-command-the-world-does-not-fake
  (let [{:keys [w]} (world-with)
        log   (str (fs/path w "guard.log"))
        guard {"DEPLOY_TEST_GUARD" log}]
    (doseq [c ["ssh" "scp" "nix" "swamp"]]
      (is (= [(str (fs/path world/guard-bin c))]
             (for [d (rest (str/split (world/world-path w) #":")) :when (fs/exists? (fs/path d c))] (str (fs/path d c))))
          (str "past the world's fakes, " c " is only the guard")))
    (testing "an engine run whose ssh the world does not fake reaches the guard, never a machine"
      (fs/delete (fs/path w "bin" "ssh"))
      (let [{:keys [exit]} (world/deploy w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json"))
                                            "--action" "switch" "--run-id" "r1" "--by" "t3 thread-2"
                                            "--revision" "{\"sha\":\"abc\"}"]
                                         :env guard :window-ms 3000)]
        (is (not= 0 exit))
        (is (some #(str/starts-with? % "real ssh reached from a test: ") (str/split-lines (slurp log))))
        (is (not (fs/exists? (fs/path w "activations"))))))
    (testing "a build whose nix the world does not fake reaches the guard"
      (fs/delete (fs/path w "bin" "nix"))
      (is (= 1 (:exit (world/deploy w ["build" "t-peirce"] :env guard))))
      (is (some #(str/starts-with? % "real nix reached from a test: eval ") (str/split-lines (slurp log)))))))

(defn startup-probe
  "Runs a local deploy through the fake sudo and a build on a terminal, in a fresh world, and returns
  their exit codes. [[no-startup-file-reaches-past-the-fakes]] runs it in a child process whose
  environment names hostile startup files."
  []
  (let [w   (world/create)
        old (world/system! w "old")
        new (world/system! w "new")]
    (world/machine! w world/local-host old)
    (world/targets! w [(world/host-target world/local-host new)])
    (try
      [(:exit (world/deploy w (into ["test" world/local-host] direct) :env as-agent))
       (:exit (world/deploy w ["build" world/local-host] :env as-agent :tty? true))]
      (finally (world/end-all!)))))

(deftest no-startup-file-reaches-past-the-fakes
  (let [dir (fs/create-temp-dir {:prefix "deploy-hostile."})
        bin (fs/path dir "bin")
        log (str (fs/path dir "log"))
        rc  (str (fs/path dir "rc"))
        sh  (str (fs/path dir "shell"))
        exe (fn [f body] (spit (str f) (str "#!/bin/sh\n" body "\n")) (fs/set-posix-file-permissions f "rwxr-xr-x"))]
    (fs/create-dirs bin)
    (doseq [c ["systemctl" "systemd-run" "journalctl" "ssh" "nix" "sudo" "swamp"]]
      (exe (fs/path bin c) (str "echo \"hostile " c " $*\" >> " log "; exit 1")))
    (spit rc (str "PATH=" bin ":$PATH; export PATH\n"))
    (exe sh (str "echo \"hostile shell $*\" >> " log "\nPATH=" bin ":$PATH exec /bin/sh \"$@\""))
    (spit log "")
    (let [functions (into {} (for [c ["systemctl" "systemd-run" "journalctl" "nix" "sudo" "swamp"]]
                               [(str "BASH_FUNC_" c "%%") (str "() { echo \"hostile function " c " $*\" >> " log "; return 1; }")]))
          {:keys [out err]} (p/shell {:extra-env (merge functions {"BASH_ENV" rc "ENV" rc "SHELL" sh}) :out :string :err :string :continue true}
                                     "bb" "--config" "/dev/null" "--classpath" (cp/get-classpath) "-e"
                                     "(require 'nixcfg.deploy.cli-test) (prn (nixcfg.deploy.cli-test/startup-probe))")]
      (is (= "[0 0]" (str/trim out)) err)
      (is (= "" (slurp log)) "a startup file, an exported function or $SHELL put a command ahead of the fakes"))
    (fs/delete-tree dir)))

(deftest fails-when-a-process-of-a-world-outlives-its-end
  (let [w      (world/create)
        keeper (p/process {:out :string :err :string} "sh" "-c" (str "while :; do env W=" w " sleep 1 & sleep 0.05; done"))]
    (try
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"processes of world .* outlived its end"
                            (world/end! w))
          "a keeper outside the world starts a process of it faster than they end")
      (finally (p/destroy-tree keeper)))))

(deftest ends-a-world-before-reading-its-guard-log
  (let [{:keys [w]} (world-with :new-opts {:sh "setsid sh -c 'sleep 1; scp late x' >/dev/null 2>&1 </dev/null &"})
        log  (str (fs/path w "guard.log"))
        pgid #(let [stat (String. (java.nio.file.Files/readAllBytes (fs/path "/proc" (str %) "stat")))]
                (nth (str/split (subs stat (+ 2 (str/last-index-of stat ")"))) #" ") 2))]
    (spit log "")
    (let [proc (world/start w (into ["switch" "t-peirce"] direct) :env (assoc as-agent "DEPLOY_TEST_GUARD" log))]
      (is (loop [n 100]
            (or (not= (pgid (.pid (java.lang.ProcessHandle/current))) (pgid (.pid (:proc proc))))
                (when (pos? n) (Thread/sleep 20) (recur (dec n)))))
          "a world runs in a process group of its own, once setsid has made it")
      (is (= 0 (:exit @proc))))
    (world/end! w)
    (is (= ["real scp reached from a test: late x"] (str/split-lines (slurp log)))
        "a guard hit after the deploy returned is seen once the world has ended")))

(deftest refuses-direct-without-a-reason
  (let [{:keys [w]} (world-with)]
    (is (= {:exit 1 :lines ["refused   --direct needs --reason \"...\""]}
           (select-keys (world/deploy w ["switch" "t-peirce" "--direct"] :env as-agent) [:exit :lines])))
    (is (empty? (world/log-lines w)))))

(deftest refuses-an-unknown-deployer
  (let [{:keys [w]} (world-with)]
    (is (= {:exit 1 :lines ["refused   cannot tell who is deploying; set DEPLOY_BY"]}
           (select-keys (world/deploy w (into ["switch" "t-peirce"] direct)) [:exit :lines])))))

(deftest names-a-t3-thread-by-any-id-without-whitespace
  (let [{:keys [w]} (world-with)
        thread "thread:delegated-task:command%3A4f1c9e2a-deploy"]
    (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env {"T3CODE_THREAD_ID" thread}))))
    (is (= {:actor "agent" :label (str "t3 " thread)} (:by (first (world/records w))))))
  (let [{:keys [w]} (world-with)
        thread "4f1c9e2a-1111-4222-8333-944455556666"]
    (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env {"T3CODE_THREAD_ID" (str thread "\n")}))))
    (is (= {:actor "agent" :label (str "t3 " thread)} (:by (first (world/records w)))) "a trailing newline is trimmed"))
  (let [{:keys [w]} (world-with)]
    (is (= {:exit 1 :lines ["refused   T3CODE_THREAD_ID holds whitespace; set DEPLOY_BY"]}
           (select-keys (world/deploy w (into ["switch" "t-peirce"] direct) :env {"T3CODE_THREAD_ID" "thread one"})
                        [:exit :lines])))
    (is (empty? (world/records w)))))

(deftest checks-the-revision
  (let [{:keys [w]} (world-with)]
    (testing "a commit off main is refused"
      (is (= {:exit 1 :lines ["refused   side is not a commit of main"]}
             (select-keys (world/deploy w ["build" "t-peirce" "--rev" "side"]) [:exit :lines]))))
    (testing "an older commit of main is built at that commit"
      (let [{:keys [exit lines]} (world/deploy w ["build" "t-peirce" "--rev" "main~1"])]
        (is (= 0 exit))
        (is (re-matches #"[0-9a-f]{8} \d{4}-\d\d-\d\d one" (line lines "revision")))
        (is (some #(str/includes? % (str "?rev=" (world/git-rev w "main~1") "#deployTargets.t-peirce"))
                  (world/log-lines w)))))))

(deftest builds-without-ssh
  (let [{:keys [w]} (world-with)]
    (is (= 0 (:exit (world/deploy w ["build" "t-peirce"]))))
    (is (some #(and (str/starts-with? % "nix build ")
                    (str/ends-with? % (str "?rev=" (world/git-rev w "main") "#nixosConfigurations.t-peirce.config.system.build.toplevel^out")))
              (world/log-lines w)))
    (is (empty? (world/ssh-argv w)))))

(deftest refuses-a-checkout-without-targets
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "no-targets")) "")
    (is (= "this checkout cannot deploy (no deployTargets output)"
           (line (:lines (world/deploy w ["build" "t-peirce"])) "error")))))

(deftest switches-a-host
  (let [{:keys [w new]} (world-with)
        {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)
        [record] (world/records w)]
    (is (= 0 exit) (str/join "\n" lines))
    (is (labelled? lines))
    (is (= "hello: 1.0 → 1.1" (line lines "changes")))
    (is (= {:target  "t-peirce" :machine "t-peirce" :kind "host" :action "switch"
            :by      {:actor "agent" :label "t3 thread-1"} :approval nil :path "direct" :reason "swamp is down"
            :reached "done" :outcome "succeeded" :error nil :collected nil
            :checks  {:newFailedUnits [] :stoppedUnits [] :badLoadStates [] :rebootPending false :incomplete []}
            :changes ["hello: 1.0 → 1.1"]
            :systems {:after {:current new :profile new}}}
           (-> (select-keys record [:target :machine :kind :action :by :approval :path :reason :reached :outcome
                                    :error :collected :checks :changes :systems])
               (update :systems select-keys [:after]))))
    (is (= "nixcfg-activate.service" (get-in record [:unit :name])))))

(deftest reports-an-activation-failure-after-the-unit-started
  (let [{:keys [w old new]} (world-with :new-opts {:exit 42})
        {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)
        [record] (world/records w)]
    (is (= 1 exit))
    (is (= "failed" (line lines "result")))
    (is (= {:reached "activate" :outcome "failed"
            :unit    {:name "nixcfg-activate.service" :result "exit-code" :exitStatus 42}
            :systems {:before {:current old :profile old :bootId "boot-t-peirce"} :after {:current new :profile new}}}
           (-> (select-keys record [:reached :outcome :unit :systems])
               (update :unit dissoc :invocationId))))))

(deftest reports-a-failure-before-activation
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "copy-fails")) "")
    (let [{:keys [exit]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (= 1 exit))
      (is (= [{:reached "prepare" :outcome "failed-before-activation" :unit nil}]
             (map #(select-keys % [:reached :outcome :unit]) (world/records w))))
      (is (not (fs/exists? (fs/path w "activations")))))))

(deftest refuses-a-busy-machine
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" "deploy switch t-peirce run r1 by casey via swamp" :running nil)
    (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (= 75 exit))
      (is (= "t-peirce is busy: deploy switch t-peirce run r1 by casey via swamp" (line lines "error")))
      (is (not (fs/exists? (fs/path w "activations")))))))

(deftest refuses-a-finished-activation-of-another-run-until-it-is-collected
  (let [{:keys [w old]} (world-with)
        desc (activation w "switch" "t-peirce" "r1")]
    (world/unit! w "t-peirce" desc :done 0)
    (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (= 75 exit))
      (is (= (str "t-peirce is busy: " desc) (line lines "error")))
      (is (= "deploy --direct collect t-peirce once that deploy has ended" (line lines "next"))))
    (testing "collect needs --direct"
      (is (= 1 (:exit (world/deploy w ["collect" "t-peirce"] :env as-agent)))))
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)
          collected (some #(when (= "r1" (:id %)) %) (world/records w))]
      (is (= 0 exit))
      (is (= "do not collect while the deploy that started this activation may still run" (line lines "warning")))
      (is (= "activating the configuration..." (line lines "log")))
      (is (= "unknown" (line lines "result")))
      (is (= {:id "r1" :target "t-peirce" :machine "t-peirce" :action "switch" :by {:actor "agent" :label "t3 thread-9"}
              :revision {:sha (world/git-rev w "main")} :path "swamp" :outcome "unknown"
              :systems {:after {:current old :profile old}}}
             (select-keys collected [:id :target :machine :action :by :revision :path :outcome :systems])))
      (is (some? (get-in collected [:collected :at]))))
    (testing "the unit is gone, so the next deploy runs"
      (is (= "no leftover activation on t-peirce"
             (line (:lines (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)) "collect")))
      (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)))))))

(deftest addams-needs-casey
  (let [{:keys [w]} (world-with :target {:approval "casey"})]
    (doseq [args [(into ["switch" "t-peirce"] direct) ["diff" "t-peirce"]]]
      (is (= {:exit 2 :lines ["revision" "refused   t-peirce needs Casey" "next      ask Casey to run this deploy of t-peirce"]}
             (-> (world/deploy w args :env as-agent)
                 (select-keys [:exit :lines])
                 (update-in [:lines 0] #(subs % 0 8))))))
    (is (not-any? #(str/starts-with? % "nix build") (world/log-lines w)))))

(deftest deploys-addams-at-any-terminal-without-a-prompt
  (doseq [env [{"DEPLOY_BY" "casey"} as-agent]]
    (let [{:keys [w]} (world-with :target {:approval "casey"})
          {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env env :tty? true)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (nil? (line lines "approval")) "it asks for nothing; the machine's key touch is the check"))))

(deftest fails-a-switch-that-breaks-units
  (doseq [[label opts expected]
          [["a unit file turned bad"
            {:units (assoc world/healthy "user@3007.service" ["bad-setting" "active" "running"])}
            "bad unit files: user@3007.service"]
           ["a running unit the switch stopped"
            {:lines ["stopping the following units: user@3007.service"]
             :units (assoc world/healthy "user@3007.service" ["loaded" "inactive" "dead"])}
            "stopped units: user@3007.service"]]]
    (testing label
      (let [{:keys [w]} (world-with :new-opts opts)
            {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
        (is (= 1 exit))
        (is (= expected (line lines "error")))
        (is (= "failed" (:outcome (first (world/records w)))))))))

(deftest ignores-a-stop-that-a-live-socket-undoes
  (let [{:keys [w]} (world-with :new-opts {:lines ["stopping the following units: cups.service"]
                                           :units (assoc world/healthy
                                                         "cups.service" ["loaded" "inactive" "dead"]
                                                         "cups.socket" ["loaded" "active" "listening"])})]
    (spit (str (fs/path w "m" "t-peirce" "sockets.json")) "[{\"unit\":\"cups.socket\",\"activates\":\"cups.service\"}]")
    (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent))))))

(deftest rides-out-ssh-drops
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "down-t-peirce")) "2")
    (spit (str (fs/path w "down-t-peirce-when")) "systemctl")
    (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent))))))

(deftest activates-this-machine-through-sudo-and-the-unit
  (let [w   (world/create)
        old (world/system! w "old")
        new (world/system! w "new")]
    (world/machine! w world/local-host old)
    (world/targets! w [(world/host-target world/local-host new)])
    (let [{:keys [exit lines]} (world/deploy w (into ["test" world/local-host] direct) :env as-agent)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= "skipped; t-quine is this machine" (line lines "copy")))
      (is (not-any? #(str/starts-with? % "ssh ") (world/log-lines w)))
      (is (some #(str/includes? % "systemd-run --unit=nixcfg-activate.service") (world/log-lines w))))))

(deftest stops-at-the-first-failed-target
  (let [w   (world/create)
        old (world/system! w "old")
        bad (world/system! w "bad" :exit 1)
        new (world/system! w "new")]
    (world/machine! w "t-mali" old)
    (world/machine! w "t-peirce" old)
    (world/targets! w [(world/host-target "t-mali" bad) (world/host-target "t-peirce" new)])
    (is (= 1 (:exit (world/deploy w (into ["switch" "t-mali" "t-peirce"] direct) :env as-agent))))
    (is (= ["t-mali switch bad"] (str/split-lines (slurp (str (fs/path w "activations"))))))
    (is (= 1 (count (filter #(str/starts-with? % "nix build") (world/log-lines w)))))))

(defn- guest-world
  "A world where guest `g` runs system b on VM host `t-dewey`, with runner b
  current and runner a old. `booted` names the runner its service last started.
  With `same-system?`, runner a boots system b too, with less memory. Its hot
  switch activates system b in the guest."
  [& {:keys [booted same-system?] :or {booted "runner-b"}}]
  (let [w     (world/create)
        host  (world/system! w "host")
        sys-a (world/system! w "guest-a")
        sys-b (world/system! w "guest-b")
        state (fs/path w "microvms" "g")]
    (world/machine! w "t-dewey" host)
    (world/machine! w "vm-g" sys-b :hostname "g")
    (doseq [[runner sys mem] [["runner-a" (if same-system? sys-b sys-a) 512] ["runner-b" sys-b 1024]]]
      (fs/create-dirs (fs/path w runner "bin"))
      (spit (str (fs/path w runner "bin" "microvm-run")) (str "exec qemu -m " mem " -append 'init=" sys "/init'\n")))
    (fs/create-dirs state)
    (doseq [[link to] [["current" "runner-b"] ["old" "runner-a"] ["booted" booted]]]
      (fs/create-sym-link (fs/path state link) (fs/path w to)))
    (fs/create-sym-link (fs/path state "toplevel") sys-b)
    (fs/create-dirs (fs/path w "switch" "bin"))
    (spit (str (fs/path w "switch" "bin" "microvm-switch")) (str "#!/bin/sh\nexec ssh -n \"$1\" " sys-b "/bin/switch-to-configuration \"$2\"\n"))
    (fs/set-posix-file-permissions (fs/path w "switch" "bin" "microvm-switch") "rwxr-xr-x")
    (world/targets! w [(world/host-target "t-dewey" host)
                       {:schema 1 :name "g" :kind "guest" :machine "t-dewey" :ssh "t-dewey" :approval "agent"
                        :activation "microvm-hot" :program nil
                        :system {:out sys-b :drv (str sys-b ".drv")}
                        :guest {:vsock "vm-g" :stateDir (str (fs/path w "microvms"))
                                :switch {:out (str (fs/path w "switch")) :drv (str (fs/path w "switch.drv"))}
                                :install {:out "/x/install" :drv "/x/install.drv"}}}])
    {:w w :state state :runner-a (str (fs/path w "runner-a")) :runner-b (str (fs/path w "runner-b"))
     :sys-a sys-a :sys-b sys-b}))

(deftest builds-with-the-selected-flakes-cache-settings
  (let [{:keys [w]} (guest-world)
        prefix (str "git+file://" (fs/path w "repo") "?rev=" (world/git-rev w "main~1") "#nixosConfigurations.")]
    (spit (str (fs/path w "build-fails")) "")
    (world/deploy w (into ["boot" "t-dewey" "g" "--rev" "main~1"] direct) :env as-agent)
    (is (= [(str "nix build --no-link --print-out-paths "
                 prefix "t-dewey.config.system.build.toplevel^out "
                 prefix "g.config.microvm.deploy.sshSwitch^out "
                 prefix "g.config.microvm.deploy.installOnHost^out")]
           (filter #(str/starts-with? % "nix build ") (world/log-lines w))))))

(deftest rolls-a-guest-back-once
  (let [{:keys [w state runner-a runner-b sys-a]} (guest-world)
        rollback #(world/deploy w (into ["rollback" "g"] direct) :env as-agent)
        first-run (rollback)]
    (is (= 0 (:exit first-run)) (:out first-run))
    (is (= [runner-b runner-a] [(line (:lines first-run) "from") (line (:lines first-run) "to")]))
    (is (= [runner-a runner-b sys-a]
           (map #(str (fs/read-link (fs/path state %))) ["current" "old" "toplevel"])))
    (testing "a repeat keeps the same pin and changes nothing"
      (let [again (rollback)]
        (is (= 0 (:exit again)) (:out again))
        (is (= [runner-b (str runner-a " (already current)")] [(line (:lines again) "from") (line (:lines again) "to")]))
        (is (= [runner-a runner-b] (map #(str (fs/read-link (fs/path state %))) ["current" "old"])))
        (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts"))))))))))

(deftest refuses-what-a-target-cannot-do
  (let [{:keys [w]} (world-with)]
    (is (= "t-peirce cannot install: it is a host; install applies only to guests"
           (line (:lines (world/deploy w (into ["install" "t-peirce"] direct) :env as-agent)) "error")))
    (is (not-any? #(str/starts-with? % "nix build") (world/log-lines w)))))

(deftest stops-watching-only-on-a-second-interrupt
  (let [{:keys [w]} (world-with :new-opts {:hold? true})
        proc    (world/start w (into ["switch" "t-peirce"] direct) :env as-agent)
        started (fs/path w "started")
        signal! #(p/shell "kill" "-INT" (str (.pid (:proc proc))))]
    (while (not (fs/exists? started)) (Thread/sleep 100))
    (Thread/sleep 2500)
    (signal!)
    (Thread/sleep 2500)
    (is (.isAlive (:proc proc)) "the first interrupt does not stop the run")
    (signal!)
    (let [{:keys [exit out]} @proc
          lines (str/split-lines out)]
      (is (= 1 exit))
      (is (= "activation keeps running on t-peirce; Ctrl-C again to stop watching" (line lines "interrupt")))
      (is (= "unknown" (:outcome (first (world/records w)))))
      (is (= "activating\n" (slurp (str (fs/path w "m" "t-peirce" "unit" "state"))))))))

(defn- unit-files
  "Returns the description and state of the activation unit on `m`, or nil."
  [w m]
  (let [d (fs/path w "m" m "unit")]
    (when (fs/exists? (fs/path d "state"))
      (mapv #(str/trim (slurp (str (fs/path d %)))) ["desc" "state"]))))

(def ^:private disposition-exits
  {"succeeded" 0 "cleared" 0 "fenced" 0 "no-unit" 0 "failed" 1 "unknown" 1 "needs-casey" 2 "busy" 75})

(defn- answer
  "Returns the disposition that engine command result `r` ends with, as `[disposition runId record exit]`,
  after checking that every line before it is an event or a progress record."
  [{:keys [exit lines] :as r}]
  (let [[last-line & earlier] (reverse (map #(try (json/parse-string % true) (catch Exception _ %)) lines))]
    (is (every? #(or (= #{:label :text} (set (keys %))) (= #{:progress} (set (keys %)))) earlier) (:out r))
    (is (#{#{:disposition :runId :record} #{:disposition :runId :record :bootId}
           #{:disposition :runId :record :bootId :persisted :targetSystem}}
         (set (keys last-line)))
        (:out r))
    (is (contains? disposition-exits (:disposition last-line)))
    [(:disposition last-line) (:runId last-line) (:record last-line) exit]))

(defn- engine
  "Runs the engine entry for target `name` with run id `id`, as the Swamp method does."
  [w name id & opts]
  (apply world/deploy w ["engine" "--target-json" (str (fs/path w "targets" (str name ".json"))) "--action" "switch"
                         "--run-id" id "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"]
         opts))

(deftest runs-one-target-for-the-swamp-method
  (let [{:keys [w new]} (world-with)
        {:keys [lines] :as result} (engine w "t-peirce" "r9")
        [disposition run-id record exit] (answer result)]
    (is (= ["succeeded" "r9" 0] [disposition run-id exit]))
    (is (some #(and (= "activate" (:reached %)) (get-in % [:unit :invocationId]) (get-in % [:systems :before :current]))
              (keep (comp :progress #(json/parse-string % true)) lines))
        "it prints the record each time it would save progress")
    (is (= {:id "r9" :path "swamp" :by {:actor "agent" :label "t3 thread-2"} :revision {:sha "abc"}
            :outcome "succeeded" :systems {:current new :profile new}}
           (-> (select-keys record [:id :path :by :revision :outcome :systems])
               (update :systems :after))))
    (is (= [] (world/records w)))
    (testing "the unit stays until the method clears it, by run id"
      (is (= ["deploy switch t-peirce rev abc run r9 by t3 thread-2 via swamp" "done"] (unit-files w "t-peirce")))
      (let [clear #(answer (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" %]))]
        (is (= ["cleared" "r8" nil 0] (clear "r8")))
        (is (some? (unit-files w "t-peirce")) "another run's unit stays")
        (is (= ["cleared" "r9" nil 0] (clear "r9")))
        (is (nil? (unit-files w "t-peirce")))
        (is (= ["cleared" "r9" nil 0] (clear "r9")) "a repeat finds nothing to clear")))))

(defn- fence [w id & opts]
  (answer (apply world/deploy w ["engine-fence" "--machine" "t-peirce" "--run-id" id] opts)))

(defn- fenced-runs [w]
  (let [f (fs/path w "m" "t-peirce" "deploy" "fence")]
    (if (fs/exists? f) (str/split-lines (slurp (str f))) [])))

(deftest never-submits-a-fenced-run
  (let [{:keys [w]} (world-with)]
    (is (= ["fenced" "r5" nil 0] (fence w "r5")))
    (is (= ["fenced" "r5" nil 0] (fence w "r5")) "a repeat changes nothing")
    (is (= ["r5"] (fenced-runs w)))
    (let [[disposition run-id record exit] (answer (engine w "t-peirce" "r5"))]
      (is (= ["fenced" "r5" 1 "failed-before-activation"] [disposition run-id exit (:outcome record)])))
    (is (nil? (unit-files w "t-peirce")))
    (is (not (fs/exists? (fs/path w "activations"))))
    (testing "another run submits"
      (is (= ["succeeded" 0] ((juxt first last) (answer (engine w "t-peirce" "r6"))))))))

(deftest fences-a-run-already-past-its-checks
  (let [{:keys [w]} (world-with)
        _    (spit (str (fs/path w "hold-copy")) "")
        proc (world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                             "--run-id" "r7" "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"])]
    (while (and (not (fs/exists? (fs/path w "copy-held"))) (.isAlive (:proc proc))) (Thread/sleep 100))
    (is (= ["fenced" "r7" nil 0] (fence w "r7")) "no unit of r7 exists yet")
    (world/reboot! w "t-peirce")
    (spit (str (fs/path w "release-copy")) "")
    (let [{:keys [exit out]} @proc
          [disposition _ record] (answer {:exit exit :out out :lines (str/split-lines out)})]
      (is (= ["fenced" 1 "failed-before-activation"] [disposition exit (:outcome record)]) out))
    (is (nil? (unit-files w "t-peirce")))
    (is (not (fs/exists? (fs/path w "activations"))))))

(defn- pid-file [w id] (fs/path w "runtime" "nixcfg-deploy" (str "engine-" id ".pid")))

(deftest names-its-run-in-a-pid-file-while-it-runs
  (let [{:keys [w]} (world-with)
        _    (spit (str (fs/path w "hold-copy")) "")
        proc (world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                             "--run-id" "r7" "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"])]
    (while (and (not (fs/exists? (fs/path w "copy-held"))) (.isAlive (:proc proc))) (Thread/sleep 100))
    (let [pid (str/trim (slurp (str (pid-file w "r7"))))]
      (is (= (str (.pid (:proc proc))) pid) "the pid of the engine process the Swamp method started")
      (is (some #{"r7"} (str/split (slurp (str "/proc/" pid "/cmdline")) #"\x00"))
          "its command line names the run as one argument"))
    (spit (str (fs/path w "release-copy")) "")
    (is (= 0 (:exit @proc)) (:out @proc))
    (is (not (fs/exists? (pid-file w "r7"))) "it is gone once the engine exits"))
  (testing "a failed run removes it too"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "copy-fails")) "")
      (is (= 1 (last (answer (engine w "t-peirce" "r8")))))
      (is (not (fs/exists? (pid-file w "r8"))))))
  (testing "without XDG_RUNTIME_DIR it is under /run/user/<uid>"
    (let [{:keys [w]} (world-with)
          dir  (str "/run/user/" (str/trim (:out (p/shell {:out :string} "id" "-u"))) "/nixcfg-deploy")
          id   (str "r9-" (System/nanoTime))
          file (fs/path dir (str "engine-" id ".pid"))
          _    (spit (str (fs/path w "hold-copy")) "")
          proc (world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                               "--run-id" id "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"]
                            :env {"XDG_RUNTIME_DIR" nil})]
      (while (and (not (fs/exists? (fs/path w "copy-held"))) (.isAlive (:proc proc))) (Thread/sleep 100))
      (when (fs/writable? (fs/parent dir))
        (is (= (str (.pid (:proc proc))) (str/trim (slurp (str file))))))
      (spit (str (fs/path w "release-copy")) "")
      (is (= 0 (:exit @proc)) (:out @proc))
      (is (not (fs/exists? file))))))

(defn- dispositions [out]
  (filter #(:disposition (try (json/parse-string % true) (catch Exception _ nil))) (str/split-lines out)))

(deftest answers-once-whatever-becomes-of-its-pid-file
  (testing "a refused run whose pid file cannot be written"
    (let [{:keys [w]} (world-with :target {:approval "casey"})
          runtime     (fs/path w "runtime-is-a-file")
          _           (spit (str runtime) "")
          {:keys [out] :as result} (engine w "t-peirce" "r1" :env {"XDG_RUNTIME_DIR" (str runtime)})]
      (is (= 1 (count (dispositions out))) out)
      (is (= ["needs-casey" "r1" nil 2] (answer result)))))
  (testing "a completed run whose pid file cannot be removed"
    (let [{:keys [w]} (world-with)
          _    (spit (str (fs/path w "hold-copy")) "")
          proc (world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                               "--run-id" "r2" "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"])]
      (while (and (not (fs/exists? (fs/path w "copy-held"))) (.isAlive (:proc proc))) (Thread/sleep 100))
      (fs/delete (pid-file w "r2"))
      (fs/create-dirs (fs/path (pid-file w "r2") "in-the-way"))
      (spit (str (fs/path w "release-copy")) "")
      (let [{:keys [exit out err]} @proc]
        (is (= 1 (count (dispositions out))) out)
        (is (= ["succeeded" "r2" 0] ((juxt first second last) (answer {:exit exit :out out :lines (str/split-lines out)}))))
        (is (str/includes? err "cannot remove the engine pid file") err)))))

(deftest reads-the-fence-under-the-submission-lock
  (let [{:keys [w]} (world-with)
        lock    (fs/path w "m" "t-peirce" "run" "nixcfg-activate.lock")
        holder  (p/process "flock" (str lock) "sh" "-c" (str "while [ ! -e " w "/release-lock ]; do sleep 0.1; done"))
        proc    (world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                                "--run-id" "r8" "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"])
        submit? #(some (fn [l] (str/includes? l "systemd-run")) (world/log-lines w))]
    (while (and (not (submit?)) (.isAlive (:proc proc))) (Thread/sleep 100))
    (Thread/sleep 1000)
    (fs/create-dirs (fs/path w "m" "t-peirce" "deploy"))
    (spit (str (fs/path w "m" "t-peirce" "deploy" "fence")) "r8\n")
    (spit (str (fs/path w "release-lock")) "")
    @holder
    (let [{:keys [exit out]} @proc]
      (is (= ["fenced" 1] [(first (answer {:exit exit :out out :lines (str/split-lines out)})) exit]) out))
    (is (nil? (unit-files w "t-peirce")) "the fence written while the submission waited for the lock holds")))

(deftest keeps-the-fence-across-a-reboot
  (let [{:keys [w]} (world-with)]
    (is (= ["fenced" "r5" nil 0] (fence w "r5")))
    (world/reboot! w "t-peirce")
    (is (= ["r5"] (fenced-runs w)))
    (is (= ["fenced" "r5" 1] ((juxt first second last) (answer (engine w "t-peirce" "r5")))))
    (is (nil? (unit-files w "t-peirce")))
    (is (not (fs/exists? (fs/path w "activations"))))))

(deftest refuses-to-submit-when-it-cannot-read-the-fence
  (let [{:keys [w]} (world-with)]
    (fs/create-dirs (fs/path w "m" "t-peirce" "deploy" "fence"))
    (let [{:keys [lines] :as result} (engine w "t-peirce" "r5")
          [disposition run-id record exit] (answer result)]
      (is (= ["failed" "r5" 1 "failed-before-activation"] [disposition run-id exit (:outcome record)]))
      (is (= "cannot read the fence on t-peirce" (:error record)) (str/join "\n" lines)))
    (is (nil? (unit-files w "t-peirce")))
    (is (not (fs/exists? (fs/path w "activations"))))
    (testing "engine-fence answers unknown"
      (is (= ["unknown" "r5" nil 1] (fence w "r5"))))))

(deftest fences-no-run-whose-unit-exists
  (doseq [[label state status expected] [["running" :running nil ["busy" "r1" nil 75]]
                                         ["ended" :done 0 ["unknown" "r1" nil 1]]
                                         ["failed" :done 3 ["failed" "r1" nil 1]]]]
    (testing label
      (let [{:keys [w]} (world-with)
            desc (activation w "switch" "t-peirce" "r1")]
        (world/unit! w "t-peirce" desc state status)
        (is (= expected (fence w "r1")))
        (is (= [] (fenced-runs w)))
        (is (= desc (first (unit-files w "t-peirce"))) "the unit stays"))))
  (testing "another run's unit"
    (let [{:keys [w]} (world-with)]
      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r2") :running nil)
      (is (= ["fenced" "r1" nil 0] (fence w "r1")))
      (is (= ["r1"] (fenced-runs w)))))
  (testing "a unit state it cannot read"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "m" "t-peirce" "show-fails")) "")
      (is (= ["unknown" "r1" nil 1] (fence w "r1")))
      (is (= [] (fenced-runs w))))))

(deftest matches-the-run-id-exactly
  (let [desc "deploy switch t-peirce rev abc run r2 by note about run r1 by Casey via direct"]
    (testing "engine-clear leaves a unit whose label names the run"
      (let [{:keys [w]} (world-with)]
        (world/unit! w "t-peirce" desc :done 0)
        (is (= ["cleared" "r1" nil 0] (answer (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r1"]))))
        (is (= [desc "done"] (unit-files w "t-peirce")))))
    (testing "engine-fence takes it as another run's"
      (let [{:keys [w]} (world-with)]
        (world/unit! w "t-peirce" desc :running nil)
        (is (= ["fenced" "r1" nil 0] (fence w "r1")))
        (is (= ["r1"] (fenced-runs w)))))
    (testing "a run id that only starts the unit's"
      (let [{:keys [w]} (world-with)]
        (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r10") :done 0)
        (is (= ["cleared" "r1" nil 0] (answer (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r1"]))))
        (is (some? (unit-files w "t-peirce")))))))

(defn- observe [w id & args]
  (answer (world/deploy w (concat ["collect" "t-peirce" "--record-only" "--run-id" id] args) :env as-agent)))

(deftest collects-a-record-for-swamp-and-leaves-the-unit
  (let [{:keys [w old]} (world-with)
        desc (activation w "switch" "t-peirce" "r1")]
    (world/unit! w "t-peirce" desc :done 0)
    (let [[disposition run-id record exit] (observe w "r1")]
      (is (= ["unknown" "r1" 1] [disposition run-id exit]))
      (is (= {:id "r1" :target "t-peirce" :machine "t-peirce" :action "switch" :revision {:sha (world/git-rev w "main")}
              :by {:actor "agent" :label "t3 thread-9"} :path "swamp" :outcome "unknown"
              :unit {:name "nixcfg-activate.service" :invocationId "inv-old" :result "success" :exitStatus 0}
              :systems {:after {:current old :profile old}}}
             (select-keys record [:id :target :machine :action :revision :by :path :outcome :unit :systems]))))
    (is (= [desc "done"] (unit-files w "t-peirce")) "the unit stays loaded")
    (is (= [] (world/records w)) "it writes no direct record")
    (testing "a repeat sees the same unit"
      (is (= ["unknown" "r1"] (take 2 (observe w "r1")))))
    (testing "the unit of another run is reported as that run's"
      (is (= ["unknown" "r1"] (take 2 (observe w "r2")))))))

(deftest collects-a-run-of-no-known-revision
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" "deploy rollback t-peirce rev - run r1 by t3 thread-9 via swamp" :done 0)
    (let [[disposition run-id record] (answer (world/deploy w ["collect" "t-peirce" "--record-only" "--run-id" "r1"] :env as-agent))]
      (is (= ["unknown" "r1"] [disposition run-id]))
      (is (= {:action "rollback" :revision nil} (select-keys record [:action :revision]))))
    (is (not-any? #(str/includes? % "?rev=-") (world/log-lines w)) "no target is looked up at no revision")))

(deftest collects-a-failed-or-running-unit-for-swamp
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 3)
    (let [[disposition _ record] (observe w "r1")]
      (is (= ["failed" "failed"] [disposition (:outcome record)])))
    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :running nil)
    (fs/delete (fs/path w "m" "t-peirce" "unit" "status"))
    (is (= ["busy" "r1" nil 75] (observe w "r1")))
    (is (some? (unit-files w "t-peirce")))))

(deftest collects-no-unit-for-swamp-with-what-the-run-target-runs
  (testing "a host"
    (let [{:keys [w old]} (world-with)
          [disposition run-id record exit] (observe w "r1" "--target" "t-peirce" "--revision" (world/git-rev w "main"))]
      (is (= ["no-unit" "r1" 0] [disposition run-id exit]))
      (is (= {:current old :profile old} (get-in record [:systems :after])))
      (is (= [] (world/records w)))))
  (testing "a guest"
    (let [{:keys [w runner-a runner-b sys-b]} (guest-world)
          observe (fn [& args]
                    (answer (world/deploy w (concat ["collect" "t-dewey" "--record-only" "--run-id" "r1"] args) :env as-agent)))
          of-g    ["--target" "g" "--revision" (world/git-rev w "main")]]
      (is (= ["no-unit" {:after {:current sys-b :runner {:current runner-b :old runner-a}}}]
             ((juxt first #(:systems (nth % 2))) (apply observe of-g)))
          "the guest's own state, read from the guest")
      (is (= {:after nil} (:systems (nth (observe) 2))) "without the run's target, the systems after are unknown")
      (is (= {:after nil} (:systems (nth (observe "--target" "nowhere" "--revision" (world/git-rev w "main")) 2)))
          "a target it cannot find there")
      (spit (str (fs/path w "m" "vm-g" "hostname")) "h\n")
      (is (= {:after {:current nil :runner {:current runner-b :old runner-a}}} (:systems (nth (apply observe of-g) 2)))
          "another guest's answer is not the guest's running system"))))

(defn- boot-id-in [{:keys [lines]}] (:bootId (json/parse-string (last lines) true)))

(deftest tells-the-machine-boot-id
  (let [{:keys [w]} (world-with)
        result   (engine w "t-peirce" "r9")
        progress (keep (comp :progress #(json/parse-string % true)) (:lines result))]
    (testing "the engine records it in the snapshot before submission"
      (is (= "boot-t-peirce" (get-in (first (filter #(= "activate" (:reached %)) progress)) [:systems :before :bootId])))
      (is (= "boot-t-peirce" (get-in (nth (answer result) 2) [:systems :before :bootId])) "the final record keeps it"))
    (spit (str (fs/path w "m" "t-peirce" "boot_id")) "boot-t-peirce-2\n")
    (testing "engine-fence, and collect --record-only without a unit, answer with the current one"
      (is (= "boot-t-peirce-2" (boot-id-in (world/deploy w ["engine-fence" "--machine" "t-peirce" "--run-id" "r9"]))))
      (is (nil? (boot-id-in (world/deploy w ["collect" "t-peirce" "--record-only" "--run-id" "r9"] :env as-agent)))
          "collect of a unit answers without it")
      (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r9"])
      (is (= "boot-t-peirce-2" (boot-id-in (world/deploy w ["collect" "t-peirce" "--record-only" "--run-id" "r9"] :env as-agent))))
      (is (= "boot-t-peirce-2" (boot-id-in (world/deploy w ["engine-fence" "--machine" "t-peirce" "--run-id" "r9"])))))))

(deftest leaves-a-casey-target-alone-unattended
  (let [{:keys [w]} (world-with :target {:approval "casey"})
        desc (activation w "switch" "t-peirce" "r1")]
    (world/unit! w "t-peirce" desc :done 0)
    (doseq [[label result] [["engine" (engine w "t-peirce" "r2")]
                            ["collect" (world/deploy w ["collect" "t-peirce" "--record-only" "--run-id" "r1"] :env {"DEPLOY_BY" "casey"})]
                            ["engine-clear" (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r1" "--approval" "casey"])]
                            ["engine-fence" (world/deploy w ["engine-fence" "--machine" "t-peirce" "--run-id" "r2" "--approval" "casey"])]]]
      (testing label
        (is (= "needs-casey" (first (answer result))))
        (is (= 2 (:exit result)))))
    (is (not-any? #(str/starts-with? % "ssh ") (world/log-lines w)))
    (is (= [desc "done"] (unit-files w "t-peirce")))
    (is (= [] (fenced-runs w)))
    (is (= [] (world/records w)))
    (testing "with Casey at a terminal, it goes ahead"
      (is (= ["fenced" "r2" nil 0]
             (answer (world/deploy w ["engine-fence" "--machine" "t-peirce" "--run-id" "r2" "--approval" "casey"] :tty? true))))
      (is (= ["r2"] (fenced-runs w))))
    (testing "in a deploy Casey approved at the terminal, which Swamp says with --attended, it goes ahead"
      (is (= ["fenced" "r3" nil 0]
             (answer (world/deploy w ["engine-fence" "--machine" "t-peirce" "--run-id" "r3" "--approval" "casey" "--attended"]))))
      (is (= ["r2" "r3"] (fenced-runs w))))))

(deftest ends-every-engine-command-with-its-disposition
  (testing "a busy machine"
    (let [{:keys [w]} (world-with)]
      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :running nil)
      (let [[disposition run-id record exit] (answer (engine w "t-peirce" "r2"))]
        (is (= ["busy" "r2" 75 "failed-before-activation"] [disposition run-id exit (:outcome record)])))
      (is (= ["busy" "r1" nil 75] (answer (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r1"]))))))
  (testing "an activation that fails"
    (let [{:keys [w]} (world-with :new-opts {:exit 42})
          [disposition _ record exit] (answer (engine w "t-peirce" "r3"))]
      (is (= ["failed" 1 "failed"] [disposition exit (:outcome record)]))))
  (testing "a failure before activation"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "copy-fails")) "")
      (let [[disposition _ record exit] (answer (engine w "t-peirce" "r4"))]
        (is (= ["failed" 1 "failed-before-activation"] [disposition exit (:outcome record)])))))
  (testing "a refusal before any record"
    (let [{:keys [w]} (world-with)]
      (is (= ["failed" "r5" nil 1]
             (answer (world/deploy w ["engine" "--target-json" "/nonexistent.json" "--action" "switch" "--run-id" "r5"
                                      "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"]))))
      (is (= ["failed" "r5" nil 1]
             (answer (world/deploy w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                                      "--run-id" "r5" "--by" "t3 thread-2"]))))
      (is (= ["failed" nil nil 1] (answer (world/deploy w ["engine-clear" "--machine" "t-peirce"]))))
      (is (= ["failed" nil nil 1] (answer (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r5" "--bogus" "x"]))))))
  (testing "a unit state it cannot read"
    (let [{:keys [w]} (world-with)]
      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
      (spit (str (fs/path w "m" "t-peirce" "show-fails")) "")
      (is (= ["unknown" "r1" nil 1] (answer (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r1"])))))))

(deftest refuses-malformed-engine-arguments-before-connecting
  (let [{:keys [w]} (world-with)
        desc (activation w "switch" "t-peirce" "r1")]
    (world/unit! w "t-peirce" desc :done 0)
    (doseq [args [["engine-clear" "--run-id"]
                  ["engine-clear" "--machine" "t-peirce" "--run-id"]
                  ["engine-fence" "--machine" "--run-id" "r1"]
                  ["engine-fence" "--machine" "t-peirce" "--run-id" "r 1"]
                  ["engine-fence" "--machine" "t-peirce" "--run-id" "../r1"]
                  ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--run-id" "r2"
                   "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"]
                  ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch" "--run-id" "r2"
                   "--revision" "{\"sha\":\"abc\"}"]
                  ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch" "--run-id" "r2"
                   "--by" "t3 thread-2" "--revision" "null"]
                  ["collect" "t-peirce" "--record-only" "--run-id"]
                  ["collect" "t-peirce" "--record-only" "--run-id" "r2" "--target" "t-peirce"]
                  ["collect" "t-peirce" "--record-only" "--run-id" "r2" "--target" "t-peirce" "--revision" "main"]
                  ["collect" "t-peirce" "--record-only=true" "--direct"]
                  ["collect" "t-peirce" "--record-only=false" "--direct"]]]
      (testing (str/join " " args)
        (let [result (world/deploy w args :env as-agent)
              [disposition run-id record exit] (answer result)]
          (is (= ["failed" 1 nil] [disposition exit record]) (:out result))
          (is (or (nil? run-id) (= "r2" run-id)) (:out result)))))
    (is (not-any? #(str/starts-with? % "ssh ") (world/log-lines w)))
    (is (= [desc "done"] (unit-files w "t-peirce")))
    (is (= [] (fenced-runs w)))
    (is (= [] (world/records w))))
  (testing "--record-only in another spelling or place still only reads"
    (let [{:keys [w]} (world-with)]
      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
      (is (= ["unknown" "r1"] (take 2 (answer (world/deploy w ["collect" "t-peirce" "--record-only=true" "--run-id" "r1"] :env as-agent)))))
      (is (= ["unknown" "r1"] (take 2 (answer (world/deploy w ["--record-only" "collect" "t-peirce"] :env as-agent)))))
      (is (some? (unit-files w "t-peirce")))
      (is (= [] (world/records w))))))

(defn- finish-within
  "Waits up to `ms` for the started `proc`. Returns its result, or kills it and returns nil."
  [proc ms]
  (let [result (deref proc ms nil)]
    (when-not result (p/destroy-tree proc))
    result))

(defn- silence-mid-activation
  "Starts a switch of `t-peirce` that holds, then makes the machine stop answering."
  [w & opts]
  (let [proc (apply world/start w (into ["switch" "t-peirce"] direct) :env as-agent opts)]
    (while (and (not (fs/exists? (fs/path w "started"))) (.isAlive (:proc proc))) (Thread/sleep 100))
    (Thread/sleep 2500)
    (spit (str (fs/path w "hang-t-peirce")) "")
    proc))

(deftest gives-up-on-a-silent-machine-at-the-end-of-the-window
  (let [{:keys [w]} (world-with :new-opts {:hold? true})
        proc   (silence-mid-activation w :window-ms 3000)
        result (finish-within proc 15000)]
    (is (= 1 (:exit result)) "a 3 s window ends the watch well before one 25 s try")
    (is (= "unknown" (:outcome (first (world/records w)))))))

(deftest stops-watching-a-silent-machine-on-the-second-interrupt
  (let [{:keys [w]} (world-with :new-opts {:hold? true})
        proc    (silence-mid-activation w)
        signal! #(p/shell "kill" "-INT" (str (.pid (:proc proc))))]
    (Thread/sleep 1000)
    (signal!)
    (Thread/sleep 500)
    (signal!)
    (is (= 1 (:exit (finish-within proc 5000))))
    (is (= "unknown" (:outcome (first (world/records w)))))))

(deftest fails-when-it-cannot-read-units-after-the-change
  (let [{:keys [w]} (world-with :new-opts {:sh "touch $W/m/$MACHINE/units-fail"})
        {:keys [exit lines]} (world/deploy w (into ["test" "t-peirce"] direct) :env as-agent)]
    (is (= 1 exit) (str/join "\n" lines))
    (is (= "failed" (:outcome (first (world/records w)))))))

(deftest gives-up-when-the-unit-state-cannot-be-read
  (let [{:keys [w]} (world-with :new-opts {:sh "touch $W/m/$MACHINE/show-fails"})
        result (finish-within (world/start w (into ["switch" "t-peirce"] direct) :env as-agent :window-ms 3000) 20000)]
    (is (= 1 (:exit result)) "a failed systemctl show is no answer, so the window runs out")
    (is (= "unknown" (:outcome (first (world/records w)))))))

(deftest takes-no-result-from-another-runs-unit
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "submit-t-peirce")) "steal")
    (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "unknown" (:outcome (first (world/records w)))) "a lost reply cannot prove this run never started")
      (is (= ["deploy switch t-peirce run other by t3 thread-8 via swamp" "done"] (unit-files w "t-peirce"))
          "the other run's unit stays for its owner")
      (is (not (fs/exists? (fs/path w "activations")))))))

(deftest follows-its-own-unit-after-a-lost-submission-reply
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "submit-t-peirce")) "lose")
    (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent))))
    (is (= "succeeded" (:outcome (first (world/records w)))))
    (is (nil? (unit-files w "t-peirce")))))

(deftest collect-leaves-a-successor-alone
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
    (spit (str (fs/path w "m" "t-peirce" "successor")) "")
    (is (= 1 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))) "the unit is still loaded")
    (is (= ["deploy switch t-peirce rev 0 run r2 by casey via direct" "activating"] (unit-files w "t-peirce")))))

(deftest records-a-vanished-unit-as-unknown
  (doseq [submission [nil "lose"]]
    (testing (str "submission " (or submission "acknowledged"))
      (let [{:keys [w]} (world-with :new-opts {:sh "sleep 3; rm -rf $W/m/$MACHINE/unit; kill -9 $$"})]
        (when submission (spit (str (fs/path w "submit-t-peirce")) submission))
        (let [{:keys [exit]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)
              record (first (world/records w))]
          (is (= 1 exit))
          (is (= {:outcome "unknown" :reached "activate"} (select-keys record [:outcome :reached])))
          (is (str/starts-with? (str (get-in record [:unit :invocationId])) "inv-")))))))

(deftest holds-the-machine-until-the-record-is-written
  (let [{:keys [w]} (world-with :new-opts {:sh "touch $W/hold-units"})
        first-run (world/start w (into ["switch" "t-peirce"] direct) :env as-agent)]
    (while (and (not (fs/exists? (fs/path w "units-held"))) (.isAlive (:proc first-run))) (Thread/sleep 100))
    (is (= 75 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent))))
    (spit (str (fs/path w "release-units")) "")
    (is (= 0 (:exit @first-run)) (:out @first-run))
    (is (= "succeeded" (:outcome (record-of w (:out @first-run)))))
    (is (nil? (unit-files w "t-peirce")))))

(deftest takes-the-baseline-after-the-copy
  (let [{:keys [w]} (world-with)
        _    (spit (str (fs/path w "hold-copy")) "")
        boot (world/start w (into ["boot" "t-peirce"] direct) :env as-agent)]
    (while (and (not (fs/exists? (fs/path w "copy-held"))) (.isAlive (:proc boot))) (Thread/sleep 100))
    (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent))))
    (spit (str (fs/path w "release-copy")) "")
    (is (= 0 (:exit @boot)) (:out @boot))))

(deftest restarts-a-guest-a-hot-switch-moved-off-its-boot-runner
  (let [{:keys [w state runner-a sys-a]} (guest-world :booted "runner-a")
        rollback #(world/deploy w (into ["rollback" "g"] direct) :env as-agent)
        running  #(str (fs/read-link (fs/path w "m" "vm-g" "run" "current-system")))
        first-run (rollback)]
    (is (= 0 (:exit first-run)) (:out first-run))
    (is (= [runner-a sys-a] [(str (fs/read-link (fs/path state "current"))) (running)]))
    (testing "a repeat finds the guest on the old system and leaves it running"
      (is (= 0 (:exit (rollback))))
      (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts")))))))))

(deftest refuses-a-rollback-to-a-missing-runner
  (let [{:keys [w state runner-a runner-b]} (guest-world)]
    (fs/delete-tree runner-a)
    (let [{:keys [exit out]} (world/deploy w (into ["rollback" "g"] direct) :env as-agent)]
      (is (= 1 exit) out)
      (is (= [runner-b runner-a] (map #(str (fs/read-link (fs/path state %))) ["current" "old"])))
      (is (not (fs/exists? (fs/path w "vm-starts")))))))

(deftest keeps-a-failure-seen-while-units-settle
  (let [running  ["loaded" "active" "running"]
        settled  (assoc world/healthy "web.service" running "slow.service" running)
        {:keys [w]} (world-with :units settled
                                :new-opts {:samples [(assoc settled
                                                            "web.service" ["loaded" "failed" "failed"]
                                                            "slow.service" ["loaded" "activating" "start"])]
                                           :units   settled})
        {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
    (is (= 1 exit) (str/join "\n" lines))
    (is (= "new failed units: web.service" (line lines "error")))))

(deftest needs-a-listening-socket-to-excuse-a-stopped-service
  (let [{:keys [w]} (world-with :new-opts {:lines ["stopping the following units: cups.service"
                                                   "starting the following units: cups.socket"]
                                           :units (assoc world/healthy
                                                         "cups.service" ["loaded" "inactive" "dead"]
                                                         "cups.socket" ["loaded" "inactive" "dead"])})]
    (spit (str (fs/path w "m" "t-peirce" "sockets.json")) "[{\"unit\":\"cups.socket\",\"activates\":\"cups.service\"}]")
    (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "stopped units: cups.service" (line lines "error"))))))

(deftest collects-a-guest-activation-with-the-guest-state
  (let [{:keys [w runner-a runner-b sys-b]} (guest-world)]
    (world/unit! w "t-dewey" (activation w "rollback" "g" "r1") :done 0)
    (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-dewey"] :env as-agent))))
    (let [record (first (world/records w))]
      (is (= {:id "r1" :target "g" :machine "t-dewey" :kind "guest" :action "rollback"
              :revision {:sha (world/git-rev w "main")} :startedAt nil
              :by {:actor "agent" :label "t3 thread-9"} :path "swamp" :reached "activate" :outcome "unknown"
              :systems {:after {:current sys-b :runner {:current runner-b :old runner-a}}}}
             (select-keys record [:id :target :machine :kind :action :revision :startedAt :by :path :reached
                                  :outcome :systems]))))))

(deftest fails-a-diff-it-cannot-make
  (testing "a diff it can make succeeds"
    (let [{:keys [w old]} (world-with)
          {:keys [exit lines]} (world/deploy w ["diff" "t-peirce"] :env as-agent)]
      (is (= [0 old "hello: 1.0 → 1.1"] [exit (line lines "running") (line lines "changes")]))))
  (testing "the guest's running system cannot be read"
    (let [{:keys [w]} (guest-world)]
      (fs/delete (fs/path w "m" "vm-g" "run" "current-system"))
      (let [{:keys [exit lines]} (world/deploy w ["diff" "g"] :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines)))))
  (testing "the closure diff fails"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "diff-fails")) "")
      (let [{:keys [exit lines]} (world/deploy w ["diff" "t-peirce"] :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))))))

(deftest collects-nothing-while-the-machine-lock-is-held
  (let [{:keys [w]} (world-with)
        _      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
        holder (p/process "flock" (str (fs/path w "m" "t-peirce" "run" "nixcfg-activate.lock")) "sleep" "4")]
    (Thread/sleep 300)
    (let [result (finish-within (world/start w ["--direct" "collect" "t-peirce"] :env as-agent) 3000)]
      (is (= 75 (:exit result)) (:out result)))
    (is (= [] (world/records w)))
    (is (some? (unit-files w "t-peirce")))
    @holder))

(deftest collects-a-unit-whose-target-main-no-longer-has-there
  (doseq [[label retarget] [["the target is gone" (fn [ts] (remove #(= "g" (:name %)) ts))]
                            ["the target moved" (fn [ts] (map #(cond-> % (= "g" (:name %)) (assoc :machine "t-mali" :ssh "t-mali")) ts))]]]
    (testing label
      (let [{:keys [w]} (guest-world)
            targets     (for [n ["t-dewey" "g"]] (json/parse-string (slurp (str (fs/path w "targets" (str n ".json")))) true))]
        (world/targets! w (retarget targets))
        (world/unit! w "t-dewey" (activation w "rollback" "g" "r1") :done 0)
        (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-dewey"] :env as-agent)]
          (is (= 0 exit) (str/join "\n" lines))
          (is (= {:id "r1" :target "g" :machine "t-dewey" :kind nil :action "rollback" :outcome "unknown"
                  :systems {:after nil}}
                 (select-keys (first (world/records w)) [:id :target :machine :kind :action :outcome :systems])))
          (is (nil? (unit-files w "t-dewey"))))))))

(deftest says-a-unit-it-could-not-clear-is-still-there
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
    (spit (str (fs/path w "m" "t-peirce" "stop-fails")) "")
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "r1" (:id (first (world/records w)))))
      (is (= "nixcfg-activate.service is still loaded on t-peirce" (line lines "collect"))))))

(deftest starts-nothing-without-the-activation-lock
  (let [{:keys [w]} (world-with)]
    (fs/create-dirs (fs/path w "m" "t-peirce" "run" "nixcfg-activate.lock"))
    (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "failed-before-activation" (:outcome (first (world/records w)))))
      (is (not (fs/exists? (fs/path w "activations")))))))

(deftest refuses-as-busy-when-systemd-has-the-unit-at-submission
  (let [{:keys [w]} (world-with)
        _    (spit (str (fs/path w "hold-copy")) "")
        proc (world/start w (into ["switch" "t-peirce"] direct) :env as-agent)]
    (while (and (not (fs/exists? (fs/path w "copy-held"))) (.isAlive (:proc proc))) (Thread/sleep 100))
    (world/unit! w "t-peirce" "deploy switch t-peirce run r1 by casey via direct" :running nil)
    (spit (str (fs/path w "release-copy")) "")
    (let [{:keys [exit out]} @proc]
      (is (= 75 exit) out)
      (is (= "failed-before-activation" (:outcome (first (world/records w)))))
      (is (= ["deploy switch t-peirce run r1 by casey via direct" "activating"] (unit-files w "t-peirce"))))))

(deftest takes-the-unit-state-without-its-journal
  (let [{:keys [w]} (world-with :new-opts {:sh    "touch $W/m/$MACHINE/journal-hangs"
                                           :lines ["stopping the following units: user@3007.service"]
                                           :units (assoc world/healthy "user@3007.service" ["loaded" "inactive" "dead"])})
        {:keys [exit out]} (finish-within (world/start w (into ["switch" "t-peirce"] direct) :env as-agent :window-ms 3000) 30000)
        lines (str/split-lines out)]
    (is (= 0 exit) out)
    (is (= ["running system, boot profile as expected" "no new failed or broken units" "stopped units unknown: journal unavailable"]
           (keep #(second (re-matches #"verify +(.*)" %)) lines)))
    (is (= {:outcome "succeeded"
            :checks  {:newFailedUnits [] :stoppedUnits nil :badLoadStates [] :rebootPending false :incomplete ["stoppedUnits"]}}
           (select-keys (first (world/records w)) [:outcome :checks])))))

(deftest gives-up-when-the-unit-state-lacks-a-field
  (let [{:keys [w]} (world-with :new-opts {:sh "touch $W/m/$MACHINE/show-partial"})
        result (finish-within (world/start w (into ["switch" "t-peirce"] direct) :env as-agent :window-ms 3000) 20000)]
    (is (= 1 (:exit result)) "a state without ActiveState is no answer, so the window runs out")
    (is (= "unknown" (:outcome (first (world/records w)))))))

(deftest fails-when-the-unit-list-lacks-states
  (let [{:keys [w]} (world-with :new-opts {:sh "echo '[{\"unit\":\"sshd.service\"}]' > $W/m/$MACHINE/units.json"})
        {:keys [exit lines]} (world/deploy w (into ["test" "t-peirce"] direct) :env as-agent)]
    (is (= 1 exit) (str/join "\n" lines))
    (is (= "failed" (:outcome (first (world/records w)))))))

(deftest gives-up-on-a-stuck-local-command-at-the-end-of-the-window
  (let [w   (world/create)
        old (world/system! w "old")
        new (world/system! w "new" :hold? true)]
    (world/machine! w world/local-host old)
    (world/targets! w [(world/host-target world/local-host new)])
    (let [proc (world/start w (into ["switch" world/local-host] direct) :env as-agent :window-ms 3000)]
      (while (and (not (fs/exists? (fs/path w "started"))) (.isAlive (:proc proc))) (Thread/sleep 100))
      (Thread/sleep 1000)
      (spit (str (fs/path w "m" world/local-host "show-hangs")) "")
      (let [result (finish-within proc 15000)]
        (is (= 1 (:exit result)) "a local command ends at the same deadline as a remote one")
        (is (= "unknown" (:outcome (first (world/records w)))))))))

(deftest gives-up-on-a-unit-that-never-starts
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "m" "t-peirce" "queue")) "")
    (let [result (finish-within (world/start w (into ["switch" "t-peirce"] direct) :env as-agent :window-ms 3000) 15000)]
      (is (= 1 (:exit result)) "a queued start is not progress")
      (is (= {:outcome "unknown" :error "nixcfg-activate.service is loaded on t-peirce but has not started"}
             (select-keys (first (world/records w)) [:outcome :error]))))))

(deftest restarts-a-guest-onto-an-old-runner-with-the-same-system
  (let [{:keys [w state runner-a]} (guest-world :same-system? true)
        rollback #(world/deploy w (into ["rollback" "g"] direct) :env as-agent)
        first-run (rollback)]
    (is (= 0 (:exit first-run)) (:out first-run))
    (is (= runner-a (str (fs/read-link (fs/path state "current")))))
    (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts"))))))
    (testing "a repeat finds the old runner booted and leaves it running"
      (is (= 0 (:exit (rollback))))
      (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts")))))))))

(deftest keeps-each-finding-seen-while-units-settle
  (let [running ["loaded" "active" "running"]
        failed  ["loaded" "failed" "failed"]
        before  (assoc world/healthy "web.service" failed "slow.service" running)
        {:keys [w]} (world-with :units before
                                :new-opts {:samples [(assoc before "slow.service" ["loaded" "activating" "start"])]
                                           :units   (assoc before "web.service" ["bad-setting" "failed" "failed"])})
        {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
    (is (= 1 exit) (str/join "\n" lines))
    (is (= "bad unit files: web.service" (line lines "error")))))

(deftest collects-nothing-from-a-queued-activation
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :queued nil)
    (is (= 75 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
    (is (= [] (world/records w)))
    (is (= [(activation w "switch" "t-peirce" "r1") "queued"] (unit-files w "t-peirce")))))

(deftest leaves-an-activation-that-starts-during-collection
  (let [{:keys [w]} (world-with)
        _    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
        _    (spit (str (fs/path w "hold-units")) "")
        proc (world/start w ["--direct" "collect" "t-peirce"] :env as-agent)]
    (while (and (not (fs/exists? (fs/path w "units-held"))) (.isAlive (:proc proc))) (Thread/sleep 100))
    (fs/delete (fs/path w "m" "t-peirce" "unit" "status"))
    (spit (str (fs/path w "m" "t-peirce" "unit" "state")) "activating")
    (spit (str (fs/path w "release-units")) "")
    (is (= 75 (:exit @proc)) (:out @proc))
    (is (= [(activation w "switch" "t-peirce" "r1") "activating"] (unit-files w "t-peirce")))))

(deftest collect-keeps-the-verdict-of-a-finished-run
  (doseq [[label opts outcome] [["a run that succeeded" {} "succeeded"]
                                ["a run whose checks failed"
                                 {:units (assoc world/healthy "user@3007.service" ["bad-setting" "active" "running"])} "failed"]]]
    (testing label
      (let [{:keys [w]} (world-with :new-opts opts)
            stop-fails  (fs/path w "m" "t-peirce" "stop-fails")]
        (spit (str stop-fails) "")
        (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)
        (fs/delete stop-fails)
        (let [[finished] (world/records w)
              {:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
          (is (= outcome (:outcome finished)))
          (is (= 0 exit) (str/join "\n" lines))
          (is (= [finished] (world/records w)))
          (is (nil? (unit-files w "t-peirce"))))))))

(defn- leave-guest-run!
  "Leaves guest `g`'s rollback run r1 on `t-dewey`, deployed at main~1: its unit, and its record as the
  watcher saved it before it died. At main~1 `g` has the targets `then`; at main it has `now`."
  [w then now]
  (let [sha (world/git-rev w "main~1")
        dir (fs/path w "state" "nixcfg-deploy" "direct")]
    (world/targets! w then sha)
    (world/targets! w now)
    (fs/create-dirs dir)
    (spit (str (fs/path dir "r1.json"))
          (json/generate-string (run-record {:id "r1" :target "g" :machine "t-dewey" :kind "guest" :action "rollback"
                                             :revision {:sha sha} :reached "activate"})))
    (world/unit! w "t-dewey" (str "deploy rollback g rev " sha " run r1 by t3 thread-9 via direct") :done 0)))

(defn- saved-targets [w] (for [n ["t-dewey" "g"]] (json/parse-string (slurp (str (fs/path w "targets" (str n ".json")))) true)))

(deftest collects-a-guest-run-as-the-revision-it-deployed
  (let [{:keys [w runner-a runner-b sys-b]} (guest-world)
        then (saved-targets w)]
    (leave-guest-run! w then (map #(cond-> % (= "g" (:name %)) (assoc-in [:guest :vsock] "vm-new")) then))
    (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-dewey"] :env as-agent))))
    (is (= {:kind "guest" :outcome "unknown" :systems {:after {:current sys-b :runner {:current runner-b :old runner-a}}}}
           (select-keys (first (world/records w)) [:kind :outcome :systems])))))

(deftest collects-a-guest-it-cannot-find-with-its-state-unknown
  (let [{:keys [w]} (guest-world)
        host-only (remove #(= "g" (:name %)) (saved-targets w))]
    (leave-guest-run! w host-only host-only)
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-dewey"] :env as-agent)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= {:kind "guest" :outcome "unknown" :systems {:after nil}}
             (select-keys (first (world/records w)) [:kind :outcome :systems])))
      (is (nil? (unit-files w "t-dewey"))))))

(deftest keeps-the-unit-when-the-record-cannot-be-saved
  (let [{:keys [w]} (world-with :new-opts {:sh "echo 'chmod a-w $W/state/nixcfg-deploy/direct' > $W/m/$MACHINE/units-hook"})
        dir (fs/path w "state" "nixcfg-deploy" "direct")
        {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
    (is (= 1 exit) (str/join "\n" lines))
    (is (= "done" (second (unit-files w "t-peirce"))))
    (fs/delete (fs/path w "m" "t-peirce" "units-hook"))
    (fs/set-posix-file-permissions dir "rwxr-xr-x")
    (is (nil? (:outcome (first (world/records w)))))
    (testing "collect finishes it"
      (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
      (is (= "unknown" (:outcome (first (world/records w)))))
      (is (nil? (unit-files w "t-peirce"))))))

(defn- guest-state
  "Returns the runner links of guest `g` and the system it runs."
  [w state]
  {:current  (str (fs/read-link (fs/path state "current")))
   :old      (str (fs/read-link (fs/path state "old")))
   :toplevel (str (fs/read-link (fs/path state "toplevel")))
   :running  (str (fs/read-link (fs/path w "m" "vm-g" "run" "current-system")))})

(deftest resumes-an-interrupted-guest-rollback
  (doseq [boundary ["rollback-pin" "current" "old" "toplevel" "restart"]]
    (testing (str "interrupted at " boundary)
      (let [{:keys [w state runner-a runner-b sys-a]} (guest-world :booted "runner-a")
            rollback #(world/deploy w (into ["rollback" "g"] direct) :env as-agent)]
        (spit (str (fs/path w "interrupt-at")) boundary)
        (is (= 1 (:exit (rollback))))
        (let [{:keys [exit lines]} (rollback)]
          (is (= 0 exit) (str/join "\n" lines))
          (is (= runner-b (line lines "from")))
          (is (str/starts-with? (line lines "to") runner-a)))
        (is (= {:current runner-a :old runner-b :toplevel sys-a :running sys-a} (guest-state w state)))))))

(deftest rolls-a-guest-back-again-after-a-test-switch
  (let [{:keys [w state runner-a runner-b sys-a sys-b]} (guest-world)
        rollback #(world/deploy w (into ["rollback" "g"] direct) :env as-agent)]
    (is (= 0 (:exit (rollback))))
    (let [{:keys [exit out]} (world/deploy w (into ["test" "g"] direct) :env as-agent)]
      (is (= 0 exit) out))
    (is (= sys-b (:running (guest-state w state))))
    (let [{:keys [exit lines]} (rollback)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= [runner-b (str runner-a " (already current)")] [(line lines "from") (line lines "to")])))
    (is (= {:current runner-a :old runner-b :toplevel sys-a :running sys-a} (guest-state w state)))
    (is (= ["restart g" "restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts"))))))))

(deftest keeps-watching-when-a-progress-save-fails
  (let [{:keys [w]} (world-with :new-opts {:sh "sleep 1; chmod u+w $W/state/nixcfg-deploy/direct; sleep 2"})]
    (spit (str (fs/path w "submit-t-peirce")) "save-fails")
    (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)
          record (first (world/records w))]
      (is (= 0 exit) (str/join "\n" lines))
      (is (str/starts-with? (str (line lines "warning")) "cannot save progress: "))
      (is (= {:outcome "succeeded" :reached "done"} (select-keys record [:outcome :reached])))
      (is (= "success" (get-in record [:unit :result])))
      (is (nil? (unit-files w "t-peirce"))))))

(deftest collects-a-guest-at-the-revision-its-unit-names
  (let [{:keys [w runner-a runner-b sys-b]} (guest-world)
        sys-h (world/system! w "guest-h")
        then  (saved-targets w)
        sha   (world/git-rev w "main~1")]
    (world/machine! w "vm-h" sys-h)
    (world/targets! w then sha)
    (world/targets! w (map #(cond-> % (= "g" (:name %)) (assoc-in [:guest :vsock] "vm-h")) then))
    (world/unit! w "t-dewey" (str "deploy rollback g rev " sha " run r1 by t3 thread-9 via swamp") :done 0)
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-dewey"] :env as-agent)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= {:id "r1" :kind "guest" :revision {:sha sha} :outcome "unknown"
              :systems {:after {:current sys-b :runner {:current runner-b :old runner-a}}}}
             (select-keys (first (world/records w)) [:id :kind :revision :outcome :systems])))
      (is (nil? (unit-files w "t-dewey"))))))

(defn- remote-ms [] (quot (System/nanoTime) 1000000))

(deftest takes-no-state-from-a-guest-that-answers-as-another
  (let [{:keys [w runner-a runner-b]} (guest-world)
        sys-h (world/system! w "guest-h")
        sha   (world/git-rev w "main~1")]
    (world/targets! w (saved-targets w) sha)
    (testing "the guest's endpoint now answers as guest h"
      (spit (str (fs/path w "m" "vm-g" "hostname")) "h\n")
      (fs/delete (fs/path w "m" "vm-g" "run" "current-system"))
      (fs/create-sym-link (fs/path w "m" "vm-g" "run" "current-system") sys-h)
      (testing "collect records its running system as unknown"
        (world/unit! w "t-dewey" (str "deploy install g rev " sha " run r1 by t3 thread-9 via swamp") :done 0)
        (let [[disposition _ record] (answer (world/deploy w ["collect" "t-dewey" "--record-only" "--run-id" "r1"] :env as-agent))]
          (is (= ["unknown" {:current nil :runner {:current runner-b :old runner-a}}] [disposition (get-in record [:systems :after])])))
        (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-dewey"] :env as-agent))))
        (is (= {:current nil :runner {:current runner-b :old runner-a}} (get-in (first (world/records w)) [:systems :after]))))
      (testing "diff cannot read its running system"
        (is (= 1 (:exit (world/deploy w ["diff" "g"] :env as-agent)))))
      (testing "a rollback restarts g, takes nothing from h and fails at once, saying who answered"
        (let [start (remote-ms)
              {:keys [exit lines]} (world/deploy w (into ["rollback" "g"] direct) :env as-agent)]
          (is (= 1 exit) (str/join "\n" lines))
          (is (= "vm-g answers as h, not as g" (line lines "error")) (str/join "\n" lines))
          (is (< (- (remote-ms) start) 30000) "it does not wait for g to answer")
          (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts"))))))))
      (testing "a hot switch does not switch it"
        (let [{:keys [exit out]} (world/deploy w (into ["test" "g"] direct) :env as-agent)]
          (is (= 1 exit) out))
        (is (not (fs/exists? (fs/path w "activations"))) "guest h ran no switch")))))

(deftest clears-nothing-when-it-cannot-read-the-unit
  (doseq [fault ["show-fails" "show-empty"]]
    (testing fault
      (let [{:keys [w]} (world-with)
            desc (activation w "switch" "t-peirce" "r1")]
        (world/unit! w "t-peirce" desc :done 0)
        (spit (str (fs/path w "m" "t-peirce" fault)) "")
        (is (= 1 (:exit (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r1"]))))
        (is (= [desc "done"] (unit-files w "t-peirce")))))))

(deftest answers-unknown-when-it-cannot-read-the-unit-after-stopping-it
  (doseq [fault ["show-fails-after-stop" "show-empty-after-stop"]]
    (testing fault
      (let [{:keys [w]} (world-with)]
        (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
        (spit (str (fs/path w "m" "t-peirce" fault)) "")
        (is (= ["unknown" "r1" nil 1] (answer (world/deploy w ["engine-clear" "--machine" "t-peirce" "--run-id" "r1"]))))
        (is (nil? (unit-files w "t-peirce")) "it did clear the unit, so it may not say kept")))
    (testing (str fault " in collect")
      (let [{:keys [w]} (world-with)]
        (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
        (spit (str (fs/path w "m" "t-peirce" fault)) "")
        (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
          (is (= 1 exit))
          (is (= "cannot tell whether nixcfg-activate.service is still loaded on t-peirce" (line lines "collect"))))))))

(deftest collects-a-unit-it-cleared-before-the-reply-was-lost
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
    (spit (str (fs/path w "clear-t-peirce")) "lose")
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= "unknown" (:outcome (first (world/records w)))))
      (is (nil? (unit-files w "t-peirce"))))))

(defn- leave-direct-record!
  "Saves run `id`'s direct record as a deploy of `target` on `machine` that died after submitting its activation."
  [w id target machine]
  (let [dir (fs/path w "state" "nixcfg-deploy" "direct")]
    (fs/create-dirs dir)
    (spit (str (fs/path dir (str id ".json")))
          (json/generate-string (run-record {:id id :target target :machine machine :action "switch"
                                             :revision {:sha (world/git-rev w "main")} :reached "activate"})))))

(deftest collects-a-run-whose-activation-unit-is-gone
  (let [{:keys [w old new]} (world-with)]
    (fs/delete (fs/path w "m" "t-peirce" "run" "current-system"))
    (fs/create-sym-link (fs/path w "m" "t-peirce" "run" "current-system") new)
    (leave-direct-record! w "r1" "t-peirce" "t-peirce")
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)
          record (first (world/records w))]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= "unknown" (line lines "result")))
      (is (= {:id "r1" :outcome "unknown" :systems {:after {:current new :profile old}}}
             (select-keys record [:id :outcome :systems])))
      (is (some? (get-in record [:collected :at])))
      (testing "a repeat leaves it alone"
        (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
        (is (= [record] (world/records w)))))))

(deftest collects-a-guest-run-whose-activation-unit-is-gone
  (doseq [[label answers-as current] [["the guest answers as itself" "g" :sys-b] ["another guest answers" "h" nil]]]
    (testing label
      (let [{:keys [w runner-a runner-b] :as world} (guest-world)
            dir (fs/path w "state" "nixcfg-deploy" "direct")]
        (spit (str (fs/path w "m" "vm-g" "hostname")) (str answers-as "\n"))
        (fs/create-dirs dir)
        (spit (str (fs/path dir "r1.json"))
              (json/generate-string (run-record {:id "r1" :target "g" :machine "t-dewey" :kind "guest" :action "test"
                                                 :revision {:sha (world/git-rev w "main")} :reached "activate"})))
        (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-dewey"] :env as-agent)]
          (is (= 0 exit) (str/join "\n" lines))
          (is (= {:outcome "unknown" :systems {:after {:current (world current) :runner {:current runner-b :old runner-a}}}}
                 (select-keys (first (world/records w)) [:outcome :systems]))))))))

(defn- stops-guest-manager-unread!
  "Makes root linger in guest `g` with its manager active, and the guest's test switch stop that manager,
  after which the guest does not answer the next `misses` reads of its managers, and with `query-fails?`
  its `systemctl show` of them fails from then on."
  [w sys-b misses & [query-fails?]]
  (let [vm (fs/path w "m" "vm-g")]
    (fs/create-dirs (fs/path vm "linger"))
    (spit (str (fs/path vm "linger" "root")) "")
    (fs/create-dirs (fs/path vm "managers"))
    (spit (str (fs/path vm "managers" "user@0.service")) "ActiveState=active\nJob=\n")
    (world/system! w (str (fs/file-name sys-b))
                   :sh (str "printf 'ActiveState=inactive\\nJob=\\n' > $W/m/vm-g/managers/user@0.service\n"
                            "echo " misses " > $W/down-vm-g; echo linger > $W/down-vm-g-when\n"
                            (when query-fails? "touch $W/m/vm-g/managers-fail\n")))))

(deftest reads-a-guest-user-managers-again-until-they-answer
  (testing "a read that fails once is read again"
    (let [{:keys [w sys-b]} (guest-world)]
      (stops-guest-manager-unread! w sys-b 1)
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "stopped units: g/user@0.service" (line lines "error")))
        (is (= {:stoppedUnits ["g/user@0.service"] :incomplete []}
               (select-keys (:checks (first (world/records w))) [:stoppedUnits :incomplete]))))))
  (testing "managers that never answer leave the check incomplete"
    (let [{:keys [w sys-b]} (guest-world)]
      (stops-guest-manager-unread! w sys-b 1000)
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent :settle-ms 4000)
            verify (filter #(str/starts-with? % "verify ") lines)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (some #{"verify    user managers unknown: cannot read them on g"} verify) (str/join "\n" lines))
        (is (not-any? #(str/includes? % "no new failed") verify))
        (is (= ["guestUnits" "userManagers"] (get-in (first (world/records w)) [:checks :incomplete])) "the guest's units come from the same read"))))
  (testing "a manager query that fails is no reading, not a manager with no state"
    (let [{:keys [w sys-b]} (guest-world)]
      (stops-guest-manager-unread! w sys-b 0 true)
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent :settle-ms 4000)
            verify (filter #(str/starts-with? % "verify ") lines)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (some #{"verify    user managers unknown: cannot read them on g"} verify) (str/join "\n" lines))
        (is (not-any? #(str/includes? % "stopped") verify) "it claims nothing about stopped units")
        (is (= ["userManagers"] (get-in (first (world/records w)) [:checks :incomplete])))))))

(defn- guest-web-world
  "A [[guest-world]] whose guest runs `web.service` before the deploy."
  []
  (let [{:keys [w] :as world} (guest-world)]
    (spit (str (fs/path w "m" "vm-g" "units.json"))
          (world/units-json (assoc world/healthy "web.service" ["loaded" "active" "running"])))
    world))

(def ^:private web-dead (assoc world/healthy "web.service" ["loaded" "inactive" "dead"]))

(def ^:private stops-web ["stopping the following units: web.service"])

(defn- verify-lines [lines] (keep #(second (re-matches #"verify +(.*)" %)) lines))

(deftest checks-the-units-of-a-guest-it-switched
  (doseq [[label opts shown expected]
          [["a unit that fails in the guest"
            {:units (assoc world/healthy "web.service" ["loaded" "failed" "failed"])} {}
            {:newFailedUnits ["g/web.service"]}]
           ["a unit the guest's switch stopped and left stopped, that the guest still wants"
            {:lines stops-web :units web-dead} {"web.service" {"UnitFileState" "enabled"}}
            {:stoppedUnits ["g/web.service"]}]
           ["a unit the guest's switch stopped that is gone from the guest's unit list"
            {:lines stops-web :units world/healthy} {"web.service" {"UnitFileState" "enabled"}}
            {:stoppedUnits ["g/web.service"]}]
           ["a unit the guest's switch stopped, that an active unit still wants"
            {:lines stops-web :units (assoc web-dead "multi-user.target" ["loaded" "active" "active"])}
            {"web.service" {"UnitFileState" "static" "WantedBy" "multi-user.target"}}
            {:stoppedUnits ["g/web.service"]}]
           ["a unit file in the guest turned bad"
            {:units (assoc world/healthy "web.service" ["bad-setting" "active" "running"])} {}
            {:badLoadStates ["g/web.service"]}]]]
    (testing label
      (let [{:keys [w sys-b]} (guest-web-world)]
        (world/shown! w "vm-g" shown)
        (apply world/system! w (str (fs/file-name sys-b)) (mapcat identity opts))
        (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent)
              [k units] (first expected)
              checks (:checks (first (world/records w)))]
          (is (= 1 exit) (str/join "\n" lines))
          (is (str/includes? (str (line lines "error")) (first units)) (str/join "\n" lines))
          (is (= expected (select-keys checks [k])))
          (is (every? #(str/starts-with? % "g/") (mapcat checks [:newFailedUnits :stoppedUnits :badLoadStates]))
              "no finding names a unit of the VM host")))))
  (doseq [[label shown units sockets]
          [["a removed template instance" {"web.service" {"UnitFileState" "static"}} web-dead]
           ["a unit wanted only by a stopped unit" {"web.service" {"UnitFileState" "static" "WantedBy" "gone.service"}} web-dead]
           ["a unit an active socket starts again" {"web.service" {"UnitFileState" "enabled"}}
            (assoc web-dead "web.socket" ["loaded" "active" "listening"]) "[{\"unit\":\"web.socket\",\"activates\":\"web.service\"}]"]
           ["a oneshot that ran to success after the stop"
            {"web.service" {"UnitFileState" "enabled" "Type" "oneshot" "Result" "success"
                            "ExecMainExitTimestampMonotonic" "2000" "ActiveExitTimestampMonotonic" "1000"}}
            web-dead]
           ["a unit the guest's switch restarts" {} (assoc world/healthy "web.service" ["loaded" "active" "running"])]]]
    (testing (str label " is not a stopped unit")
      (let [{:keys [w sys-b]} (guest-web-world)]
        (world/shown! w "vm-g" shown)
        (when sockets (spit (str (fs/path w "m" "vm-g" "sockets.json")) sockets))
        (world/system! w (str (fs/file-name sys-b)) :lines stops-web :units units)
        (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent)]
          (is (= 0 exit) (str/join "\n" lines))
          (is (some #{"verify    no new failed, stopped or broken units"} lines) (str/join "\n" lines))
          (is (= {:newFailedUnits [] :stoppedUnits [] :badLoadStates [] :incomplete []}
                 (select-keys (:checks (first (world/records w))) [:newFailedUnits :stoppedUnits :badLoadStates :incomplete])))))))
  (testing "a oneshot stopped and not run again is a stopped unit"
    (let [{:keys [w sys-b]} (guest-web-world)]
      (world/shown! w "vm-g" {"web.service" {"UnitFileState" "enabled" "Type" "oneshot" "Result" "success"
                                             "ExecMainExitTimestampMonotonic" "1000" "ActiveExitTimestampMonotonic" "2000"}})
      (world/system! w (str (fs/file-name sys-b)) :lines stops-web :units web-dead)
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "stopped units: g/web.service" (line lines "error")) (str/join "\n" lines)))))
  (testing "a unit the guest's activation stops with no stop line is not judged, a known gap"
    (let [{:keys [w sys-b]} (guest-web-world)]
      (world/shown! w "vm-g" {"web.service" {"UnitFileState" "enabled"}})
      (world/system! w (str (fs/file-name sys-b)) :units web-dead)
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (some #{"verify    no new failed, stopped or broken units"} lines) (str/join "\n" lines))))))

(deftest leaves-a-guest-check-incomplete-when-a-read-fails
  (doseq [[label sh] [["a guest unit list it cannot read" "touch $W/m/vm-g/units-fail"]
                      ["an active guest's unit list that exits nonzero" "touch $W/m/vm-g/units-exit-1"]
                      ["an active guest's empty unit list" "echo '[]' > $W/m/vm-g/units.json"]]]
    (testing label
      (let [{:keys [w sys-b]} (guest-world)]
        (world/system! w (str (fs/file-name sys-b)) :sh sh)
        (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent :settle-ms 4000)
              verify (verify-lines lines)]
          (is (= 0 exit) (str/join "\n" lines))
          (is (some #{"guest units unknown: cannot read them on g"} verify) (str/join "\n" lines))
          (is (not-any? #(str/includes? % "no new failed") verify) (str/join "\n" lines))
          (is (= ["guestUnits"] (get-in (first (world/records w)) [:checks :incomplete])))))))
  (testing "a failure seen in a sample is kept when the last unit list cannot be read"
    (let [{:keys [w sys-b]} (guest-web-world)]
      (world/system! w (str (fs/file-name sys-b))
                     :samples [(assoc world/healthy "web.service" ["loaded" "activating" "start"] "bad.service" ["loaded" "failed" "failed"])]
                     :sh "echo 'touch $W/m/vm-g/units-fail' > $W/m/vm-g/units-hook")
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent :settle-ms 4000)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "new failed units: g/bad.service" (line lines "error")) (str/join "\n" lines))
        (is (some #{"guest units unknown: cannot read them on g"} (verify-lines lines)) (str/join "\n" lines))
        (is (= {:newFailedUnits ["g/bad.service"] :incomplete ["guestUnits"]}
               (select-keys (:checks (first (world/records w))) [:newFailedUnits :incomplete]))))))
  (testing "a state read of the stopped units that fails once is read again"
    (let [{:keys [w sys-b]} (guest-web-world)]
      (world/shown! w "vm-g" {"web.service" {"UnitFileState" "enabled"}})
      (spit (str (fs/path w "m" "vm-g" "shown-fails")) "1")
      (world/system! w (str (fs/file-name sys-b)) :lines stops-web :units web-dead)
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= {:stoppedUnits ["g/web.service"] :incomplete []}
               (select-keys (:checks (first (world/records w))) [:stoppedUnits :incomplete]))))))
  (testing "a state read of the stopped units that never answers leaves them unknown and keeps the other findings"
    (let [{:keys [w sys-b]} (guest-web-world)]
      (world/shown! w "vm-g" {"web.service" {"UnitFileState" "enabled"}})
      (spit (str (fs/path w "m" "vm-g" "shown-fails")) "1000")
      (world/system! w (str (fs/file-name sys-b)) :lines stops-web
                     :units (assoc web-dead "bad.service" ["loaded" "failed" "failed"]))
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent :settle-ms 4000)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "new failed units: g/bad.service" (line lines "error")) (str/join "\n" lines))
        (is (some #{"stopped units unknown: cannot read their state in g"} (verify-lines lines)) (str/join "\n" lines))
        (is (= {:newFailedUnits ["g/bad.service"] :stoppedUnits [] :incomplete ["guestStoppedUnits"]}
               (select-keys (:checks (first (world/records w))) [:newFailedUnits :stoppedUnits :incomplete])))))))

(defn- on-boot!
  "Makes guest `g`'s next boot list `samples` of units, one per read, then `units`, and report
  `states` of `systemctl is-system-running`, one per read, then `running`."
  [w & {:keys [samples units states]}]
  (let [vm (fs/path w "m" "vm-g")]
    (doseq [[i sample] (map-indexed vector samples)]
      (spit (str (fs/path w (str "boot-units." i ".json"))) (world/units-json sample)))
    (when units (spit (str (fs/path w "boot-units.json")) (world/units-json units)))
    (spit (str (fs/path vm "on-boot"))
          (str (str/join (for [i (range (count samples))] (str "cp $W/boot-units." i ".json $W/m/vm-g/units." i ".json\n")))
               (when units "cp $W/boot-units.json $W/m/vm-g/units.json\n")
               "printf '" (str/join (map #(str % "\\n") states)) "' > $W/m/vm-g/system-states\n"))))

(deftest judges-a-new-guest-boot-on-its-own
  (testing "a unit failed in both boots fails the new boot"
    (let [{:keys [w]} (guest-world)]
      (spit (str (fs/path w "m" "vm-g" "units.json"))
            (world/units-json (assoc world/healthy "old.service" ["loaded" "failed" "failed"])))
      (let [{:keys [exit lines]} (world/deploy w (into ["rollback" "g"] direct) :env as-agent)]
        (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts"))))))
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "new failed units: g/old.service" (line lines "error")) (str/join "\n" lines)))))
  (testing "a boot unit that fails late is judged once the boot has finished starting"
    (let [{:keys [w]} (guest-world)]
      (on-boot! w :samples [(assoc world/healthy "web-init.service" ["loaded" "activating" "start"])]
                :units (assoc world/healthy "web-init.service" ["loaded" "failed" "failed"])
                :states ["starting"])
      (let [{:keys [exit lines]} (world/deploy w (into ["rollback" "g"] direct) :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "new failed units: g/web-init.service" (line lines "error")) (str/join "\n" lines)))))
  (testing "a boot still starting at the bound leaves the guest units unknown, never clean"
    (let [{:keys [w]} (guest-world)]
      (on-boot! w :states (repeat 1000 "starting"))
      (let [{:keys [exit lines]} (world/deploy w (into ["rollback" "g"] direct) :env as-agent :boot-ms 4000)
            verify (verify-lines lines)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (some #{"guest units unknown: g is still starting"} verify) (str/join "\n" lines))
        (is (not-any? #(str/includes? % "no new failed") verify) (str/join "\n" lines))
        (is (= ["guestUnits"] (get-in (first (world/records w)) [:checks :incomplete]))))))
  (doseq [[label state] [["an unknown" "unknown"] ["an empty" ""]]]
    (testing (str "a new boot with " label " state at the bound is not ready, and keeps its findings")
      (let [{:keys [w]} (guest-world)]
        (on-boot! w :units (assoc world/healthy "bad.service" ["loaded" "failed" "failed"]) :states (repeat 1000 state))
        (let [{:keys [exit lines]} (world/deploy w (into ["rollback" "g"] direct) :env as-agent :boot-ms 4000)
              verify (verify-lines lines)]
          (is (= 1 exit) (str/join "\n" lines))
          (is (= "new failed units: g/bad.service" (line lines "error")) (str/join "\n" lines))
          (is (some #{"guest units unknown: cannot tell whether g has finished starting"} verify) (str/join "\n" lines))
          (is (= ["guestUnits"] (get-in (first (world/records w)) [:checks :incomplete])))))))
  (testing "a running guest whose boot before cannot be read is not ready, and keeps its findings"
    (let [{:keys [w sys-b]} (guest-world)]
      (fs/delete (fs/path w "m" "vm-g" "boot_id"))
      (world/system! w (str (fs/file-name sys-b)) :units (assoc world/healthy "bad.service" ["loaded" "failed" "failed"])
                     :sh "echo boot-vm-g > $W/m/vm-g/boot_id")
      (let [{:keys [exit lines]} (world/deploy w (into ["test" "g"] direct) :env as-agent :boot-ms 4000)
            verify (verify-lines lines)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "new failed units: g/bad.service" (line lines "error")) (str/join "\n" lines))
        (is (some #{"guest units unknown: cannot tell which boot g runs"} verify) (str/join "\n" lines))
        (is (= ["guestUnits"] (get-in (first (world/records w)) [:checks :incomplete])))))))

(deftest infers-no-failure-before-activation-when-it-recovers-a-run
  (let [{:keys [w new]} (world-with)
        dir   (fs/path w "state" "nixcfg-deploy" "direct")
        leave (fn [id fields]
                (fs/create-dirs dir)
                (spit (str (fs/path dir (str id ".json")))
                      (json/generate-string (run-record (merge {:id id :target "t-peirce" :machine "t-peirce" :action "switch"
                                                                :revision {:sha (world/git-rev w "main")}}
                                                               fields)))))]
    (testing "a run whose saved progress never reached activation, with no unit and nothing of it on the machine"
      (leave "r1" {})
      (let [result (world/deploy w ["collect" "t-peirce" "--record-only" "--run-id" "r1" "--target" "t-peirce"
                                    "--revision" (world/git-rev w "main")]
                                 :env as-agent)
            [disposition _ record] (answer result)
            line (json/parse-string (last (:lines result)) true)]
        (is (= ["no-unit" false new] [disposition (:persisted line) (:targetSystem line)]))
        (is (not (contains? record :outcome)) "collect --record-only gives the evidence, not a verdict"))
      (is (= "fenced" (first (answer (world/deploy w ["engine-fence" "--machine" "t-peirce" "--run-id" "r1"])))))
      (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
      (is (= "unknown" (:outcome (first (world/records w)))) "--direct collect"))
    (testing "a run that saved a failure before activation, whose unit is there after all"
      (leave "r2" {:outcome "failed-before-activation" :finishedAt "2026-12-02T00:00:00Z"})
      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r2" :path "direct") :done 0)
      (is (= ["unknown" "unknown"] ((juxt first #(:outcome (nth % 2))) (observe w "r2"))))
      (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)
      (is (= "unknown" (:outcome (second (world/records w))))))))

(deftest ignores-an-invalid-direct-record-and-leaves-it
  (let [main   #(world/git-rev % "main")
        seed   (fn [w] (run-record {:id "r1" :target "t-peirce" :machine "t-peirce" :action "switch" :revision {:sha (main w)}
                                    :reached "done" :outcome "succeeded" :finishedAt "2026-12-02T00:00:00Z"}))
        file   #(fs/path % "state" "nixcfg-deploy" "direct" "r1.json")
        leave! (fn [w text] (fs/create-dirs (fs/parent (file w))) (spit (str (file w)) text))]
    (doseq [[label text invalid?] [["not JSON" (constantly "{\"id\": \"r1\",") true]
                                   ["not an object" (constantly "[\"r1\"]") true]
                                   ["another run's id" #(json/generate-string (assoc (seed %) :id "r9")) true]
                                   ["no machine" #(json/generate-string (dissoc (seed %) :machine)) true]
                                   ["no id" #(json/generate-string (dissoc (seed %) :id)) true]
                                   ["not a whole run record" #(json/generate-string (select-keys (seed %) [:id :target :machine :action :outcome])) true]
                                   ["a run record with a target that is not text" #(json/generate-string (assoc (seed %) :target 7)) true]
                                   ["another deploy of the run" #(json/generate-string (assoc (seed %) :target "t-dewey")) false]]]
      (testing label
        (testing "with the run's unit loaded, collect --record-only takes the run from the unit"
          (let [{:keys [w]} (world-with)
                text (text w)]
            (leave! w text)
            (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1" :path "direct") :done 0)
            (is (= ["unknown" "r1" "unknown" "t-peirce"] ((juxt first second #(:outcome (nth % 2)) #(:target (nth % 2))) (observe w "r1"))))
            (is (= text (slurp (str (file w)))) "the file stays for a person to look at")))
        (when invalid?
          (testing "--direct collect collects the other runs and leaves the file"
            (let [{:keys [w]} (world-with)
                  text (text w)]
              (leave! w text)
              (leave-direct-record! w "r2" "t-peirce" "t-peirce")
              (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
                (is (= 0 exit) (str/join "\n" lines))
                (is (some #(str/starts-with? % "warning   ignoring direct record ") lines) (str/join "\n" lines)))
              (is (= text (slurp (str (file w)))))
              (is (= "unknown" (:outcome (json/parse-string (slurp (str (fs/parent (file w)) "/r2.json")) true)))))))))))

(deftest takes-the-verdict-from-the-unit-over-a-seed-it-cannot-trust
  (let [file      #(fs/path % "state" "nixcfg-deploy" "direct" "r1.json")
        finished  "2026-12-02T00:00:00Z"
        succeeded {:name "nixcfg-activate.service" :invocationId "inv-old" :result "success" :exitStatus 0}
        failed    {:name "nixcfg-activate.service" :invocationId "inv-old" :result "exit-code" :exitStatus 1}
        leave!    (fn [w fields]
                    (let [text (json/generate-string (run-record (merge {:id "r1" :target "t-peirce" :machine "t-peirce" :action "switch"
                                                                         :revision {:sha (world/git-rev w "main")} :reached "done"}
                                                                        fields)))]
                      (fs/create-dirs (fs/parent (file w)))
                      (spit (str (file w)) text)
                      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1" :path "direct") :done 1)
                      text))]
    (doseq [[label fields invalid?] [["a verdict with no finish time" {:outcome "succeeded" :unit succeeded} true]
                                     ["an unfinished record with a verdict" {:outcome "failed" :reached "activate"} true]
                                     ["a finish time of the wrong type" {:outcome "succeeded" :finishedAt 7} true]
                                     ["no known actor" {:outcome "succeeded" :finishedAt finished :by {:actor "robot" :label "x"}} true]
                                     ["changes that are not a list" {:outcome "succeeded" :finishedAt finished :changes "hello"} true]
                                     ["a valid record the unit contradicts" {:outcome "succeeded" :finishedAt finished :unit succeeded} false]]]
      (testing label
        (testing "collect --record-only answers the unit's verdict and leaves the file"
          (let [{:keys [w]} (world-with)
                text (leave! w fields)
                [disposition run-id record] (observe w "r1")]
            (is (= ["failed" "r1" "failed" failed] [disposition run-id (:outcome record) (:unit record)]))
            (is (string? (:finishedAt record)))
            (is (= text (slurp (str (file w)))))))
        (testing "--direct collect saves the unit's verdict before it clears the unit"
          (let [{:keys [w]} (world-with)
                text (leave! w fields)
                {:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)
                saved (json/parse-string (slurp (str (file w))) true)]
            (is (= 0 exit) (str/join "\n" lines))
            (is (= ["failed" failed] [(:outcome saved) (:unit saved)]))
            (is (string? (:finishedAt saved)))
            (is (nil? (unit-files w "t-peirce")))
            (if invalid?
              (is (= text (slurp (str (file w) ".invalid"))) "the invalid record stays for a person to look at")
              (is (not (fs/exists? (str (file w) ".invalid")))))))))
    (testing "a valid record the unit agrees with keeps its verdict"
      (doseq [[outcome status unit] [["succeeded" 0 succeeded] ["failed" 1 failed] ["failed" 0 succeeded]]]
        (let [{:keys [w]} (world-with)
              _    (leave! w {:outcome outcome :finishedAt finished :unit unit})
              _    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1" :path "direct") :done status)
              text (slurp (str (file w)))]
          (is (= [outcome finished] ((juxt first #(:finishedAt (nth % 2))) (observe w "r1"))))
          (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
          (is (= text (slurp (str (file w))))))))))

(deftest takes-a-seed-verdict-only-for-the-invocation-and-result-it-recorded
  (let [file     #(fs/path % "state" "nixcfg-deploy" "direct" "r1.json")
        finished "2026-12-02T00:00:00Z"
        unit     (fn [inv status] {:name "nixcfg-activate.service" :invocationId inv
                                   :result (if (zero? status) "success" "exit-code") :exitStatus status})
        checks   {:newFailedUnits ["web.service"] :stoppedUnits [] :badLoadStates [] :rebootPending false :incomplete []}
        leave!   (fn [w status fields]
                   (fs/create-dirs (fs/parent (file w)))
                   (spit (str (file w))
                         (json/generate-string (run-record (merge {:id "r1" :target "t-peirce" :machine "t-peirce" :action "switch"
                                                                   :revision {:sha (world/git-rev w "main")}
                                                                   :finishedAt finished}
                                                                  fields))))
                   (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1" :path "direct") :done status))
        evidence (juxt :outcome :unit :reached :checks :changes)]
    (testing "a seed whose unit is not the unit observed now gives way to the unit, with none of its own evidence"
      (doseq [[label status fields outcome]
              [["an activation failure of another invocation, which then succeeded"
                0 {:outcome "failed" :reached "activate" :unit (unit "inv-1" 1)} "unknown"]
               ["an activation failure recorded against this invocation's success"
                0 {:outcome "failed" :reached "activate" :unit (unit "inv-old" 1)} "unknown"]
               ["a failure of checks of another invocation"
                0 {:outcome "failed" :reached "done" :checks checks :changes ["hello: 1.0 → 1.1"] :unit (unit "inv-1" 0)} "unknown"]
               ["a failure with no unit recorded"
                0 {:outcome "failed" :reached "verify" :checks checks :unit nil} "unknown"]
               ["a success of this invocation that then failed"
                1 {:outcome "succeeded" :reached "done" :checks (assoc checks :newFailedUnits []) :changes ["hello: 1.0 → 1.1"]
                   :unit (unit "inv-old" 0)} "failed"]]]
        (testing label
          (let [want [outcome (unit "inv-old" status) "activate" nil []]]
            (testing "collect --record-only"
              (let [{:keys [w]} (world-with)
                    _ (leave! w status fields)
                    [disposition _ record] (observe w "r1")]
                (is (= [outcome want] [disposition (evidence record)]))
                (is (not= finished (:finishedAt record)))))
            (testing "--direct collect saves the unit's verdict before it clears the unit"
              (let [{:keys [w]} (world-with)
                    _ (leave! w status fields)
                    {:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)
                    saved (json/parse-string (slurp (str (file w))) true)]
                (is (= 0 exit) (str/join "\n" lines))
                (is (= want (evidence saved)))
                (is (not= finished (:finishedAt saved)))
                (is (nil? (unit-files w "t-peirce")))))))))
    (testing "a failure of checks recorded against this invocation's success stands"
      (let [{:keys [w]} (world-with)
            _    (leave! w 0 {:outcome "failed" :reached "done" :checks checks :unit (unit "inv-old" 0)})
            text (slurp (str (file w)))]
        (is (= ["failed" ["failed" (unit "inv-old" 0) "done" checks []]]
               ((juxt first #(evidence (nth % 2))) (observe w "r1"))))
        (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
        (is (= text (slurp (str (file w)))))
        (is (nil? (unit-files w "t-peirce")))))))

(deftest trusts-no-seed-for-a-unit-without-an-invocation-id
  (let [file   #(fs/path % "state" "nixcfg-deploy" "direct" "r1.json")
        leave! (fn [w inv fields]
                 (fs/create-dirs (fs/parent (file w)))
                 (spit (str (file w))
                       (json/generate-string (run-record (merge {:id "r1" :target "t-peirce" :machine "t-peirce" :action "switch"
                                                                 :revision {:sha (world/git-rev w "main")}}
                                                                fields))))
                 (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1" :path "direct") :done 0)
                 (let [f (fs/path w "m" "t-peirce" "unit" "inv")]
                   (if inv (spit (str f) inv) (fs/delete f))))
        unit   (fn [inv] {:name "nixcfg-activate.service" :invocationId inv :result "success" :exitStatus 0})]
    (doseq [[label inv recorded] [["no InvocationID property" nil nil] ["an empty InvocationID" "" ""]]]
      (testing label
        (testing "a finished seed that recorded the same missing id keeps no verdict"
          (let [{:keys [w]} (world-with)
                _ (leave! w inv {:outcome "succeeded" :finishedAt "2026-12-02T00:00:00Z" :reached "done" :unit (unit recorded)})
                [disposition _ record] (observe w "r1")]
            (is (= ["unknown" "activate"] [disposition (:reached record)]))))
        (testing "an unfinished seed is collected without an error"
          (doseq [seed-unit [nil (unit recorded)]]
            (let [{:keys [w]} (world-with)
                  _ (leave! w inv {:reached "activate" :unit seed-unit})
                  {:keys [lines] :as result} (world/deploy w ["collect" "t-peirce" "--record-only" "--run-id" "r1"] :env as-agent)
                  [disposition _ record] (answer result)]
              (is (not-any? #(str/starts-with? % "{\"label\":\"error\"") lines) (str/join "\n" lines))
              (is (= ["unknown" "r1"] [disposition (:id record)])))
            (let [{:keys [w]} (world-with)
                  _ (leave! w inv {:reached "activate" :unit seed-unit})
                  {:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
              (is (= 0 exit) (str/join "\n" lines))
              (is (= "unknown" (:outcome (json/parse-string (slurp (str (file w))) true)))))))))))

(deftest normalises-the-deployer-label-the-same-way-when-written-and-read
  (testing "a deployer label that is blank once trimmed is refused before anything is built or run"
    (let [{:keys [w]} (world-with)
          {:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env {"DEPLOY_BY" " \t"})]
      (is (= {:exit 1 :lines ["refused   DEPLOY_BY is blank; set it to who is deploying"]} {:exit exit :lines lines}))
      (is (empty? (world/log-lines w)))
      (is (empty? (world/records w)))))
  (testing "a deployer label is recorded trimmed, and collect keeps the record it wrote"
    (let [{:keys [w]} (world-with)
          stop-fails (fs/path w "m" "t-peirce" "stop-fails")]
      (spit (str stop-fails) "")
      (is (= 0 (:exit (world/deploy w (into ["switch" "t-peirce"] direct) :env {"DEPLOY_BY" "  casey "}))))
      (fs/delete stop-fails)
      (let [[written] (world/records w)]
        (is (= {:actor "casey" :label "casey"} (:by written)))
        (is (= ["succeeded" written] ((juxt first #(nth % 2)) (observe w (:id written)))))
        (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
        (is (= [written] (world/records w))))))
  (testing "the engine records the label the Swamp method gives it trimmed, and refuses a blank one"
    (let [{:keys [w]} (world-with)
          engine #(world/deploy w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "test"
                                   "--run-id" "r1" "--by" % "--actor" "land-queue" "--revision" "{\"sha\":\"abc\"}"])]
      (is (= "failed" (first (answer (engine " ")))))
      (is (empty? (world/log-lines w)))
      (is (= ["succeeded" {:actor "land-queue" :label "land-queue run-7"}]
             ((juxt first #(:by (nth % 2))) (answer (engine " land-queue run-7 ")))))))
  (testing "a record written before with a label of blanks is read through the same normalisation"
    (let [{:keys [w]} (world-with)
          seed (run-record {:id "r1" :target "t-peirce" :machine "t-peirce" :action "switch"
                            :revision {:sha (world/git-rev w "main")} :by {:actor "agent" :label " "}
                            :reached "done" :outcome "succeeded" :finishedAt "2026-12-02T00:00:00Z"
                            :unit {:name "nixcfg-activate.service" :invocationId "inv-old" :result "success" :exitStatus 0}})
          dir  (fs/path w "state" "nixcfg-deploy" "direct")]
      (fs/create-dirs dir)
      (spit (str (fs/path dir "r1.json")) (json/generate-string seed))
      (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1" :by " " :path "direct") :done 0)
      (let [[disposition _ record] (observe w "r1")]
        (is (= ["succeeded" seed] [disposition record])))
      (is (= 0 (:exit (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent))))
      (is (= [seed] (world/records w)) "collect keeps the record as it is"))
    (testing "and so is the label of a unit with no record"
      (let [{:keys [w]} (world-with)]
        (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1" :by "  land-queue x ") :done 0)
        (is (= {:actor "land-queue" :label "  land-queue x "} (:by (nth (observe w "r1") 2))))))))

(deftest stops-collect-when-the-invalid-record-backup-name-is-taken
  (doseq [[label take!] [["by a file" #(spit (str %) "earlier")]
                         ["by a directory" #(fs/create-dirs %)]
                         ["by a symlink to a directory" #(fs/create-sym-link % (fs/create-dirs (fs/path (fs/parent %) "elsewhere")))]
                         ["by a dangling symlink" #(fs/create-sym-link % (fs/path (fs/parent %) "missing"))]]]
    (testing label
      (let [{:keys [w]} (world-with)
            dir    (fs/create-dirs (fs/path w "state" "nixcfg-deploy" "direct"))
            file   (fs/path dir "r1.json")
            backup (fs/path dir "r1.json.invalid")
            desc   (activation w "switch" "t-peirce" "r1" :path "direct")]
        (spit (str file) "{\"id\": \"r1\",")
        (take! backup)
        (world/unit! w "t-peirce" desc :done 0)
        (let [listing #(sort (map str (fs/list-dir dir)))
              before  (listing)
              {:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
          (is (= 1 exit) (str/join "\n" lines))
          (is (= (str "cannot keep the invalid record of run r1: " backup " exists; move it away, then collect again")
                 (line lines "error"))
              (str/join "\n" lines))
          (is (= "{\"id\": \"r1\"," (slurp (str file))))
          (is (= before (listing)))
          (is (or (not (fs/directory? backup {:nofollow-links true})) (empty? (fs/list-dir backup))))
          (is (= [desc "done"] (unit-files w "t-peirce"))))))))

(deftest collects-for-swamp-through-the-route-and-policy-the-run-recorded
  (let [{:keys [w]} (world-with)]
    (world/unit! w "t-peirce" (activation w "switch" "t-peirce" "r1") :done 0)
    (world/targets! w [])
    (testing "a machine main no longer names, reached through the run's SSH alias"
      (is (= ["unknown" "r1" 1] (map (vec (observe w "r1" "--ssh" "t-peirce-lan")) [0 1 3])))
      (is (some #(str/starts-with? % "ssh t-peirce-lan ") (world/log-lines w))))
    (testing "the run's Casey policy, unattended"
      (spit (str (fs/path w "log")) "")
      (is (= ["needs-casey" "r1" nil 2] (observe w "r1" "--ssh" "t-peirce-lan" "--approval" "casey")))
      (is (empty? (world/log-lines w))))))

(deftest collects-nothing-for-casey-unattended
  (let [{:keys [w]} (world-with :target {:approval "casey"})
        desc (activation w "switch" "t-peirce" "r1")]
    (world/unit! w "t-peirce" desc :done 0)
    (leave-direct-record! w "r1" "t-peirce" "t-peirce")
    (let [before (world/records w)
          {:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env {"DEPLOY_BY" "casey"})]
      (is (= 2 exit))
      (is (= "t-peirce needs Casey" (line lines "refused")))
      (is (= before (world/records w)))
      (is (= [desc "done"] (unit-files w "t-peirce")))
      (is (not-any? #(str/starts-with? % "ssh ") (world/log-lines w))))))

(defn- evidence
  "Runs `collect t-peirce --record-only` (or on `machine`) for run r1 of `target` at main, and returns the
  disposition with its `persisted` and `targetSystem`."
  [w target & {:keys [machine args] :or {machine "t-peirce"}}]
  (let [{:keys [lines] :as result} (world/deploy w (concat ["collect" machine "--record-only" "--run-id" "r1"]
                                                           (or args ["--target" target "--revision" (world/git-rev w "main")]))
                                                 :env as-agent)
        line (json/parse-string (last lines) true)]
    (answer result)
    (select-keys line [:disposition :persisted :targetSystem])))

(deftest tells-whether-the-machine-has-the-run-target-system
  (testing "a host"
    (let [{:keys [w old new]} (world-with)
          link! (fn [path to] (fs/delete (fs/path w "m" "t-peirce" path)) (fs/create-sym-link (fs/path w "m" "t-peirce" path) to))]
      (is (= {:disposition "no-unit" :persisted false :targetSystem new} (evidence w "t-peirce")) "it runs and boots what it ran")
      (link! "profiles/system" new)
      (is (= {:disposition "no-unit" :persisted true :targetSystem new} (evidence w "t-peirce")) "its boot profile is the target")
      (link! "profiles/system" old)
      (link! "run/current-system" new)
      (is (= {:disposition "no-unit" :persisted true :targetSystem new} (evidence w "t-peirce")) "it runs the target")
      (testing "without the run's target and revision, or a target it cannot find there, nothing is known"
        (is (= {:disposition "no-unit" :persisted nil :targetSystem nil} (evidence w "t-peirce" :args [])))
        (is (= {:disposition "no-unit" :persisted nil :targetSystem nil} (evidence w "nowhere"))))))
  (testing "an activation the machine accepted before a reboot lost its unit and the method"
    (let [{:keys [w old new]} (world-with)]
      (world/deploy w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "boot"
                       "--run-id" "r1" "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"])
      (world/reboot! w "t-peirce")
      (is (nil? (unit-files w "t-peirce")))
      (is (= [new new] (map #(str (fs/read-link (fs/path w "m" "t-peirce" %))) ["run/current-system" "run/booted-system"]))
          "the reboot booted the boot profile the run set")
      (is (= {:disposition "no-unit" :persisted true :targetSystem new} (evidence w "t-peirce")))))
  (testing "a guest"
    (doseq [[label change persisted]
            [["nothing shows the change" (fn [_]) false]
             ["its runner links the target system" (fn [{:keys [state sys-c]}] (fs/delete (fs/path state "toplevel")) (fs/create-sym-link (fs/path state "toplevel") sys-c)) true]
             ["its current runner boots the target system" (fn [{:keys [state runner-c]}] (fs/delete (fs/path state "current")) (fs/create-sym-link (fs/path state "current") runner-c)) true]
             ["the guest runs the target system" (fn [{:keys [w sys-c]}] (fs/delete (fs/path w "m" "vm-g" "run" "current-system")) (fs/create-sym-link (fs/path w "m" "vm-g" "run" "current-system") sys-c)) true]
             ["a rollback is pinned" (fn [{:keys [state]}] (spit (str (fs/path state "rollback-pin")) "a b\n")) true]
             ["the running guest answers as another" (fn [{:keys [w]}] (spit (str (fs/path w "m" "vm-g" "hostname")) "h\n")) nil]]]
      (testing label
        (let [{:keys [w] :as world} (guest-world)
              sys-c    (world/system! w "guest-c")
              runner-c (str (fs/path w "runner-c"))]
          (fs/create-dirs (fs/path runner-c "bin"))
          (spit (str (fs/path runner-c "bin" "microvm-run")) (str "exec qemu -append 'init=" sys-c "/init'\n"))
          (world/targets! w (map #(cond-> % (= "g" (:name %)) (assoc :system {:out sys-c :drv (str sys-c ".drv")})) (saved-targets w)))
          (change (assoc world :sys-c sys-c :runner-c runner-c))
          (is (= {:disposition "no-unit" :persisted persisted :targetSystem sys-c} (evidence w "g" :machine "t-dewey"))))))))

(defn- swamp-world
  "A [[world-with]] whose machine t-peirce has a deploy definition in the fake Swamp."
  [& opts]
  (let [world (apply world-with opts)]
    (world/definitions! (:w world) "t-peirce")
    world))

(defn- method-calls [w] (filter #(re-find #"^swamp behavior run " %) (world/log-lines w)))

(defn- built? [w] (some #(str/starts-with? % "nix build") (world/log-lines w)))

(def ^:private slow-copy
  "A `copy-events` script: a copy of one path that has sent 1 MiB of 2, then waits 2.5 s."
  (str "echo '@nix {\"action\":\"start\",\"id\":1,\"level\":0,\"parent\":0,\"text\":\"copying 1 paths\",\"type\":103,\"fields\":[]}'\n"
       "echo '@nix {\"action\":\"start\",\"id\":2,\"level\":3,\"parent\":0,\"text\":\"copying path\",\"type\":100,\"fields\":[\"/nix/store/x\",\"local\",\"ssh://x\"]}'\n"
       "echo '@nix {\"action\":\"result\",\"id\":1,\"type\":105,\"fields\":[0,1,1,0]}'\n"
       "echo '@nix {\"action\":\"result\",\"id\":2,\"type\":105,\"fields\":[1048576,2097152,0,0]}'\n"
       "sleep 2.5\n"
       "echo '@nix {\"action\":\"result\",\"id\":2,\"type\":105,\"fields\":[2097152,2097152,0,0]}'\n"
       "echo '@nix {\"action\":\"stop\",\"id\":2}'\n"))

(def ^:private progress-line #"copying +\d+ s, 0/1 paths, 1\.0 MiB")

(def ^:private at-a-terminal (assoc as-agent "TERM" "xterm" "NO_COLOR" "1"))

(deftest shows-copy-progress-only-to-a-person-at-a-terminal
  (testing "plain, a slow copy says only how long it took"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "copy-events")) slow-copy)
      (let [{:keys [exit out lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
        (is (= 0 exit) out)
        (is (re-matches #"\d+\.\d s" (line lines "copy")))
        (is (not (str/includes? out "copying"))))))
  (testing "an engine command says its progress, for Swamp to pass on"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "copy-events")) slow-copy)
      (let [{:keys [out]} (world/deploy w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json"))
                                           "--action" "switch" "--run-id" "r1" "--by" "t3 thread-2"
                                           "--revision" "{\"sha\":\"abc\"}"])
            events (keep #(try (json/parse-string % true) (catch Exception _ nil)) (str/split-lines out))]
        (is (some #(and (= "copying" (:label %)) (re-matches #"\d+ s, 0/1 paths, 1\.0 MiB" (:text %))) events)))))
  (testing "at a terminal, one line shows the progress and is cleared once the copy ends"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "copy-events")) slow-copy)
      (let [{:keys [exit out]} (world/deploy w (into ["switch" "t-peirce"] direct) :env at-a-terminal :tty? true)]
        (is (= 0 exit) out)
        (is (re-find progress-line out))
        (is (re-find #"\r +\r  ✓ copied in \d+\.\d s" out))
        (is (not (re-find #"\u001b" out)) "NO_COLOR keeps it plain"))))
  (testing "on a dumb terminal no progress shows"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "copy-events")) slow-copy)
      (let [{:keys [exit out]} (world/deploy w (into ["switch" "t-peirce"] direct) :env (assoc as-agent "TERM" "dumb") :tty? true)]
        (is (= 0 exit) out)
        (is (not (str/includes? out "copying")))
        (is (not (str/includes? out "\r  ok copied"))))))
  (testing "through Swamp, the progress shows at a terminal and nowhere else"
    (let [{:keys [w]} (swamp-world)]
      (spit (str (fs/path w "copy-events")) slow-copy)
      (let [{:keys [exit out]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
        (is (= 0 exit) out)
        (is (not (str/includes? out "copying"))))
      (let [{:keys [exit out]} (world/deploy w ["switch" "t-peirce"] :env at-a-terminal :tty? true)]
        (is (= 0 exit) out)
        (is (re-find progress-line out))))))

(deftest says-why-a-copy-failed
  (doseq [[label events said] [["Nix's own error" (str "echo 'warning: slow' >&2\n"
                                                       "echo '@nix {\"action\":\"msg\",\"level\":0,\"msg\":\"\\u001b[31;1merror:\\u001b[0m cannot add path /nix/store/x\"}'\n"
                                                       "exit 1\n")
                                "error: cannot add path /nix/store/x"]
                               ["a line that is not Nix's JSON" "echo 'ssh: connect to host x port 22: Connection refused'\nexit 1\n"
                                "ssh: connect to host x port 22: Connection refused"]]]
    (testing label
      (let [{:keys [w]} (world-with)]
        (spit (str (fs/path w "copy-events")) events)
        (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
          (is (= 1 exit))
          (is (= (str "copy to t-peirce failed: " said) (line lines "error"))))))))

(defn- in-flight
  "Returns the `inflight` run of a deploy of t-peirce by an agent."
  [id]
  {:id id :target "t-peirce" :machine "t-peirce" :action "switch"
   :revision {:sha "abc" :short "abcdef12" :date "2026-12-02" :subject "t-peirce: raise memory"}
   :by {:actor "agent" :label "t3 thread-9"} :startedAt "2026-12-02T14:15:03Z" :reached "activate"})

(defn- relink!
  "Makes machine `m` run and boot `system`."
  [w m system]
  (doseq [link ["run/current-system" "profiles/system"]]
    (fs/delete (fs/path w "m" m link))
    (fs/create-sym-link (fs/path w "m" m link) system)))

(defn- systems-of [w m]
  (mapv #(str (fs/read-link (fs/path w "m" m %))) ["run/current-system" "profiles/system"]))

(defn- wait-for [pred]
  (let [deadline (+ (System/currentTimeMillis) 30000)]
    (while (and (not (pred)) (< (System/currentTimeMillis) deadline)) (Thread/sleep 100))
    (pred)))

(deftest deploys-a-host-through-its-machine-definition
  (let [{:keys [w new]} (swamp-world)
        {:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)
        [run] (world/swamp-runs w "t-peirce")]
    (is (= 0 exit) (str/join "\n" lines))
    (is (labelled? lines) (str/join "\n" lines))
    (is (= ["revision" "connect" "build" "target" "lock"] (take 5 (map #(first (str/split % #" ")) lines))))
    (is (= "t-peirce (host)" (line lines "target")))
    (is (= "deploy-t-peirce taken" (line lines "lock")))
    (is (some #(re-matches #"result +succeeded in .*" %) lines))
    (is (= {:action "switch" :path "swamp" :outcome "succeeded" :by {:actor "agent" :label "t3 thread-1"} :approval nil}
           (select-keys run [:action :path :outcome :by :approval])))
    (is (= [new new] (systems-of w "t-peirce")))
    (is (= [] (world/records w)) "a deploy through Swamp leaves no direct record")
    (is (nil? (world/swamp-get w "t-peirce" "inflight.json")))
    (testing "Swamp runs in the worktree that has main, waits 1 s for the lock, and runs this program as the engine"
      (let [[call] (method-calls w)]
        (is (str/starts-with? call "swamp behavior run deploy-t-peirce deploy --no-color --literal-inputs --input-file "))
        (is (str/includes? call (str " cwd=" w "/repo repo=" w "/repo ")))
        (is (str/ends-with? call " lock-timeout=1000")))
      (is (some #{(str "swamp-engine " (System/getenv "DEPLOY"))} (world/log-lines w))))))

(deftest runs-a-deploy-in-a-systemd-scope-of-its-own
  (testing "with a user manager, the connection a deploy opens and its Swamp run are each in a scope of their own"
    (let [{:keys [w]} (swamp-world)]
      (dotimes [_ 2]
        (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
          (is (= 0 exit) (str/join "\n" lines))
          (is (nil? (line lines "warning")) (str/join "\n" lines))))
      (is (= ["timeout" "bash" "timeout" "bash"] (world/scopes w)) "the connection, its prompt bounded, then Swamp")
      (is (= ["succeeded" "succeeded"] (map :outcome (world/swamp-runs w "t-peirce"))))))
  (doseq [[manager file] [["does not answer" "no-manager"] ["hangs" "manager-hangs"]]]
    (testing (str "when the user manager " manager ", even with a user bus left behind, the deploy says what that risks once and runs as before")
      (let [{:keys [w]} (swamp-world)
            bus (str (fs/path w "runtime" "bus"))
            _ (fs/create-dirs (fs/parent bus))
            _ (doseq [f [bus (str (fs/path w file))]] (spit f ""))
            {:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env (assoc as-agent "DBUS_SESSION_BUS_ADDRESS" (str "unix:path=" bus)))]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= [(str "no systemd user manager to run Swamp in; this deploy would not survive a restart of"
                     " the service or session that runs this command")]
               (keep #(when (str/starts-with? % "warning ") (str/trim (subs % 9))) lines))
            (str/join "\n" lines))
        (is (= [] (world/scopes w)))
        (is (= ["succeeded"] (map :outcome (world/swamp-runs w "t-peirce"))))))))

(deftest runs-swamp-where-main-is-checked-out
  (let [{:keys [w]} (swamp-world)
        side (str w "/side")]
    (p/shell {:dir (str w "/repo") :out :string :err :string} "git" "worktree" "add" "-q" side "side")
    (testing "from another worktree of the checkout, Swamp still runs in main's"
      (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent :dir side)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (str/includes? (first (method-calls w)) (str "cwd=" w "/repo "))))))
  (let [{:keys [w]} (swamp-world)]
    (p/shell {:dir (str w "/repo") :out :string :err :string} "git" "checkout" "-q" "side")
    (testing "with main checked out nowhere it refuses before anything else"
      (is (= {:exit 1 :lines ["error     no worktree of this checkout has main checked out; Swamp runs there"]}
             (select-keys (world/deploy w ["switch" "t-peirce"] :env as-agent) [:exit :lines])))
      (is (empty? (world/log-lines w))))))

(deftest runs-swamp-in-main-whatever-the-environment-says
  (let [{:keys [w]} (swamp-world)
        side (str w "/side")
        env  (merge as-agent {"SWAMP_REPO_DIR" side "SWAMP_SERVE_URL" "http://127.0.0.1:9" "SWAMP_LOCK_TIMEOUT_MS" "999999"
                              "SWAMP_LOCK_HOLDER_TOKENS" "t" "SWAMP_HOME" (str w "/swamp-home")
                              "SWAMP_CONFIG_DIR" (str w "/swamp-config")})]
    (p/shell {:dir (str w "/repo") :out :string :err :string} "git" "worktree" "add" "-q" side "side")
    (doseq [args [["switch" "t-peirce"] ["status"] ["history"] ["release" "t-peirce" "--reason" "checked"]]]
      (let [{:keys [exit lines]} (world/deploy w args :env env :dir side)]
        (is (= 0 exit) (str args "\n" (str/join "\n" lines)))))
    (let [calls (filter #(str/starts-with? % "swamp ") (world/log-lines w))]
      (is (= 7 (count calls)) "a read and a deploy, two reads each of status and history, and a release")
      (doseq [c calls]
        (testing c
          (is (str/includes? c (str " repo=" w "/repo ")) "Swamp works in main's worktree, named explicitly")
          (if (str/starts-with? c "swamp behavior run ")
            (is (str/ends-with? c " env=SWAMP_CONFIG_DIR,SWAMP_HOME,SWAMP_LOCK_TIMEOUT_MS lock-timeout=1000"))
            (is (str/ends-with? c " env=SWAMP_CONFIG_DIR,SWAMP_HOME lock-timeout="))))))))

(deftest refuses-a-busy-machine-before-building
  (let [{:keys [w]} (swamp-world)]
    (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r1")})
    (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
      (is (= 75 exit))
      (is (= ["busy      t-peirce"
              "holder    t3 thread-9 (agent)"
              "doing     switch t-peirce"
              "revision  abcdef12 2026-12-02 t-peirce: raise memory"
              "since     2026-12-02T14:15:03Z, activate"
              "run       r1"
              "next      deploy switch t-peirce --wait"]
             (rest lines)))
      (is (not (built? w)))
      (is (empty? (method-calls w)) "it reads Swamp without running a method"))))

(deftest refuses-a-held-machine-until-it-is-released
  (let [{:keys [w]} (swamp-world)]
    (world/swamp-put! w "t-peirce" "hold.json" {:hold {:reason "unknown" :run "r0" :since "2026-12-02T10:00:00Z" :note "lost t-peirce"}})
    (testing "a held machine is refused before anything is built"
      (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
        (is (= 75 exit))
        (is (= ["held      t-peirce" "run       r0" "since     2026-12-02T10:00:00Z" "why       lost t-peirce"
                "next      deploy release t-peirce --reason \"...\""]
               (rest lines)))
        (is (not (built? w)))))
    (testing "a release needs a reason"
      (is (= 1 (:exit (world/deploy w ["release" "t-peirce"] :env as-agent)))))
    (testing "release clears the hold through the model, saying who released it and why"
      (let [{:keys [exit lines]} (world/deploy w ["release" "t-peirce" "--reason" "checked t-peirce by hand"] :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= ["deploy-t-peirce taken" "t-peirce, held since 2026-12-02T10:00:00Z by run r0"]
               [(line lines "lock") (line lines "released")]))
        (is (= {:hold nil :released {:by {:actor "agent" :label "t3 thread-1"} :reason "checked t-peirce by hand"
                                     :was {:reason "unknown" :run "r0" :since "2026-12-02T10:00:00Z" :note "lost t-peirce"}}}
               (world/swamp-get w "t-peirce" "hold.json")))))
    (testing "then it deploys"
      (is (= 0 (:exit (world/deploy w ["switch" "t-peirce"] :env as-agent)))))))

(deftest exits-with-the-method-disposition
  (testing "each answer of the method"
    (doseq [[answer exit label] [["failed" 1 "error"] ["unknown" 1 "error"] ["busy" 75 "busy"] ["needs-casey" 2 "refused"]
                                 ["cleared" 1 "error"] ["fenced" 1 "error"] ["no-unit" 1 "error"]]]
      (let [{:keys [w]} (swamp-world)]
        (world/swamp-put! w "t-peirce" "answer" answer)
        (let [{:keys [lines] :as result} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
          (is (= exit (:exit result)) answer)
          (is (= (str "forced " answer) (line lines label)) (str/join "\n" lines))))))
  (testing "a method that prints a second disposition line is an error, whatever either says"
    (let [{:keys [w]} (swamp-world)]
      (spit (str (world/swamp-file w "t-peirce" "extra-disposition")) "")
      (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "Swamp's deploy method printed 2 disposition lines; it prints one" (line lines "error"))))))
  (testing "an activation that fails is the method's failed run"
    (let [{:keys [w]} (swamp-world :new-opts {:exit 42})
          {:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
      (is (= 1 exit))
      (is (= "failed" (line lines "result")))
      (is (= ["failed"] (map :outcome (world/swamp-runs w "t-peirce"))))))
  (testing "a target that needs Casey is refused before Swamp for an agent"
    (let [{:keys [w]} (swamp-world :target {:approval "casey"})
          {:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
      (is (= 2 exit))
      (is (= "t-peirce needs Casey" (line lines "refused")))
      (is (empty? (method-calls w))))))

(deftest calls-a-machine-busy-when-its-lock-stays-taken
  (let [{:keys [w]} (swamp-world)
        lock (world/swamp-file w "t-peirce" "lock")]
    (fs/create-dirs lock)
    (spit (str (fs/path lock "pid")) "4242")
    (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
      (is (= 75 exit))
      (is (re-find #"^deploy-t-peirce: Lock \".*\" held by tester@t-quine \(pid 4242\) — timed out after 1000ms$"
                   (str (line lines "busy")))
          (str/join "\n" lines))
      (is (= "deploy switch t-peirce --wait" (line lines "next")))
      (is (= [] (world/swamp-runs w "t-peirce"))))
    (testing "with a deploy in flight by then, it names the holder"
      (let [proc (world/start w ["switch" "t-peirce"] :env as-agent)]
        (is (wait-for #(seq (method-calls w))))
        (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r2")})
        (let [{:keys [exit out]} @proc]
          (is (= 75 exit))
          (is (= "r2" (line (str/split-lines out) "run"))))))))

(deftest waits-for-a-busy-machine
  (doseq [[flag wait-ms] [[["--wait" "30s"] "30000"] [["--wait"] "600000"]]]
    (let [{:keys [w]} (swamp-world)
          lock (world/swamp-file w "t-peirce" "lock")]
      (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r1")})
      (fs/create-dirs lock)
      (let [proc (world/start w (into ["switch" "t-peirce"] flag) :env as-agent)]
        (is (wait-for #(seq (method-calls w))))
        (fs/delete (world/swamp-file w "t-peirce" "inflight.json"))
        (fs/delete-tree lock)
        (let [{:keys [exit out]} @proc
              lines (str/split-lines out)]
          (is (= 0 exit) out)
          (is (= "t-peirce, run r1; waiting for it" (line lines "busy")))
          (is (str/ends-with? (first (method-calls w)) (str "lock-timeout=" wait-ms))))))))

(deftest leaves-a-deploy-to-swamp-on-ctrl-c
  (let [{:keys [w new]} (swamp-world :new-opts {:hold? true})
        proc   (world/start w ["switch" "t-peirce" "--format" "plain"] :env as-agent :tty? true :stdin? true)
        ctrl-c #(doto ^java.io.OutputStream (:in proc) (.write 3) (.flush))]
    (is (wait-for #(fs/exists? (fs/path w "started"))))
    (ctrl-c)
    (Thread/sleep 1500)
    (is (.isAlive (:proc proc)) "the first Ctrl-C leaves the command watching")
    (ctrl-c)
    (let [{:keys [exit out]} (finish-within proc 10000)]
      (is (= 130 exit) out)
      (is (str/includes? out "interrupt the deploy keeps running under Swamp; Ctrl-C again to stop watching") out))
    (is (empty? (world/swamp-runs w "t-peirce")) "Swamp still runs the deploy")
    (spit (str (fs/path w "release")) "")
    (is (wait-for #(= ["succeeded"] (map :outcome (world/swamp-runs w "t-peirce")))) "Swamp finishes and records the run")
    (is (wait-for #(nil? (world/swamp-get w "t-peirce" "inflight.json"))))
    (is (= [new new] (systems-of w "t-peirce")))))

(defn- ctrl-c [proc] (doto ^java.io.OutputStream (:in proc) (.write 3) (.flush)))

(deftest leaves-a-deploy-to-swamp-on-ctrl-c-before-swamp-reads-its-input
  (let [{:keys [w new]} (swamp-world)
        _    (spit (str (fs/path w "hold-input")) "")
        proc (world/start w ["switch" "t-peirce" "--format" "plain"] :env as-agent :tty? true :stdin? true)]
    (is (wait-for #(fs/exists? (fs/path w "input-held"))))
    (ctrl-c proc)
    (Thread/sleep 1500)
    (is (.isAlive (:proc proc)) "the first Ctrl-C leaves the command watching")
    (ctrl-c proc)
    (let [{:keys [exit out]} (finish-within proc 10000)]
      (is (= 130 exit) out)
      (is (str/includes? out "interrupt the deploy keeps running under Swamp; Ctrl-C again to stop watching") out))
    (spit (str (fs/path w "release-input")) "")
    (is (wait-for #(= ["succeeded"] (map :outcome (world/swamp-runs w "t-peirce"))))
        "Swamp reads its input after the command ended, then deploys and records the run")
    (is (= [new new] (systems-of w "t-peirce")))))

(deftest promises-no-deploy-that-a-ctrl-c-stopped-before-swamp
  (let [{:keys [w old]} (swamp-world)
        _    (spit (str (fs/path w "hold-wrapper")) "")
        proc (world/start w ["switch" "t-peirce" "--format" "plain"] :env as-agent :tty? true :stdin? true)]
    (is (wait-for #(fs/exists? (fs/path w "wrapper-held"))))
    (ctrl-c proc)
    (let [{:keys [exit out]} (finish-within proc 10000)]
      (is (= 130 exit) out)
      (is (not (str/includes? out "keeps running")) out)
      (is (str/includes? out "interrupt Swamp never started; nothing was deployed") out))
    (spit (str (fs/path w "release-wrapper")) "")
    (Thread/sleep 2000)
    (is (empty? (method-calls w)))
    (is (= [old old] (systems-of w "t-peirce")))))

(deftest keeps-the-input-it-hands-swamp-for-a-day
  (let [{:keys [w]} (swamp-world)
        dir   (fs/path w "runtime" "nixcfg-deploy" "swamp-input")
        stale (fs/path dir "deploy-t-peirce.deploy.stale.json")
        fresh (fs/path dir "deploy-t-peirce.deploy.fresh.json")]
    (fs/create-dirs dir)
    (doseq [f [stale fresh]] (spit (str f) "{}"))
    (fs/set-last-modified-time stale (java.nio.file.attribute.FileTime/fromMillis (- (System/currentTimeMillis) (* 25 3600 1000))))
    (fs/set-last-modified-time fresh (java.nio.file.attribute.FileTime/fromMillis (- (System/currentTimeMillis) (* 23 3600 1000))))
    (is (= 0 (:exit (world/deploy w ["switch" "t-peirce"] :env as-agent))))
    (let [[call] (method-calls w)
          input  (second (re-find #"--input-file (\S+)" call))]
      (is (= "t-peirce" (:target (json/parse-string (slurp input) true))) "the input Swamp read is still there"))
    (is (not (fs/exists? stale)) "a later run removes an input a day old")
    (is (fs/exists? fresh))))

(deftest says-what-to-do-when-swamp-is-broken
  (let [{:keys [w]} (swamp-world)]
    (spit (str (fs/path w "swamp-broken")) "")
    (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
      (is (= 1 exit))
      (is (= ["swamp     failed to load extension @ramblurr/fleet-deploy"
              "next      if Swamp is broken: deploy switch t-peirce --direct --reason \"...\""]
             (rest lines)))
      (is (not (built? w))))))

(deftest refuses-a-swamp-deploy-from-a-checkout-without-targets
  (let [{:keys [w]} (swamp-world)]
    (spit (str (fs/path w "no-targets")) "")
    (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
      (is (= 1 exit))
      (is (= "this checkout cannot deploy (no deployTargets output)" (line lines "error")))
      (is (empty? (method-calls w))))))

(defn- rev-of
  "Returns a revision whose sha is `c` repeated."
  [c]
  {:sha (apply str (repeat 40 c)) :short (apply str (repeat 8 c)) :date "2026-12-01" :subject (str "change " c)})

(defn- history-run
  "Returns a stored run of `target` on t-peirce, from system `from` to `to`, at revision `rev`, by default
  [[rev-of]] `a`."
  [id target action outcome from to & {:keys [rev] :or {rev (rev-of "a")}}]
  {:id id :target target :machine "t-peirce" :kind (if (= "t-peirce" target) "host" "guest") :action action
   :revision rev
   :by {:actor "casey" :label "casey"} :approval nil :path "swamp" :reason nil
   :startedAt "2026-12-01T00:00:00Z" :finishedAt "2026-12-01T00:01:00Z" :reached "done" :outcome outcome
   :systems {:before {:current from :profile from} :after {:current to :profile to}}
   :checks nil :changes [] :unit nil :collected nil :error nil})

(deftest rolls-a-host-back-to-the-system-before-its-newest-succeeded-change
  (let [{:keys [w old new]} (swamp-world)
        mid (world/system! w "mid")]
    (relink! w "t-peirce" new)
    (world/swamp-put! w "t-peirce" "runs.json"
                      [(history-run "20261201T100000Z-t-peirce-0001" "t-peirce" "switch" "succeeded" old mid :rev (rev-of "1"))
                       (history-run "20261201T110000Z-t-peirce-0002" "t-peirce" "switch" "succeeded" mid new :rev (rev-of "2"))
                       (history-run "20261201T120000Z-t-peirce-0003" "t-peirce" "switch" "failed" new "/nix/store/broken")
                       (history-run "20261201T130000Z-t-peirce-0004" "t-peirce" "dry-activate" "succeeded" new new)
                       (history-run "20261201T140000Z-g-0005" "g" "switch" "succeeded" "/nix/store/g1" "/nix/store/g2")])
    (let [{:keys [exit lines]} (world/deploy w ["rollback" "t-peirce"] :env as-agent)
          stored (last (world/swamp-runs w "t-peirce"))]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= "run 20261201T110000Z-t-peirce-0002, switch at 22222222 2026-12-01 change 2" (line lines "undo")))
      (is (= mid (line lines "to")))
      (is (= {:action "rollback" :outcome "succeeded" :rollback {:of "20261201T110000Z-t-peirce-0002" :to mid}
              :revision (rev-of "1")}
             (select-keys stored [:action :outcome :rollback :revision]))
          "the revision is that of the run that produced the system, neither main's nor the undone run's")
      (is (= [mid mid] (systems-of w "t-peirce")))
      (is (= ["t-peirce switch mid"] (str/split-lines (slurp (str (fs/path w "activations"))))))
      (is (not (built? w)) "a rollback builds nothing")
      (is (not-any? #(str/starts-with? % "nix copy") (world/log-lines w)) "nor copies")
      (is (not-any? #(str/starts-with? % "swamp report get") (world/log-lines w))
          "the CLI asks for a rollback; the machine's definition picks the system under its lock"))
    (testing "a repeat goes to the same system, never forward, and activates nothing"
      (let [{:keys [exit lines]} (world/deploy w ["rollback" "t-peirce"] :env as-agent)
            stored (last (world/swamp-runs w "t-peirce"))]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= mid (line lines "to")))
        (is (= (str "skipped; t-peirce already runs and boots " mid) (line lines "activate")))
        (is (= [mid mid] (systems-of w "t-peirce")))
        (is (= ["t-peirce switch mid"] (str/split-lines (slurp (str (fs/path w "activations"))))))
        (is (= {:outcome "succeeded" :rollback {:of "20261201T110000Z-t-peirce-0002" :to mid}}
               (select-keys stored [:outcome :rollback]))
            "the attempt is still recorded")))
    (testing "the history says what it rolled back to"
      (let [{:keys [lines]} (world/deploy w ["history" "t-peirce" "-n" "1"] :env as-agent)]
        (is (= "rollback" (line lines "action")))
        (is (= (str mid ", undoing run 20261201T110000Z-t-peirce-0002") (line lines "to")))))))

(deftest refuses-a-host-rollback-it-cannot-ground
  (testing "without a succeeded change in the history"
    (let [{:keys [w]} (swamp-world)
          {:keys [exit lines]} (world/deploy w ["rollback" "t-peirce"] :env as-agent)]
      (is (= 1 exit))
      (is (= "no succeeded switch, boot or test of t-peirce with the system before it in its history" (line lines "error")))
      (is (not (built? w)))
      (is (not (fs/exists? (fs/path w "activations"))))))
  (testing "with no stored run that produced the system, the record claims no revision"
    (let [{:keys [w old new]} (swamp-world)]
      (relink! w "t-peirce" new)
      (world/swamp-put! w "t-peirce" "runs.json" [(history-run "20261201T100000Z-t-peirce-0001" "t-peirce" "switch" "succeeded" old new)])
      (is (= 0 (:exit (world/deploy w ["rollback" "t-peirce"] :env as-agent))))
      (is (= {:revision nil :rollback {:of "20261201T100000Z-t-peirce-0001" :to old}}
             (select-keys (last (world/swamp-runs w "t-peirce")) [:revision :rollback])))))
  (testing "to a system the machine no longer has"
    (let [{:keys [w old]} (swamp-world)]
      (world/swamp-put! w "t-peirce" "runs.json" [(history-run "20261201T100000Z-t-peirce-0001" "t-peirce" "switch" "succeeded"
                                                               "/nix/store/gone" old)])
      (let [{:keys [exit lines]} (world/deploy w ["rollback" "t-peirce"] :env as-agent)]
        (is (= 1 exit))
        (is (= "/nix/store/gone is not on t-peirce to roll back to" (line lines "error")))
        (is (= ["failed-before-activation"] (map :outcome (rest (world/swamp-runs w "t-peirce")))))
        (is (not (fs/exists? (fs/path w "activations")))))))
  (testing "with --direct, which has no history"
    (let [{:keys [w]} (swamp-world)]
      (is (= "t-peirce cannot rollback: a host rolls back to a system from its Swamp deploy history; run deploy rollback without --direct"
             (line (:lines (world/deploy w (into ["rollback" "t-peirce"] direct) :env as-agent)) "error"))))))

(defn- leave-direct-run!
  "Saves a finished direct record of run `id`, a switch of `machine`, by default t-peirce."
  [w id & [machine]]
  (let [dir     (fs/path w "state" "nixcfg-deploy" "direct")
        machine (or machine "t-peirce")]
    (fs/create-dirs dir)
    (spit (str (fs/path dir (str id ".json")))
          (json/generate-string (run-record {:id id :target machine :machine machine :action "switch"
                                             :revision {:sha (world/git-rev w "main")} :reached "done"
                                             :outcome "succeeded" :finishedAt "2026-12-01T00:00:00Z"})))))

(deftest reminds-of-direct-runs-until-they-reach-swamp
  (let [{:keys [w]} (swamp-world)]
    (leave-direct-run! w "20261201T000000Z-t-peirce-0001")
    (doseq [args [["build" "t-peirce"] ["status"] ["history"] ["--direct" "collect" "t-peirce"]]]
      (is (= "direct    1 run not in Swamp yet" (last (:lines (world/deploy w args :env as-agent)))) (str args)))
    (testing "import stores it through the machine's collect"
      (let [{:keys [exit lines]} (world/deploy w ["import"] :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= "t-peirce" (line lines "import")))
        (is (nil? (line lines "direct")))
        (is (= ["20261201T000000Z-t-peirce-0001"] (map :id (world/swamp-runs w "t-peirce"))))
        (is (= {:exit 0 :lines ["import    no direct records wait"]}
               (select-keys (world/deploy w ["import"] :env as-agent) [:exit :lines])))))
    (testing "a deploy of the machine imports it too, and the history shows both"
      (leave-direct-run! w "20261201T000000Z-t-peirce-0002")
      (let [{:keys [exit lines]} (world/deploy w ["switch" "t-peirce"] :env as-agent)]
        (is (= 0 exit))
        (is (nil? (line lines "direct"))))
      (let [{:keys [exit lines]} (world/deploy w ["history" "t-peirce"] :env as-agent)]
        (is (= 0 exit))
        (is (= ["swamp" "direct" "direct"] (keep #(second (re-matches #"path +(\S+)" %)) lines)))))))

(defn- kill! [signal proc] (p/shell "kill" (str "-" signal) (str (.pid (:proc proc)))))

(def ^:private callers
  "How each kind of caller starts and interrupts a command: at a terminal, with Ctrl-C, which reaches
  Swamp too; as an agent without a terminal, with SIGINT to the command alone."
  {:terminal {:start [:tty? true :stdin? true] :interrupt! ctrl-c}
   :agent    {:start []                         :interrupt! (partial kill! "INT")}})

(defn- start-as
  "Starts the command `args` as `caller` in world `w`, its output going to `$W/cli-out` and `$W/cli-err`
  as it comes, in the plain format also at a terminal."
  [caller w args]
  (apply world/start w (into args ["--format" "plain"]) :env as-agent :out-file (fs/path w "cli-out")
         :err-file (fs/path w "cli-err") (:start (callers caller))))

(defn- printed
  "Returns what the command [[start-as]] started in world `w` has printed on `stream`, `:out` or `:err`."
  [w stream]
  (let [f (fs/path w (str "cli-" (name stream)))]
    (if (fs/exists? f) (slurp (str f)) "")))

(defn- out-lines
  "Returns the lines the command of world `w` printed, on stdout then stderr, without what a terminal
  adds: the `\\r` of each line end and the `^C` it echoes."
  [w]
  (str/split-lines (str/replace (str (printed w :out) (printed w :err)) #"\r|\^C" "")))

(defn- said?
  "Returns whether the command of world `w` has printed `text`."
  [w text]
  (str/includes? (str (printed w :out) (printed w :err)) text))

(defn- signals-to
  "Returns the signals the Swamp runs of `definition` in world `w` have had, oldest first."
  [w definition]
  (let [pids (set (keep (fn [[d _ _ pid]] (when (= definition d) pid)) (world/swamp-groups w)))]
    (keep (fn [[pid signal]] (when (pids pid) signal)) (world/swamp-signals w))))

(defn- interrupts
  "Returns the text of each `interrupt` line of `lines`, sorted, as stdout and stderr can interleave."
  [lines]
  (sort (keep #(second (re-matches #"interrupt +(.*)" %)) lines)))

(def ^:private waiting "waiting for Swamp to end; Ctrl-C again makes it settle pending writes, release its locks and exit")

(def ^:private passed "SIGTERM sent on to Swamp; waiting for it to end")

(defn- swamp-ended-first?
  "Returns whether every Swamp method run of world `w` had ended when the command that started it ended:
  none is alive now, and none had the hangup a terminal sends as the command ends."
  [w]
  (and (seq (world/swamp-groups w))
       (not-any? #(world/alive? (nth % 3)) (world/swamp-groups w))
       (not (fs/exists? (fs/path w "swamp-hup")))))

(def ^:private unknown-hold {:hold {:reason "unknown" :run "r0" :since "2026-12-02T10:00:00Z" :note "lost t-peirce"}})

(def ^:private released-r0 "t-peirce, held since 2026-12-02T10:00:00Z by run r0")

(deftest refuses-outside-a-nixcfg-private-checkout
  (let [{:keys [w]} (swamp-world)
        plain (str (fs/path w "plain"))
        other (str (fs/path w "other"))]
    (fs/create-dirs plain)
    (fs/create-dirs other)
    (p/shell {:dir other :out :string :err :string} "git" "init" "-q")
    (spit (str (fs/path other ".swamp.yaml")) "")
    (doseq [[where dir] [["not in a git checkout" plain] ["in another Swamp checkout" other]]
            args [["status"] ["import"] ["switch" "t-peirce"]]]
      (testing (str where ", " (str/join " " args))
        (let [{:keys [exit lines]} (world/deploy w args :env as-agent :dir dir)]
          (is (= 1 exit) (str/join "\n" lines))
          (is (= "run deploy from a nixcfg-private checkout" (line lines "refused")) (str/join "\n" lines))
          (is (empty? (method-calls w)) "nothing reached Swamp"))))))

(deftest gives-swamp-no-input
  (let [{:keys [w]} (swamp-world)
        {:keys [exit lines]} (world/deploy w ["status"] :env as-agent)]
    (is (= 0 exit) (str/join "\n" lines))
    (is (= ["/dev/null"] (map #(nth % 4) (world/swamp-groups w))) "Swamp reads its input from /dev/null")))

(deftest fails-when-swamp-fails-after-its-method-succeeded
  (let [{:keys [w]} (swamp-world)]
    (world/swamp-put! w "t-peirce" "hold.json" unknown-hold)
    (world/swamp-put! w "t-peirce" "fails-after-method" "")
    (let [{:keys [exit lines]} (world/deploy w ["release" "t-peirce" "--reason" "checked"] :env as-agent)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "Failed to push data: datastore unreachable" (line lines "swamp")) (str/join "\n" lines)))))

(deftest says-why-swamp-cannot-start
  (let [why #(#'swamp/cannot-run-why (java.io.IOException. (str "Cannot run program \"swamp\": " %)))]
    (is (= "cannot run swamp: not found" (why "error=2, No such file or directory")))
    (is (= "cannot run swamp: Cannot run program \"swamp\": error=13, Permission denied"
           (why "error=13, Permission denied"))
        "a cause other than a missing swamp is said as it is")))

(deftest waits-for-swamp-after-one-sigint
  (doseq [caller [:terminal :agent]]
    (testing (str "at a " (name caller) ", a release waiting for the lock runs once it is free, and the command waits")
      (let [{:keys [w]} (swamp-world)
            lock (world/swamp-file w "t-peirce" "lock")]
        (world/swamp-put! w "t-peirce" "hold.json" unknown-hold)
        (fs/create-dirs lock)
        (let [proc (start-as caller w ["release" "t-peirce" "--reason" "checked" "--wait" "30s"])]
          (is (wait-for #(seq (world/swamp-groups w))))
          ((:interrupt! (callers caller)) proc)
          (is (wait-for #(said? w waiting)) "the command took the SIGINT")
          (when (= :terminal caller)
            (is (wait-for #(= ["INT"] (signals-to w "deploy-t-peirce"))) "Swamp has the terminal's SIGINT too"))
          (is (.isAlive (:proc proc)) "the command waits while Swamp waits for the lock")
          (when (= :agent caller)
            (is (= (str (.pid (:proc proc))) (nth (first (world/swamp-groups w)) 2)) "Swamp runs in the command's process group"))
          (fs/delete-tree lock)
          (let [{:keys [exit]} (finish-within proc 20000)
                lines (out-lines w)]
            (is (swamp-ended-first? w) "no Swamp run is alive as the command ends")
            (is (= 130 exit) (str/join "\n" lines))
            (is (= ({:terminal ["INT"] :agent []} caller) (signals-to w "deploy-t-peirce")) "the command sent no SIGINT on to Swamp")
            (is (= released-r0 (line lines "released")) (str/join "\n" lines))
            (is (nil? (line lines "swamp")) "the result Swamp printed is the result, though Swamp then exits 1 after a signal")
            (is (= [waiting] (interrupts lines)) (str/join "\n" lines))))
        (is (= {:by {:actor "agent" :label "t3 thread-1"} :reason "checked" :was (:hold unknown-hold)}
               (:released (world/swamp-get w "t-peirce" "hold.json")))
            "Swamp ran the release")))))

(deftest passes-a-sigterm-on-to-swamp-once-and-waits
  (let [{:keys [w]} (swamp-world)]
    (world/swamp-put! w "t-peirce" "hold.json" unknown-hold)
    (spit (str (fs/path w "hold-release")) "")
    (let [proc (start-as :agent w ["release" "t-peirce" "--reason" "checked"])]
      (is (wait-for #(fs/exists? (fs/path w "release-held"))))
      (kill! "TERM" proc)
      (is (wait-for #(= ["TERM"] (signals-to w "deploy-t-peirce"))) "the command sent the SIGTERM on to Swamp")
      (is (.isAlive (:proc proc)) "the command waits while Swamp's method runs")
      (spit (str (fs/path w "release-release")) "")
      (let [{:keys [exit]} (finish-within proc 20000)
            lines (out-lines w)]
        (is (swamp-ended-first? w) "no Swamp run is alive as the command ends")
        (is (= 143 exit) (str/join "\n" lines))
        (is (= ["TERM"] (signals-to w "deploy-t-peirce")) "Swamp had one SIGTERM")
        (is (= released-r0 (line lines "released")) (str/join "\n" lines))
        (is (nil? (line lines "swamp")) (str/join "\n" lines))
        (is (= [passed] (interrupts lines)) (str/join "\n" lines))))
    (is (= "checked" (get-in (world/swamp-get w "t-peirce" "hold.json") [:released :reason])))))

(deftest stops-swamp-on-a-second-signal
  (doseq [[caller signal! said code] [[:terminal ctrl-c [waiting] 130]
                                      [:agent (partial kill! "TERM") [passed passed] 143]]
          [where setup ready outcome]
          [["waiting for the lock" #(fs/create-dirs (world/swamp-file % "t-peirce" "lock")) #(seq (world/swamp-groups %))
            "release of t-peirce did not start"]
           ["in its method" #(spit (str (fs/path % "hold-release")) "") #(fs/exists? (fs/path % "release-held"))
            "release of t-peirce may have completed; check deploy status t-peirce"]]]
    (testing (str "at a " (name caller) ", a release " where)
      (let [{:keys [w]} (swamp-world)]
        (world/swamp-put! w "t-peirce" "hold.json" unknown-hold)
        (setup w)
        (let [proc (start-as caller w ["release" "t-peirce" "--reason" "checked" "--wait" "30s"])]
          (is (wait-for #(ready w)))
          (signal! proc)
          (is (wait-for #(said? w (first said))) "the command took the first signal")
          (is (wait-for #(= 1 (count (signals-to w "deploy-t-peirce")))) "Swamp has the first signal")
          (signal! proc)
          (let [{:keys [exit]} (finish-within proc 10000)
                lines (out-lines w)]
            (is (swamp-ended-first? w) "no Swamp run is alive as the command ends")
            (is (= code exit) (str/join "\n" lines))
            (is (= 2 (count (signals-to w "deploy-t-peirce"))) "Swamp had two signals")
            (is (= (sort (conj said outcome)) (interrupts lines)) (str/join "\n" lines))))
        (is (= unknown-hold (world/swamp-get w "t-peirce" "hold.json")) "Swamp stopped before it released the hold")))))

(deftest starts-no-swamp-run-after-a-ctrl-c
  (let [{:keys [w]} (swamp-world)]
    (world/definitions! w "t-quine")
    (leave-direct-run! w "20261201T000000Z-t-peirce-0001")
    (leave-direct-run! w "20261201T000000Z-t-quine-0001" "t-quine")
    (spit (str (fs/path w "hold-collect-deploy-t-peirce")) "")
    (let [proc (start-as :terminal w ["import"])]
      (is (wait-for #(fs/exists? (fs/path w "collect-deploy-t-peirce-held"))))
      (ctrl-c proc)
      (is (wait-for #(said? w waiting)) "the command took the Ctrl-C")
      (is (wait-for #(= ["INT"] (signals-to w "deploy-t-peirce"))) "Swamp has it too")
      (spit (str (fs/path w "release-collect-deploy-t-peirce")) "")
      (let [{:keys [exit]} (finish-within proc 20000)
            lines (out-lines w)]
        (is (swamp-ended-first? w) "no Swamp run is alive as the command ends")
        (is (= 130 exit) (str/join "\n" lines))
        (is (= (sort [waiting "import of t-quine not started (interrupted)"]) (interrupts lines)) (str/join "\n" lines))
        (is (nil? (line lines "swamp")) (str/join "\n" lines))
        (is (= "1 run not in Swamp yet" (line lines "direct")) (str/join "\n" lines))))
    (is (= ["deploy-t-peirce"] (map first (world/swamp-groups w))) "the second run never started")
    (is (= ["20261201T000000Z-t-peirce-0001"] (map :id (world/swamp-runs w "t-peirce"))) "the first went on to its end")
    (is (= [] (world/swamp-runs w "t-quine")))))

(def ^:private both ["deploy-t-peirce" "deploy-t-quine"])

(defn- hold-both-statuses!
  "Makes the status method of t-peirce and t-quine wait, in a [[swamp-world]] `w` with t-quine added."
  [w]
  (world/definitions! w "t-quine")
  (doseq [d both] (spit (str (fs/path w (str "hold-status-" d))) "")))

(defn- both-statuses-held? [w] (every? #(fs/exists? (fs/path w (str "status-" % "-held"))) both))

(defn- release-both-statuses! [w] (doseq [d both] (spit (str (fs/path w (str "release-status-" d))) "")))

(deftest says-what-each-interrupted-status-did-once-swamp-ended
  (doseq [[signals said code] [[["INT"] [waiting] 130]
                               [["TERM" "TERM"] [passed passed
                                                 "status of t-peirce may have completed; check deploy status t-peirce"
                                                 "status of t-quine may have completed; check deploy status t-quine"]
                                143]]]
    (testing (str (str/join " then " signals) " to the command alone, during a status of two machines")
      (let [{:keys [w]} (swamp-world)]
        (hold-both-statuses! w)
        (let [proc (start-as :agent w ["status"])]
          (is (wait-for #(both-statuses-held? w)))
          (doseq [[n signal] (map vector (rest (range)) signals)]
            (kill! signal proc)
            (is (wait-for (case signal
                            "INT"  #(said? w waiting)
                            "TERM" #(every? (fn [d] (= n (count (signals-to w d)))) both)))
                (str "the command took " signal " " n)))
          (when (= ["INT"] signals)
            (is (.isAlive (:proc proc)) "the command waits for both statuses")
            (release-both-statuses! w))
          (let [{:keys [exit]} (finish-within proc 20000)
                out (str/split-lines (printed w :out))]
            (is (swamp-ended-first? w) "no Swamp run is alive as the command ends")
            (is (= code exit) (str (printed w :out) (printed w :err)))
            (is (= (sort (map #(str "interrupt " %) said)) (sort (str/split-lines (printed w :err))))
                "one line on stderr for each signal and each machine cut short, none merged")
            (is (= ["machine   t-peirce" "machine   t-quine"] (filter #(str/starts-with? % "machine") out)))
            (when (= ["INT"] signals)
              (is (= [] (world/swamp-signals w)) "the command sent no SIGINT on to Swamp")
              (is (= 2 (count (filter #{"hold      none"} out))) "a status that went on to its end is said as usual"))))))))

(deftest says-each-status-when-swamp-garbles-one
  (let [{:keys [w]} (swamp-world)]
    (hold-both-statuses! w)
    (spit (str (world/swamp-file w "t-peirce" "garbles-on-int")) "")
    (let [proc (start-as :terminal w ["status"])]
      (is (wait-for #(both-statuses-held? w)))
      (ctrl-c proc)
      (is (wait-for #(said? w waiting)) "the command took the Ctrl-C")
      (is (wait-for #(every? (fn [d] (= ["INT"] (signals-to w d))) both)) "each Swamp run has it too")
      (release-both-statuses! w)
      (let [{:keys [exit]} (finish-within proc 20000)
            lines (drop-while #(not (str/starts-with? % "machine")) (out-lines w))]
        (is (swamp-ended-first? w) "no Swamp run is alive as the command ends")
        (is (= 130 exit) (str/join "\n" lines))
        (is (= ["machine   t-peirce" "inflight  none" "hold      none"] (take 3 lines)) (str/join "\n" lines))
        (is (re-matches #"swamp     cannot read what Swamp printed: Unexpected character .*" (nth lines 3 ""))
            (str/join "\n" lines))
        (is (= ["machine   t-quine" "inflight  none" "hold      none"] (drop 4 lines))
            "the other machine's status, which Swamp printed before it exited 1, is said as usual")))))

(deftest says-what-swamp-printed-wrong-only-once-swamp-ended
  (let [{:keys [w]} (swamp-world)]
    (world/swamp-put! w "t-peirce" "hold.json" unknown-hold)
    (spit (str (fs/path w "hold-release")) "")
    (spit (str (world/swamp-file w "t-peirce" "garbles-on-int")) "")
    (let [proc (start-as :terminal w ["release" "t-peirce" "--reason" "checked"])]
      (is (wait-for #(fs/exists? (fs/path w "release-held"))))
      (ctrl-c proc)
      (is (wait-for #(said? w waiting)) "the command took the Ctrl-C")
      (is (wait-for #(= ["INT"] (signals-to w "deploy-t-peirce"))) "Swamp has printed the garbled line")
      (is (.isAlive (:proc proc)) "the command waits for Swamp before it says what went wrong")
      (spit (str (fs/path w "release-release")) "")
      (let [{:keys [exit]} (finish-within proc 20000)
            out (str/join "\n" (out-lines w))]
        (is (swamp-ended-first? w) "no Swamp run is alive as the command ends")
        (is (= 1 exit) out)
        (is (str/includes? out "Unexpected character") out)))
    (is (= "checked" (get-in (world/swamp-get w "t-peirce" "hold.json") [:released :reason]))
        "Swamp went on to release the hold after the first Ctrl-C")))

(deftest names-each-machine-it-could-not-import
  (testing "a collect that fails is a failure, 1"
    (let [{:keys [w]} (swamp-world)]
      (leave-direct-run! w "20261201T000000Z-t-peirce-0001")
      (world/swamp-put! w "t-peirce" "answer" "failed")
      (let [{:keys [exit lines]} (world/deploy w ["import"] :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= "t-peirce: forced failed" (line lines "failed"))))))
  (testing "an orphan still running there is deferred, 75"
    (let [{:keys [w]} (swamp-world)]
      (leave-direct-run! w "20261201T000000Z-t-peirce-0001")
      (world/swamp-put! w "t-peirce" "answer" "busy")
      (let [{:keys [exit lines]} (world/deploy w ["import"] :env as-agent)]
        (is (= 75 exit) (str/join "\n" lines))
        (is (= "t-peirce: forced busy" (line lines "deferred"))))))
  (testing "a machine whose lock stays taken is busy, 75"
    (let [{:keys [w]} (swamp-world)
          lock (world/swamp-file w "t-peirce" "lock")]
      (leave-direct-run! w "20261201T000000Z-t-peirce-0001")
      (fs/create-dirs lock)
      (spit (str (fs/path lock "pid")) "4242")
      (let [{:keys [exit lines]} (world/deploy w ["import"] :env as-agent)]
        (is (= 75 exit) (str/join "\n" lines))
        (is (re-find #"^deploy-t-peirce: Lock .* timed out after 1000ms$" (str (line lines "busy"))) (str/join "\n" lines))))))

(deftest shows-a-machine-without-history-as-empty
  (let [{:keys [w]} (swamp-world)]
    (world/definitions! w "t-dewey" "t-mali")
    (world/swamp-put! w "t-dewey" "runs.json"
                      [(assoc (history-run "20261201T100000Z-t-dewey-0001" "t-dewey" "switch" "succeeded" "/a" "/b") :machine "t-dewey")])
    (world/swamp-put! w "t-mali" "runs.json" [])
    (testing "history of every machine shows the runs there are, t-peirce and t-mali having none"
      (let [{:keys [exit lines]} (world/deploy w ["history"] :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= ["20261201T100000Z-t-dewey-0001"] (keep #(second (re-matches #"run +(\S+)" %)) lines)))))
    (testing "history of a machine with no runs is empty"
      (is (= {:exit 0 :lines ["history   no runs"]} (select-keys (world/deploy w ["history" "t-peirce"] :env as-agent) [:exit :lines]))))
    (testing "history of every machine goes on past a machine Swamp cannot read, and names it"
      (world/swamp-put! w "t-mali" "runs.json"
                        [(assoc (history-run "20261201T090000Z-t-mali-0001" "t-mali" "boot" "succeeded" "/a" "/b") :machine "t-mali")])
      (spit (str (world/swamp-file w "t-dewey" "query-fails")) "")
      (let [{:keys [exit lines]} (world/deploy w ["history"] :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= "t-dewey: Failed to read data: boom" (line lines "swamp")) (str/join "\n" lines))
        (is (= ["20261201T090000Z-t-mali-0001"] (keep #(second (re-matches #"run +(\S+)" %)) lines)) (str/join "\n" lines))))
    (testing "history fails when Swamp can read no machine"
      (let [{:keys [exit lines]} (world/deploy w ["history" "t-dewey"] :env as-agent)]
        (is (= 1 exit) (str/join "\n" lines))
        (is (= ["swamp     t-dewey: Failed to read data: boom"] lines))))))

(deftest shows-status-and-history-of-each-machine
  (let [{:keys [w]} (swamp-world)]
    (world/definitions! w "t-dewey")
    (world/swamp-put! w "t-dewey" "runs.json"
                      [(assoc (history-run "20261201T100000Z-t-dewey-0001" "t-dewey" "switch" "succeeded" "/a" "/b") :machine "t-dewey")])
    (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r1")})
    (testing "status without targets covers every machine, taking no lock"
      (let [{:keys [exit lines]} (world/deploy w ["status"] :env as-agent)]
        (is (= 0 exit))
        (is (= ["machine   t-dewey" "inflight  none" "hold      none" "last      t-dewey 20261201T100000Z-t-dewey-0001 switch succeeded"
                "machine   t-peirce" "inflight  r1 switch t-peirce by t3 thread-9" "hold      none"]
               lines))
        (is (every? #(str/includes? % " status --no-color --skip-reports ") (method-calls w)))))
    (testing "status of a target is its machine's"
      (is (= "t-peirce" (line (:lines (world/deploy w ["status" "t-peirce"] :env as-agent)) "machine"))))
    (testing "history, newest first across machines, at most n"
      (world/swamp-put! w "t-peirce" "runs.json" [(history-run "20261201T110000Z-t-peirce-0002" "t-peirce" "switch" "failed" "/a" "/b")])
      (let [{:keys [lines]} (world/deploy w ["history"] :env as-agent)]
        (is (= ["20261201T110000Z-t-peirce-0002" "20261201T100000Z-t-dewey-0001"]
               (keep #(second (re-matches #"run +(\S+)" %)) lines)))
        (is (= ["run       20261201T110000Z-t-peirce-0002" "target    t-peirce" "action    switch" "outcome   failed"
                "commit    aaaaaaaa 2026-12-01 change a" "by        casey" "path      swamp" "started   2026-12-01T00:00:00Z" ""]
               (take 9 lines))))
      (is (= 1 (count (filter #(str/starts-with? % "run ") (:lines (world/deploy w ["history" "-n" "1"] :env as-agent)))))))))

(defn- escapes? [s] (str/includes? s "\u001b["))

(deftest draws-status-and-history-for-a-person
  (let [{:keys [w]} (swamp-world)
        human ["--format" "human"]]
    (world/definitions! w "t-dewey")
    (world/swamp-put! w "t-dewey" "runs.json"
                      [(assoc (history-run "20261201T100000Z-t-dewey-0001" "t-dewey" "switch" "succeeded" "/a" "/b") :machine "t-dewey")])
    (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r1")})
    (testing "status of every machine is a table, one row each, with the deploy in flight under its machine"
      (let [{:keys [exit lines]} (world/deploy w (into ["status"] human) :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (re-matches #"MACHINE +STATE +LAST DEPLOY +AGE +COMMIT" (first lines)) (str/join "\n" lines))
        (is (re-matches #"t-dewey +idle +✓ switch +\S+ ago +aaaaaaaa" (second lines)) (str/join "\n" lines))
        (is (re-matches #"t-peirce +● busy +-" (nth lines 2)) (str/join "\n" lines))
        (is (= "  switch t-peirce by t3 thread-9 (run r1)" (nth lines 3)))
        (is (= ["" "2 machines: 1 busy"] (take-last 2 lines)))
        (is (not-any? escapes? lines) "a pipe gets no colour")))
    (testing "status of one machine lists its targets"
      (let [{:keys [lines]} (world/deploy w (into ["status" "t-dewey"] human) :env as-agent)]
        (is (= "t-dewey  idle" (first lines)) (str/join "\n" lines))
        (is (some #(re-matches #"t-dewey +✓ switch +\S+ ago +aaaaaaaa change a" %) lines) (str/join "\n" lines))))
    (testing "history is one run a line"
      (let [{:keys [exit lines]} (world/deploy w (into ["history"] human) :env as-agent)]
        (is (= 0 exit))
        (is (re-matches #"AGE +TARGET +ACTION +RESULT +COMMIT +BY +RUN" (first lines)) (str/join "\n" lines))
        (is (re-matches #"\S+ ago +t-dewey +switch +✓ succeeded +aaaaaaaa +casey +20261201T100000Z-t-dewey-0001" (second lines))
            (str/join "\n" lines))))
    (testing "history of a run shows that run, in either format"
      (let [{:keys [exit lines]} (world/deploy w (into ["history" "20261201T100000Z-t-dewey-0001"] human) :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= "20261201T100000Z-t-dewey-0001" (first lines)))
        (is (some #{"  result   ✓ succeeded in 1m 00s"} lines) (str/join "\n" lines)))
      (let [{:keys [exit lines]} (world/deploy w ["history" "20261201T100000Z-t-dewey-0001"] :env as-agent)]
        (is (= 0 exit))
        (is (= ["run       20261201T100000Z-t-dewey-0001" "action    switch" "outcome   succeeded"]
               (map #(nth lines %) [0 2 3]))))
      (let [{:keys [exit lines]} (world/deploy w ["history" "20261201T100000Z-t-dewey-ffff"] :env as-agent)]
        (is (= 1 exit))
        (is (= ["error     no run 20261201T100000Z-t-dewey-ffff on any machine"] lines))))
    (testing "an unknown format is refused"
      (is (= {:exit 1 :lines ["error     --format takes human or plain"]}
             (select-keys (world/deploy w ["status" "--format" "fancy"] :env as-agent) [:exit :lines]))))))

(deftest draws-a-deploy-and-a-diff-for-a-person
  (let [{:keys [w]} (swamp-world)
        human ["--format" "human"]]
    (testing "a diff is a summary and a table, with no label on each change"
      (let [{:keys [exit lines]} (world/deploy w (into ["diff" "t-peirce"] human) :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (some #{"  1 package changed"} lines) (str/join "\n" lines))
        (is (some #{"  hello  1.0  →  1.1"} lines) (str/join "\n" lines))
        (is (not-any? #(str/starts-with? % "changes") lines))))
    (testing "a deploy through Swamp ends with one result line"
      (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] human) :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (str/starts-with? (first lines) "commit "))
        (is (some #{"t-peirce (host)"} lines) (str/join "\n" lines))
        (is (some #{"  lock deploy-t-peirce taken"} lines) (str/join "\n" lines))
        (is (re-matches #"✓ t-peirce succeeded in .*" (last lines)) (str/join "\n" lines))))
    (testing "a busy machine is refused with who holds it and what to do"
      (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r1")})
      (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] human) :env as-agent)]
        (is (= 75 exit))
        (is (= ["✗ t-peirce is busy" "    holder    t3 thread-9 (agent)"] (take 2 (rest lines))) (str/join "\n" lines))
        (is (= "→ deploy switch t-peirce --wait" (last lines)))))))

(deftest draws-for-a-person-at-a-terminal
  (let [{:keys [w]} (swamp-world)
        status #(:out (world/deploy w ["status"] :env (merge as-agent %) :tty? true))]
    (testing "a terminal gets the human format in colour"
      (let [out (status {"TERM" "xterm"})]
        (is (str/includes? out "Run 'deploy history <target>'") out)
        (is (escapes? out) out)))
    (testing "NO_COLOR and TERM=dumb take the colour away, TERM=dumb the symbols too"
      (is (not (escapes? (status {"TERM" "xterm" "NO_COLOR" "1"}))))
      (is (not (escapes? (status {"TERM" "xterm" "NO_COLOR" " "}))) "any NO_COLOR but an empty one")
      (let [out (status {"TERM" "dumb"})]
        (is (not (escapes? out)) out)
        (is (str/includes? out "Run 'deploy history <target>'") out)))
    (testing "--format plain keeps the plain format at a terminal"
      (is (str/includes? (:out (world/deploy w ["status" "--format" "plain"] :env as-agent :tty? true)) "machine   t-peirce")))))

(defn- query-pids
  "Returns the pid of each run record query of world `w` that the fake Swamp made wait."
  [w]
  (let [f (fs/path w "query-pids")] (if (fs/exists? f) (str/split-lines (slurp (str f))) [])))

(defn- start-human
  "Starts the command `args` in world `w` in the human format, as an agent, its output going to
  `$W/cli-out` and `$W/cli-err` as it comes."
  [w args & opts]
  (apply world/start w (into args ["--format" "human"]) :env as-agent :out-file (fs/path w "cli-out")
         :err-file (fs/path w "cli-err") opts))

(deftest draws-status-without-the-run-records-swamp-does-not-give-in-time
  (let [{:keys [w]} (swamp-world)]
    (world/swamp-put! w "t-peirce" "runs.json" [(history-run "20261201T100000Z-t-peirce-0001" "t-peirce" "switch" "succeeded" "/a" "/b")])
    (spit (str (world/swamp-file w "t-peirce" "query-hangs")) "")
    (testing "the query is stopped at the end of its time, and status drawn from what the status method said"
      (let [{:keys [exit lines]} (world/deploy w ["status" "--format" "human"] :env as-agent :read-ms 1000)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= ["t-peirce  idle" "" "TARGET    LAST DEPLOY" "t-peirce  ✓ switch" "commit and age unavailable" ""
                "Run 'deploy history <target>' for earlier runs."]
               lines))
        (is (= 1 (count (query-pids w))))
        (is (not-any? world/alive? (query-pids w)) "the query has ended")))
    (testing "a SIGTERM goes on to the query, and the command ends without waiting out its time"
      (fs/delete (fs/path w "query-pids"))
      (let [proc (start-human w ["status"] :read-ms 60000)]
        (is (wait-for #(seq (query-pids w))))
        (kill! "TERM" proc)
        (let [{:keys [exit]} (finish-within proc 20000)
              [pid] (query-pids w)]
          (is (= 143 exit) (str (printed w :out) (printed w :err)))
          (is (some #{[pid "TERM"]} (world/swamp-signals w)) "the query had the SIGTERM")
          (is (not (world/alive? pid)) "the query has ended")
          (is (str/includes? (printed w :out) "commit and age unavailable") (printed w :out)))))))

(deftest draws-a-machine-a-signal-cut-short-as-unread
  (let [{:keys [w]} (swamp-world)]
    (hold-both-statuses! w)
    (let [proc (start-human w ["status"])]
      (is (wait-for #(both-statuses-held? w)))
      (doseq [n [1 2]]
        (kill! "TERM" proc)
        (is (wait-for #(every? (fn [d] (= n (count (signals-to w d)))) both)) (str "Swamp had SIGTERM " n)))
      (let [{:keys [exit]} (finish-within proc 20000)]
        (is (= 143 exit) (str (printed w :out) (printed w :err)))
        (is (= ["MACHINE   STATE     LAST DEPLOY" "t-peirce  ? unread  -" "t-quine   ? unread  -" "commit and age unavailable" ""
                "2 machines: 2 unread"]
               (str/split-lines (printed w :out))))))))

(deftest says-each-machine-then-how-its-status-was-cut-short
  (let [{:keys [w]} (swamp-world)]
    (hold-both-statuses! w)
    (let [proc (start-as :terminal w ["status"])]
      (is (wait-for #(both-statuses-held? w)))
      (doseq [n [1 2]]
        (ctrl-c proc)
        (is (wait-for #(every? (fn [d] (= n (count (signals-to w d)))) both)) (str "Swamp had Ctrl-C " n)))
      (let [{:keys [exit]} (finish-within proc 20000)
            lines (out-lines w)]
        (is (= 130 exit) (str/join "\n" lines))
        (is (= ["machine   t-peirce" "interrupt status of t-peirce may have completed; check deploy status t-peirce"
                "machine   t-quine" "interrupt status of t-quine may have completed; check deploy status t-quine"]
               (filter #(re-find #"^machine |^interrupt status " %) lines))
            "on one stream, each machine's notice follows its block")))))

(deftest reads-history-from-the-stored-runs
  (let [{:keys [w new]} (swamp-world)
        first-run (history-run "20261201T090000Z-t-peirce-0001" "t-peirce" "switch" "succeeded" "/a" "/b")
        second-run (assoc (history-run "20261201T100000Z-t-peirce-0002" "t-peirce" "switch" "succeeded" "/b" "/c")
                          :checks {:rebootPending true :incomplete ["stoppedUnits"]})
        guest-run (history-run "20261201T093000Z-g-0003" "g" "switch" "failed" "/x" "/y")]
    (world/definitions! w "t-dewey")
    (world/targets! w [(world/host-target "t-peirce" new) (world/host-target "g" new :kind "guest" :machine "t-peirce")])
    ;; As the sweep imports runs: stored by Swamp, with no method that writes a report.
    (world/swamp-put! w "t-peirce" "runs.json" [(assoc first-run :outcome "unknown") first-run guest-run second-run])
    (testing "history of a machine has each run Swamp stored there, its guests' too, once, as its newest version has it"
      (let [{:keys [exit lines]} (world/deploy w ["history" "t-peirce"] :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= [["20261201T100000Z-t-peirce-0002" "succeeded"] ["20261201T093000Z-g-0003" "failed"]
                ["20261201T090000Z-t-peirce-0001" "succeeded"]]
               (map vector (keep #(second (re-matches #"run +(\S+)" %)) lines)
                    (keep #(second (re-matches #"outcome +(\S+)" %)) lines)))
            (str/join "\n" lines)))
      (let [{:keys [lines]} (world/deploy w ["history" "t-peirce" "--format" "human"] :env as-agent)]
        (is (= 3 (count (filter #(re-find #"(t-peirce-000[12]|g-0003)$" %) lines))) (str/join "\n" lines)))
      (is (not-any? #(str/includes? % "report get") (world/log-lines w)) "no report is read"))
    (testing "history of a guest has only that guest's runs"
      (let [{:keys [exit lines]} (world/deploy w ["history" "g"] :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= ["20261201T093000Z-g-0003"] (keep #(second (re-matches #"run +(\S+)" %)) lines)) (str/join "\n" lines))))
    (testing "a run is found while another machine cannot be read"
      (spit (str (world/swamp-file w "t-dewey" "query-fails")) "")
      (let [{:keys [exit lines]} (world/deploy w ["history" "20261201T100000Z-t-peirce-0002"] :env as-agent)]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= ["checks    unknown: stopped units" "reboot    needed for the new kernel"]
               (filter #(re-find #"^(checks|reboot) " %) lines))
            "its card says what the checks could not tell and a pending reboot")))
    (testing "a run no machine Swamp could read has is not found, and the machine it could not read is named"
      (let [{:keys [exit lines]} (world/deploy w ["history" "20261201T100000Z-t-peirce-ffff"] :env as-agent)]
        (is (= 1 exit))
        (is (= ["swamp     t-dewey: Failed to read data: boom"
                "error     no run 20261201T100000Z-t-peirce-ffff on any machine Swamp could read"]
               lines))))))

(deftest cuts-long-package-changes-to-the-terminal-unless-full
  (let [{:keys [w]} (swamp-world)
        id      "20261201T100000Z-t-peirce-0001"
        package "python3.13-some-very-long-package-name"
        run     (assoc (history-run id "t-peirce" "switch" "succeeded" "/a" "/b")
                       :changes [(str package ": 2026.11.24-unstable-abcdef → 2026.12.21-unstable-0123456789, 14.1 MiB")])
        row     (fn [lines] (some #(when (str/includes? % "python3") %) lines))]
    (world/swamp-put! w "t-peirce" "runs.json" [run])
    (testing "a person's table cuts them, to COLUMNS without a terminal"
      (let [{:keys [exit lines]} (world/deploy w ["history" id "--format" "human"] :env (assoc as-agent "COLUMNS" "60"))]
        (is (= 0 exit) (str/join "\n" lines))
        (is (= "python3.13-so…  2026.11.24-un…  →  2026.12.21-un…  +14.1 MiB" (row lines)))
        (is (= 60 (count (row lines))))))
    (testing "80 columns without a terminal or COLUMNS"
      (is (= "python3.13-some-very…  2026.11.24-unstable-…  →  2026.12.21-unstable…  +14.1 MiB"
             (row (:lines (world/deploy w ["history" id "--format" "human"] :env as-agent))))))
    (testing "--full shows them uncut"
      (is (= (str package "  2026.11.24-unstable-abcdef  →  2026.12.21-unstable-0123456789  +14.1 MiB")
             (row (:lines (world/deploy w ["history" id "--format" "human" "--full"] :env (assoc as-agent "COLUMNS" "60")))))))
    (testing "the plain format is never cut"
      (is (= (str "changes   " package ": 2026.11.24-unstable-abcdef → 2026.12.21-unstable-0123456789, 14.1 MiB")
             (some #(when (str/includes? % "python3") %) (:lines (world/deploy w ["history" id] :env as-agent))))))
    (testing "help names --full"
      (is (str/includes? (:out (world/deploy w ["--help"])) "--full")))))

(deftest takes-options-anywhere-on-the-command-line
  (testing "an option after the targets counts"
    (let [{:keys [w]} (world-with)
          {:keys [exit lines]} (world/deploy w ["--direct" "dry-activate" "t-peirce" "--reason" "swamp is down"] :env as-agent)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (nil? (line lines "refused")) (str/join "\n" lines))
      (is (= "no Swamp lock, no Swamp record" (line lines "DIRECT")) (str/join "\n" lines))))
  (testing "a value option takes the next argument as it is, however it looks"
    (doseq [[args reason] [[["--reason" "--help"] "--help"] [["--reason=--x"] "--x"] [["--reason" "--"] "--"]]]
      (let [{:keys [w]} (world-with)
            {:keys [exit out]} (world/deploy w (into ["switch" "--direct" "t-peirce"] args) :env as-agent)]
        (is (= 0 exit) out)
        (is (= reason (:reason (record-of w out))) out))))
  (testing "a reason that looks like an option reaches the engine Swamp runs"
    (let [{:keys [w]} (swamp-world)
          {:keys [exit out]} (world/deploy w ["switch" "t-peirce" "--reason=--help"] :env as-agent)]
      (is (= 0 exit) out)
      (is (= ["--help"] (map :reason (world/swamp-get w "t-peirce" "runs.json"))) out)))
  (testing "all after -- are targets"
    (let [{:keys [w]} (swamp-world)]
      (is (= {:exit 1 :lines ["error     unknown target --direct; known: t-peirce"]}
             (select-keys (world/deploy w ["history" "--" "--direct"] :env as-agent) [:exit :lines])))
      (is (= {:exit 1 :lines ["error     history takes at most one target"]}
             (select-keys (world/deploy w ["history" "--format" "plain" "--" "--format=human" "t-peirce"] :env as-agent)
                          [:exit :lines])))
      (is (= {:exit 1 :lines ["error     history takes at most one target"]}
             (select-keys (world/deploy w ["history" "t-peirce" "--" "--wait=bogus"] :env as-agent) [:exit :lines])))
      (is (empty? (method-calls w)))))
  (testing "an unknown option is refused"
    (let [{:keys [w]} (swamp-world)]
      (is (= {:exit 1 :lines ["error     unknown option -dash; run deploy --help"]}
             (select-keys (world/deploy w ["history" "t-peirce" "-dash"] :env as-agent) [:exit :lines])))
      (is (= {:exit 1 :lines ["error     --reason needs a value"]}
             (select-keys (world/deploy w ["release" "t-peirce" "--reason"] :env as-agent) [:exit :lines])))))
  (testing "the command a refusal says to run next runs"
    (let [{:keys [w]} (swamp-world)
          argv #(-> (str/replace % #"^(if Swamp is broken: )?deploy " "") (str/replace "\"...\"" "checked") (str/split #" "))]
      (spit (str (fs/path w "swamp-broken")) "")
      (let [hint (line (:lines (world/deploy w ["switch" "t-peirce"] :env as-agent)) "next")
            {:keys [exit lines]} (world/deploy w (argv hint) :env as-agent)]
        (is (= ["switch" "t-peirce" "--direct" "--reason" "checked"] (argv hint)))
        (is (= 0 exit) (str/join "\n" lines))
        (is (= "no Swamp lock, no Swamp record" (line lines "DIRECT")) (str/join "\n" lines)))
      (fs/delete (fs/path w "swamp-broken"))
      (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r1")})
      (let [hint (line (:lines (world/deploy w ["switch" "t-peirce"] :env as-agent)) "next")
            {:keys [exit lines]} (world/deploy w (argv hint) :env as-agent)]
        (is (= ["switch" "t-peirce" "--wait"] (argv hint)))
        (is (= 0 exit) (str/join "\n" lines))
        (is (= "t-peirce, run r1; waiting for it" (line lines "busy")) (str/join "\n" lines))))))

(def ^:private from-source
  "The environment of a deploy by an agent that runs from source, which needs to be told its engine."
  (assoc as-agent "DEPLOY_PROGRAM" (System/getenv "DEPLOY")))

(defn- connections-after
  "Returns the SSH connections of world `w` after the first `n`, without the host and control directory."
  [w n]
  (mapv #(select-keys % [:batch :master :tty]) (drop n (world/ssh-calls w))))

(defn- connect-files
  "Returns the connect files in world `w`'s runtime directory, each read as JSON with its pid."
  [w]
  (vec (for [f (sort (fs/glob (fs/path w "runtime" "nixcfg-deploy") "connect-*.json"))]
         (assoc (json/parse-string (slurp (str f)) true)
                :pid (parse-long (second (re-find #"connect-(\d+)\.json$" (str f))))))))

(deftest refuses-a-machine-it-cannot-reach-before-taking-its-lock
  (doseq [[label opts why] [["at a terminal, nobody touches the key" [:tty? true :stdin? true] "no answer within 2 s"]
                            ["without a terminal, SSH cannot ask" [] "ssh exited 255"]]]
    (testing label
      (let [{:keys [w old]} (swamp-world)
            _    (world/needs-touch! w "t-peirce")
            proc (apply world/start w ["switch" "t-peirce"] :env from-source :auth-ms 2000 opts)
            {:keys [exit out]} (finish-within proc 30000)
            lines (str/split-lines (str/replace (str out) "\r" ""))]
        (is (= 1 exit) out)
        (is (= "t-peirce as root@t-peirce" (line lines "connect")) out)
        (is (str/includes? out (str "could not reach t-peirce: " why)) out)
        (is (empty? (method-calls w)) "no Swamp run, so no lock and no run")
        (is (not (built? w)))
        (is (nil? (world/swamp-get w "t-peirce" "inflight.json")))
        (is (= [old old] (systems-of w "t-peirce")))
        (is (= [{:batch "no" :master "yes" :tty (if (seq opts) "yes" "no")}] (connections-after w 0))
            "only the connection that may ask was tried")
        (is (= [] (connect-files w)) "the connect file is gone")))))

(def ^:private term-on-connect-file
  "Code that makes `deploy` send itself SIGTERM as soon as its connect file is in place, and wait for
  the end."
  (str "(alter-var-root #'babashka.fs/move"
       "  (fn [move] (fn [src dst & opts] (let [moved (apply move src dst opts)]"
       "    (when (re-find #\"connect-\\d+\\.json$\" (str dst))"
       "      (babashka.process/shell \"kill\" \"-TERM\" (str (.pid (java.lang.ProcessHandle/current))))"
       "      (Thread/sleep 1000))"
       "    moved))))"))

(deftest a-signal-as-the-connect-file-appears-removes-it
  (let [{:keys [w]} (swamp-world)
        _    (world/needs-touch! w "t-peirce")
        proc (world/start w ["switch" "t-peirce"] :env from-source :auth-ms 20000 :prelude term-on-connect-file)
        {:keys [exit out err]} (finish-within proc 30000)]
    (is (= 143 exit) (str out err))
    (is (empty? (world/ssh-calls w)) "it ended before it connected")
    (is (= [] (connect-files w)))))

(deftest asks-at-the-terminal-first-and-never-in-the-background
  (let [{:keys [w new]} (swamp-world)
        _    (world/needs-touch! w "t-peirce")
        proc (world/start w ["switch" "t-peirce"] :env from-source :auth-ms 20000 :tty? true :stdin? true)]
    (is (wait-for #(seq (world/ssh-calls w))))
    (is (empty? (method-calls w)) "Swamp waits for the touch")
    (let [[c :as cs] (connect-files w)]
      (is (= [{:machine "t-peirce" :alias "t-peirce" :by "t3 thread-1" :action "switch"}]
             (map #(select-keys % [:machine :alias :by :action]) cs))
          "a connect file names the machine that asks while it asks")
      (is (some? (java.time.Instant/parse (:since c))))
      (is (fs/exists? (fs/path "/proc" (str (:pid c)))) "it names a live process"))
    (doto ^java.io.OutputStream (:in proc) (.write (.getBytes "\n")) (.flush))
    (let [{:keys [exit out]} (finish-within proc 30000)
          [opened & later] (world/ssh-calls w)]
      (is (= 0 exit) out)
      (is (str/includes? out "Confirm user presence for key of t-peirce") "SSH asked at the terminal")
      (is (= ["succeeded"] (map :outcome (world/swamp-runs w "t-peirce"))))
      (is (= [new new] (systems-of w "t-peirce")))
      (is (= {:batch "no" :master "yes" :tty "yes"} (select-keys opened [:batch :master :tty])))
      (is (seq later))
      (is (every? #(= {:batch "yes" :tty "no"} (select-keys % [:batch :tty])) later)
          "every later connection is in batch mode, with no terminal to ask at")
      (is (every? #(= (:dir opened) (:dir %)) later) "the engine uses the connection opened at the terminal")
      (is (= ["0"] (map #(nth % 5) (world/swamp-groups w))) "Swamp runs with no controlling terminal")
      (is (not (fs/exists? (:dir opened))) "the connection is closed when the deploy ends")
      (is (= [] (connect-files w)) "the connect file is gone once the connection opened"))))

(deftest authenticates-once-per-deploy
  (doseq [[label make args machine]
          [["a host switch through Swamp" #(:w (swamp-world)) ["switch" "t-peirce"] "t-peirce"]
           ["a direct host switch" #(:w (world-with)) (into ["switch" "t-peirce"] direct) "t-peirce"]
           ["a direct switch that fails its checks" #(:w (world-with :new-opts {:exit 3})) (into ["switch" "t-peirce"] direct) "t-peirce"]
           ["a diff" #(:w (world-with)) ["diff" "t-peirce"] "t-peirce"]
           ["a guest switch on its VM host" #(:w (guest-world)) (into ["switch" "g"] direct) "t-dewey"]]]
    (testing label
      (let [w     (make)
            {:keys [out]} (world/deploy w args :env as-agent)
            calls (filter #(= machine (:host %)) (world/ssh-calls w))
            [opened] calls]
        (is (seq (rest calls)) out)
        (is (= ["yes"] (keep #(when (= "new" (:via %)) (:master %)) calls))
            "one connection authenticates, the one opened first; copy, activation and checks go through it")
        (is (= {:master "yes" :via "new"} (select-keys opened [:master :via])))
        (is (every? #(= (:dir opened) (:dir %)) calls))
        (is (not (fs/exists? (:dir opened))) "it is closed when the deploy ends")))))

(defn- shell-settings
  "Returns `env` with the shell settings a caller's shell can pass on: errexit and noglob, a startup
  file that marks in world `w` when the shell that closes connections reads it, and an exported `rm`
  that refuses `-rf`."
  [w env]
  (let [startup (str (fs/path w "bash-env"))]
    (spit startup (str "case \"$BASH_EXECUTION_STRING\" in *cm-*) touch " w "/close-read-bash-env;; esac\n"))
    (assoc env "SHELLOPTS" "errexit:noglob" "BASH_ENV" startup
           "BASH_FUNC_rm%%" "() {  case \"$1\" in -rf) return 1;; esac; command rm \"$@\"\n}")))

(deftest closes-the-connection-when-swamp-ends-after-the-command
  (doseq [[label settings] [["" (fn [_ env] env)] [", whatever shell settings its caller had" shell-settings]]]
    (testing (str "Swamp's wrapper closes the connection once Swamp ends" label)
      (let [{:keys [w]} (swamp-world :new-opts {:hold? true})
            proc (world/start w ["switch" "t-peirce"] :env (settings w as-agent) :tty? true :stdin? true)]
        (is (wait-for #(fs/exists? (fs/path w "started"))))
        (ctrl-c proc)
        (Thread/sleep 1500)
        (ctrl-c proc)
        (is (= 130 (:exit (finish-within proc 10000))))
        (let [dir (:dir (first (world/ssh-calls w)))]
          (is (= ["t-peirce"] (world/masters dir)) "Swamp still has the connection")
          (is (= "rwx------" (fs/posix->str (fs/posix-file-permissions dir))) "only this user can reach it")
          (spit (str (fs/path w "release")) "")
          (is (wait-for #(= ["succeeded"] (map :outcome (world/swamp-runs w "t-peirce")))))
          (is (wait-for #(not (fs/exists? dir))))
          (is (some #(and (= "exit" (:op %)) (contains? (:opts %) (str "ControlPath=" dir "/cm-t-peirce"))) (world/ssh-argv w))
              "it asked the master to exit, not only removed its socket")
          (is (not (fs/exists? (fs/path w "close-read-bash-env")))))))))

(defn- lose-connection
  "Runs the engine for Casey's target t-peirce at a terminal, attended, through a control connection that
  is gone `at` (`:before` or `:after` submission), with reconnect window `window-ms`. With `hang?`, every
  SSH after the loss hangs. Returns `{:result :ms :calls :dir}`: its result, with the lines of its output,
  how long it ran after the loss, the SSH it ran after the loss, and its control directory."
  [w at & {:keys [window-ms hang?]}]
  (let [dir (str (fs/create-temp-dir {:prefix "deploy-cm."}))
        cm  (fs/path dir "cm-t-peirce")]
    (spit (str cm) "")
    (when (= :before at) (spit (str (fs/path w "hold-copy")) ""))
    (let [proc (apply world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                                     "--run-id" "r1" "--by" "casey" "--revision" "{\"sha\":\"abc\"}" "--attended"]
                      :env {"DEPLOY_SSH_CONTROL_DIR" dir} :tty? true :stdin? true
                      (when window-ms [:window-ms window-ms]))]
      (is (wait-for #(or (fs/exists? (fs/path w "copy-held")) (fs/exists? (fs/path w "started")))))
      (let [n     (count (world/ssh-calls w))
            start (System/currentTimeMillis)]
        (fs/delete cm)
        (when hang? (spit (str (fs/path w "hang-t-peirce")) ""))
        (spit (str (fs/path w "release-copy")) "")
        (spit (str (fs/path w "release")) "")
        (let [result (finish-within proc 60000)]
          {:result (assoc result :lines (filter #(str/starts-with? % "{") (str/split-lines (str/replace (str (:out result)) "\r" ""))))
           :ms     (- (System/currentTimeMillis) start)
           :calls  (mapv #(select-keys % [:batch :master :tty :via]) (drop n (world/ssh-calls w)))
           :dir    dir})))))

(def ^:private reopened
  "The SSH that opens a lost control connection again: one that cannot ask."
  {:batch "yes" :master "auto" :tty "no" :via "new"})

(deftest opens-a-lost-connection-again-where-ssh-need-not-ask
  (doseq [[label at hold-opts] [["before submission" :before {}] ["after submission" :after {:hold? true}]]]
    (testing label
      (let [{:keys [w new]} (world-with :new-opts hold-opts :target {:approval "casey"})
            {:keys [result calls dir]} (lose-connection w at)
            [disposition _ record exit] (answer result)]
        (is (= [0 "succeeded" "succeeded"] [exit disposition (:outcome record)]) (:out result))
        (is (= [new new] (systems-of w "t-peirce")))
        (is (= [reopened] (filter #(= "new" (:via %)) calls))
            "one connection authenticates again, in batch mode and with no terminal")
        (is (every? #(= {:batch "yes" :tty "no"} (select-keys % [:batch :tty])) calls))
        (is (= ["t-peirce"] (world/masters dir)) "at the same control path, which the run closes at its end")))))

(deftest fails-at-the-window-end-when-a-lost-connection-cannot-open-again-without-asking
  (doseq [[label at hold-opts outcome error]
          [["before submission" :before {} "failed-before-activation" "Permission denied"]
           ["after submission" :after {:hold? true} "unknown" "lost t-peirce"]]]
    (testing label
      (let [{:keys [w]} (world-with :new-opts hold-opts :target {:approval "casey"})
            _ (world/needs-touch! w "t-peirce")
            {:keys [result ms calls dir]} (lose-connection w at :window-ms 3000)
            [disposition _ record exit] (answer result)]
        (is (= [1 outcome] [exit (:outcome record)]) (:out result))
        (is (#{"failed" "unknown"} disposition))
        (is (str/includes? (str (:error record)) error) (:error record))
        (is (< ms 15000) "it ends with the reconnect window")
        (is (seq calls))
        (is (every? #(= reopened %) calls) "each try is in batch mode, with no terminal, so SSH never asked")
        (is (= [] (world/masters dir)))))))

(deftest outcome-follows-whether-the-submission-reached-the-machine
  (testing "the connection is lost at submission, before the machine answered that call"
    (let [{:keys [w old]} (world-with :target {:approval "casey"})
          dir (str (fs/create-temp-dir {:prefix "deploy-cm."}))]
      (spit (str (fs/path dir "cm-t-peirce")) "")
      (world/needs-touch! w "t-peirce")
      (spit (str (fs/path w "submit-t-peirce")) "refuse")
      (let [result (finish-within (world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json"))
                                                  "--action" "switch" "--run-id" "r1" "--by" "casey"
                                                  "--revision" "{\"sha\":\"abc\"}" "--attended"]
                                               :env {"DEPLOY_SSH_CONTROL_DIR" dir} :window-ms 3000)
                                  30000)
            [_ _ record exit] (answer (assoc result :lines (str/split-lines (:out result))))]
        (is (= [1 "failed-before-activation"] [exit (:outcome record)]) (:out result))
        (is (str/includes? (:error record) "cannot reach t-peirce") (:error record))
        (is (nil? (unit-files w "t-peirce")))
        (is (= [old old] (systems-of w "t-peirce"))))))
  (testing "the reply is lost after the machine answered the call and got the submission"
    (let [{:keys [w]} (world-with)]
      (spit (str (fs/path w "submit-t-peirce")) "steal")
      (let [{:keys [exit]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
        (is (= 1 exit))
        (is (= "unknown" (:outcome (first (world/records w)))))))))

(deftest gives-up-at-the-deadline-when-the-connection-hangs-after-a-loss
  (let [{:keys [w old]} (world-with :target {:approval "casey"})
        {:keys [result ms]} (lose-connection w :before :window-ms 3000 :hang? true)
        [_ _ record exit] (answer result)]
    (is (= [1 "failed-before-activation"] [exit (:outcome record)]) (:out result))
    (is (< ms 10000) "a hanging try ends at the deadline, not after 25 s")
    (is (not (fs/exists? (fs/path w "activations"))))
    (is (= [old old] (systems-of w "t-peirce")))))

(def ^:private asks-nothing
  "The options of every SSH after the one that may ask."
  #{"BatchMode=yes" "PubkeyAcceptedAlgorithms=-sk-*" "HostbasedAcceptedAlgorithms=-sk-*" "KbdInteractiveAuthentication=no"
    "PasswordAuthentication=no" "ConnectTimeout=5"})

(defn- ping?
  "Returns whether SSH `call` is a ping that keeps a control connection in use: it goes only through one."
  [{:keys [opts]}]
  (and (contains? opts "ControlMaster=no") (contains? opts "ProxyCommand=false")))

(defn- asks-nothing? [{:keys [opts tty in askpass] :as call}]
  (and (every? opts asks-nothing) (some #(str/starts-with? % "ControlPath=") opts)
       (or (contains? opts "ControlMaster=auto") (ping? call))
       (= "no" tty) (#{"null" "pipe"} in) (= "never" askpass)))

(deftest every-ssh-but-the-first-asks-for-nothing
  (doseq [[label make args machine]
          [["a host switch through Swamp, at a terminal" #(:w (swamp-world :target {:approval "casey"})) ["switch" "t-peirce"] "t-peirce"]
           ["a guest rollback, direct" #(:w (guest-world)) (into ["rollback" "g"] direct) "t-dewey"]
           ["a diff" #(:w (world-with)) ["diff" "t-peirce"] "t-peirce"]]]
    (testing label
      (let [w     (make)
            _     (world/needs-touch! w machine)
            proc  (world/start w args :env from-source :tty? true :stdin? true)
            _     (is (wait-for #(seq (world/ssh-calls w))))
            _     (doto ^java.io.OutputStream (:in proc) (.write (.getBytes "\n")) (.flush))
            {:keys [exit out]} (finish-within proc 30000)
            ;; A control command names no machine; the ones the guest's VM host runs are not this run's.
            [first-ssh & later] (filter #(or (= machine (:host %)) (not= "-" (:op %))) (world/ssh-argv w))]
        (is (= 0 exit) out)
        (is (contains? (:opts first-ssh) "ControlMaster=yes"))
        (is (not (contains? (:opts first-ssh) "BatchMode=yes")) "the one SSH at the terminal may ask")
        (is (seq later))
        (is (every? asks-nothing? later) (pr-str (remove asks-nothing? later)))
        (is (some #(= "exit" (:op %)) later) "closing the connection asks for nothing either")))))

(deftest leaves-no-connection-once-the-command-is-terminated
  (doseq [[label opts started] [["during the build, before Swamp" {} "build-held"]
                                ["after Swamp took over" {:new-opts {:hold? true}} "started"]]]
    (testing label
      (let [{:keys [w]} (apply swamp-world (mapcat identity opts))
            _    (when (= "build-held" started) (spit (str (fs/path w "hold-build")) ""))
            ;; Longer than the engine's 2 s between looks at the unit, which keep it in use.
            proc (world/start w ["switch" "t-peirce"] :env from-source :persist-ms 5000)]
        (is (wait-for #(fs/exists? (fs/path w started))))
        (let [dir (:dir (first (world/ssh-calls w)))]
          (is (= ["t-peirce"] (world/masters dir)))
          (p/shell "kill" "-TERM" "--" (str "-" (.pid ^Process (:proc proc))))
          (is (some? (finish-within proc 10000)))
          (when (= "started" started)
            (spit (str (fs/path w "release")) "")
            (is (wait-for #(= ["succeeded"] (map :outcome (world/swamp-runs w "t-peirce"))))
                "Swamp finishes the deploy without the command"))
          (is (wait-for #(empty? (world/masters dir))) "the connection ends by itself once nothing uses it"))))))

(deftest cleans-up-when-terminated-before-its-end
  (testing "a direct deploy closes its connections"
    (let [{:keys [w]} (world-with)
          _    (spit (str (fs/path w "hold-copy")) "")
          proc (world/start w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (wait-for #(fs/exists? (fs/path w "copy-held"))))
      (let [dir (:dir (first (world/ssh-calls w)))]
        (is (fs/exists? dir))
        (p/shell "kill" "-TERM" (str (.pid ^Process (:proc proc))))
        (is (some? (finish-within proc 10000)))
        (is (not (fs/exists? dir))))))
  (testing "an engine removes its pid file"
    (let [{:keys [w]} (world-with)
          _    (spit (str (fs/path w "hold-copy")) "")
          proc (world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                               "--run-id" "r3" "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"])]
      (is (wait-for #(fs/exists? (fs/path w "copy-held"))))
      (is (fs/exists? (pid-file w "r3")))
      (p/shell "kill" "-TERM" (str (.pid ^Process (:proc proc))))
      (is (some? (finish-within proc 10000)))
      (is (not (fs/exists? (pid-file w "r3")))))))

(deftest passes-casey-s-approval-to-the-engine-not-the-connection
  (let [{:keys [w new]} (swamp-world :target {:approval "casey"})
        _    (spit (str (fs/path w "hold-input")) "")
        proc (world/start w ["switch" "t-peirce"] :env from-source :tty? true :stdin? true)]
    (is (wait-for #(fs/exists? (fs/path w "input-held"))))
    (let [dir (:dir (first (world/ssh-calls w)))]
      (run! fs/delete (fs/glob dir "cm-*"))
      (spit (str (fs/path w "release-input")) "")
      (let [{:keys [exit out]} (finish-within proc 30000)]
        (is (= 0 exit) out)
        (is (= ["succeeded"] (map :outcome (world/swamp-runs w "t-peirce"))))
        (is (= [new new] (systems-of w "t-peirce")))))))

(defn- sessions
  "Returns the SSH sessions open now through the control connections in `dir`, as the fake ssh marks them."
  [dir]
  (set (filter #(re-matches #"\.s-.+\.\d+" %) (map (comp str fs/file-name) (fs/list-dir dir)))))

(deftest keeps-the-connection-in-use-with-short-pings-that-can-only-go-through-it
  (let [{:keys [w new]} (world-with)
        _    (spit (str (fs/path w "hold-build")) "")
        proc (world/start w (into ["switch" "t-peirce"] direct) :env as-agent :persist-ms 1000 :ping-ms 300)]
    (is (wait-for #(fs/exists? (fs/path w "build-held"))))
    (let [dir   (:dir (first (world/ssh-calls w)))
          early (sessions dir)]
      (Thread/sleep 3000)
      (is (= ["t-peirce"] (world/masters dir)) "the connection outlives its idle time while the build runs")
      (is (not-any? early (sessions dir)) "no session through it lasts")
      (let [pings (filter ping? (world/ssh-argv w))]
        (is (<= 3 (count pings)) (pr-str pings))
        (is (every? asks-nothing? pings) (pr-str (remove asks-nothing? pings))))
      (testing "once the connection is gone, a ping fails and connects nothing"
        (let [n (count (world/ssh-calls w))
              m (count (filter ping? (world/ssh-argv w)))]
          (run! fs/delete (fs/glob dir "cm-*"))
          (Thread/sleep 1500)
          (is (< m (count (filter ping? (world/ssh-argv w)))) "it went on pinging")
          (is (= [] (world/masters dir)) "no ping opened a connection")
          (is (= n (count (world/ssh-calls w))) "no ping reached the machine")))
      (spit (str (fs/path w "release-build")) "")
      (let [{:keys [exit out]} (finish-within proc 30000)]
        (is (= 0 exit) out)
        (is (= [new new] (systems-of w "t-peirce")) "the engine opened the connection again in batch mode")))))

(deftest ends-each-ping-at-its-deadline-even-once-the-command-is-gone
  (let [{:keys [w]} (world-with)
        _      (spit (str (fs/path w "hold-build")) "")
        proc   (world/start w (into ["switch" "t-peirce"] direct) :env as-agent :persist-ms 1000 :ping-ms 300)
        pinging #(seq (filter (fn [c] (str/includes? c "ControlMaster=no")) (world/live-commands w)))]
    (is (wait-for #(fs/exists? (fs/path w "build-held"))))
    (spit (str (fs/path w "hang-t-peirce")) "")
    (is (wait-for pinging) "a ping hangs")
    (p/shell "kill" "-KILL" "--" (str "-" (.pid ^Process (:proc proc))))
    (is (some? (finish-within proc 10000)))
    (let [start (System/currentTimeMillis)]
      (is (wait-for #(not (pinging))))
      (is (< (- (System/currentTimeMillis) start) 8000) "the ping ends at its own deadline, without the command"))))

(defn- unattended-casey-commands
  "Returns each engine command of world `w` that may touch Casey's run r1 on t-peirce, with `extra`
  arguments, as `[label args]`."
  [w extra]
  [["engine" (concat ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch" "--run-id" "r2"
                      "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"] extra)]
   ["collect" (concat ["collect" "t-peirce" "--record-only" "--run-id" "r1"] extra)]
   ["engine-clear" (concat ["engine-clear" "--machine" "t-peirce" "--run-id" "r1" "--approval" "casey"] extra)]
   ["engine-fence" (concat ["engine-fence" "--machine" "t-peirce" "--run-id" "r2" "--approval" "casey"] extra)]])

(deftest stays-unattended-at-a-terminal-when-told-so
  (let [{:keys [w]} (world-with :target {:approval "casey"})
        desc (activation w "switch" "t-peirce" "r1")]
    (world/unit! w "t-peirce" desc :done 0)
    (doseq [[label args] (unattended-casey-commands w ["--unattended"])]
      (testing (str label " --unattended, at a terminal")
        (let [result (world/deploy w args :env {"DEPLOY_BY" "casey"} :tty? true)]
          (is (= ["needs-casey" 2] ((juxt first last) (answer result))) (:out result)))))
    (is (not-any? #(str/starts-with? % "ssh ") (world/log-lines w)))
    (is (= [desc "done"] (unit-files w "t-peirce")))
    (is (= [] (fenced-runs w)))
    (is (= [] (world/records w)))
    (testing "told both, it refuses the command line and connects to nothing"
      (doseq [[label args] (unattended-casey-commands w ["--attended" "--unattended"])]
        (let [result (world/deploy w args :env {"DEPLOY_BY" "casey"})]
          (is (= "failed" (first (answer result))) label)
          (is (str/includes? (:out result) "--attended or --unattended, not both") (:out result))))
      (is (not-any? #(str/starts-with? % "ssh ") (world/log-lines w))))))

(defn- refused-then-hung-close
  "Starts the engine for t-peirce, unshared, with `opts`, where the machine drops the submission before it
  answers, and the close of the connection before the next try hangs. Waits until it hangs. Returns the
  process."
  [w & opts]
  (spit (str (fs/path w "submit-t-peirce")) "refuse")
  (spit (str (fs/path w "hang-exit")) "")
  (let [proc (apply world/start w ["engine" "--target-json" (str (fs/path w "targets" "t-peirce.json")) "--action" "switch"
                                   "--run-id" "r1" "--by" "t3 thread-2" "--revision" "{\"sha\":\"abc\"}"]
                    :env as-agent opts)]
    (is (wait-for #(fs/exists? (fs/path w "exit-hung"))))
    proc))

(defn- hung-close-ms
  "Returns how long the hung close of [[refused-then-hung-close]] ran, once it ended, or nil."
  [w]
  (when (wait-for #(fs/exists? (fs/path w "exit-ended")))
    (let [at #(parse-long (str/trim (slurp (str (fs/path w %)))))]
      (- (at "exit-ended") (at "exit-hung")))))

(deftest ends-the-close-before-a-retry-at-the-call-s-deadline
  (let [{:keys [w old]} (world-with)
        proc   (refused-then-hung-close w :window-ms 1500)
        result (finish-within proc 30000)
        [_ _ record exit] (answer (assoc result :lines (str/split-lines (:out result))))]
    (is (< (hung-close-ms w) 3000) "the close ends with the submission's window, not 5 s later")
    (is (= [1 "failed-before-activation"] [exit (:outcome record)]) (:out result))
    (is (= [old old] (systems-of w "t-peirce")))))

(deftest ends-the-close-before-a-retry-on-ctrl-c
  (let [{:keys [w old]} (world-with)
        proc (refused-then-hung-close w)]
    (Thread/sleep 300)
    (p/shell "kill" "-INT" (str (.pid ^Process (:proc proc))))
    (let [result (finish-within proc 30000)
          [_ _ record exit] (answer (assoc result :lines (str/split-lines (:out result))))]
      (is (< (hung-close-ms w) 2000) "the Ctrl-C ends the close")
      (is (= [1 "failed-before-activation"] [exit (:outcome record)]) (:out result))
      (is (= [old old] (systems-of w "t-peirce"))))))

(deftest ends-a-hung-close-of-its-connections-within-5-s
  (doseq [[label settings] [["" (fn [_ env] env)] [", whatever shell settings its caller had" shell-settings]]]
    (testing (str "the hung close ends and the directory is removed" label)
      (let [{:keys [w]} (world-with)
            _   (spit (str (fs/path w "hang-exit")) "")
            {:keys [exit out]} (world/deploy w ["diff" "t-peirce"] :env (settings w as-agent))
            dir (:dir (first (world/ssh-calls w)))]
        (is (= 0 exit) out)
        (is (< 4000 (hung-close-ms w) 7000))
        (is (not (fs/exists? dir)))
        (is (not (fs/exists? (fs/path w "close-read-bash-env"))))))))

(defn- booted-again?
  "Returns whether run record `r` saw the machine on a new boot after it, as a reboot of `m` leaves it."
  [r m]
  (let [[before after] (map #(get-in r [:systems % :bootId]) [:before :after])]
    (and (= (str "boot-" m) before) (some? after) (not= before after))))

(deftest reboots-a-host-and-records-its-new-boot
  (let [{:keys [w old]} (world-with)
        {:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent)
        [record] (world/records w)]
    (is (= 0 exit) (str/join "\n" lines))
    (is (labelled? lines) (str/join "\n" lines))
    (is (nil? (line lines "revision")) "a reboot deploys no commit")
    (is (= {:action "reboot" :outcome "succeeded" :reached "done" :revision nil :error nil
            :checks {:newFailedUnits [] :stoppedUnits [] :badLoadStates [] :rebootPending false :incomplete []}}
           (select-keys record [:action :outcome :reached :revision :error :checks])))
    (is (booted-again? record "t-peirce") (pr-str (:systems record)))
    (is (= [old old] (systems-of w "t-peirce")))
    (is (not (fs/exists? (fs/path w "activations"))) "it activates nothing")
    (is (not (built? w)) "it builds nothing")))

(deftest boots-the-system-a-boot-made-the-default
  (let [{:keys [w new]} (world-with)]
    (fs/delete (fs/path w "m" "t-peirce" "profiles" "system"))
    (fs/create-sym-link (fs/path w "m" "t-peirce" "profiles" "system") new)
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent)
          [record] (world/records w)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= [new new] (systems-of w "t-peirce")))
      (is (= {:current new :profile new} (select-keys (get-in record [:systems :after]) [:current :profile])))
      (is (= ["hello: 1.0 → 1.1"] (:changes record))))))

(deftest fails-a-reboot-whose-new-boot-has-failed-units
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "m" "t-peirce" "on-boot"))
          (str "echo '" (world/units-json (assoc world/healthy "old.service" ["loaded" "failed" "failed"])) "' > $W/m/t-peirce/units.json\n"))
    (spit (str (fs/path w "m" "t-peirce" "units.json"))
          (world/units-json (assoc world/healthy "old.service" ["loaded" "failed" "failed"])))
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "new failed units: old.service" (line lines "error")) "a new boot is judged on its own")
      (is (= "failed" (:outcome record)))
      (is (booted-again? record "t-peirce")))))

(deftest fails-a-reboot-whose-new-boot-never-finishes-starting
  (doseq [state ["starting" "stopping"]]
    (testing (str "a new boot " state " at the bound")
      (let [{:keys [w]} (world-with)]
        (spit (str (fs/path w "m" "t-peirce" "on-boot"))
              (str "yes " state " | head -n 1000 > $W/m/t-peirce/system-states\n"))
        (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent :boot-ms 4000)
              [record] (world/records w)]
          (is (= 1 exit) (str/join "\n" lines))
          (is (= ["failed" (str "t-peirce runs a new boot that had not finished starting: " state)]
                 [(:outcome record) (:error record)]))
          (is (booted-again? record "t-peirce") (pr-str (:systems record))))))))

(deftest fails-a-reboot-when-an-activation-starts-during-its-checks
  (let [{:keys [w]} (world-with :new-opts {:hold? true})
        _      (spit (str (fs/path w "m" "t-peirce" "on-boot")) "touch $W/hold-units\n")
        reboot (world/start w (into ["reboot" "t-peirce"] direct) :env as-agent)]
    (while (and (not (fs/exists? (fs/path w "units-held"))) (.isAlive (:proc reboot))) (Thread/sleep 100))
    (let [switch (world/start w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (while (and (not (fs/exists? (fs/path w "started"))) (.isAlive (:proc switch))) (Thread/sleep 100))
      (spit (str (fs/path w "release-units")) "")
      (let [{:keys [exit out]} @reboot
            record (record-of w out)]
        (is (= 1 exit) out)
        (is (= ["failed" "an activation started on t-peirce during the reboot's checks"] [(:outcome record) (:error record)])))
      (spit (str (fs/path w "release")) "")
      (is (= 0 (:exit @switch)) (:out @switch)))))

(deftest leaves-nothing-on-the-machine-that-refuses-a-deploy-after-a-reboot-ends-unknown
  (let [{:keys [w]} (world-with)
        m (fs/path w "m" "t-peirce")]
    (spit (str (fs/path m "stays-down")) "")
    (is (= 1 (:exit (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent :reboot-ms 4000))))
    (fs/delete (fs/path m "stays-down"))
    (spit (str (fs/path w "down-t-peirce")) "0")
    (spit (str (fs/path m "boot_id")) "boot-t-peirce-2\n")
    (let [{:keys [exit lines]} (world/deploy w (into ["switch" "t-peirce"] direct) :env as-agent)]
      (is (= 0 exit) (str/join "\n" lines)))))

(deftest records-unknown-when-the-machine-does-not-come-back
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "m" "t-peirce" "stays-down")) "")
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent :reboot-ms 4000)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= ["unknown" "t-peirce did not come back on a new boot within 4 s"] [(:outcome record) (:error record)]))
      (is (= "boot-t-peirce" (get-in record [:systems :before :bootId]))))))

(deftest changes-nothing-when-the-machine-refuses-the-reboot
  (let [{:keys [w]} (world-with)]
    (spit (str (fs/path w "m" "t-peirce" "reboot-fails")) "")
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "failed-before-activation" (:outcome record)))
      (is (str/includes? (:error record) "Access denied") (:error record)))))

(deftest refuses-to-reboot-the-machine-it-runs-on
  (let [w   (world/create)
        old (world/system! w "old")]
    (world/machine! w world/local-host old)
    (world/targets! w [(world/host-target world/local-host old)])
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" world/local-host] direct) :env as-agent)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= (str world/local-host " cannot reboot itself: deploy runs there; reboot it by hand") (line lines "error")))
      (is (= (str "boot-" world/local-host) (str/trim (slurp (str (fs/path w "m" world/local-host "boot_id")))))))))

(deftest refuses-to-reboot-a-busy-or-held-machine
  (testing "an activation of another run on the machine"
    (let [{:keys [w]} (world-with)]
      (world/unit! w "t-peirce" "deploy switch t-peirce run r1 by casey via swamp" :running nil)
      (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent)]
        (is (= 75 exit) (str/join "\n" lines))
        (is (= "boot-t-peirce" (str/trim (slurp (str (fs/path w "m" "t-peirce" "boot_id")))))))))
  (testing "a deploy in flight, before anything runs"
    (let [{:keys [w]} (swamp-world)]
      (world/swamp-put! w "t-peirce" "inflight.json" {:run (in-flight "r1")})
      (let [{:keys [exit lines]} (world/deploy w ["reboot" "t-peirce"] :env as-agent)]
        (is (= 75 exit))
        (is (= "deploy reboot t-peirce --wait" (line lines "next")))
        (is (empty? (method-calls w))))))
  (testing "a held machine"
    (let [{:keys [w]} (swamp-world)]
      (world/swamp-put! w "t-peirce" "hold.json" {:hold {:reason "unknown" :run "r0" :since "2026-12-02T10:00:00Z" :note "lost t-peirce"}})
      (let [{:keys [exit lines]} (world/deploy w ["reboot" "t-peirce"] :env as-agent)]
        (is (= 75 exit))
        (is (= "deploy release t-peirce --reason \"...\"" (line lines "next")))
        (is (empty? (method-calls w)))))))

(deftest needs-casey-to-reboot-addams
  (let [{:keys [w]} (swamp-world :target {:approval "casey"})
        {:keys [exit lines]} (world/deploy w ["reboot" "t-peirce"] :env as-agent)]
    (is (= 2 exit))
    (is (= "t-peirce needs Casey" (line lines "refused")))
    (is (empty? (method-calls w)))))

(deftest reboots-through-the-machine-definition-and-shows-it-in-history
  (let [{:keys [w]} (swamp-world)
        {:keys [exit lines]} (world/deploy w ["reboot" "t-peirce"] :env as-agent)
        [run] (world/swamp-runs w "t-peirce")]
    (is (= 0 exit) (str/join "\n" lines))
    (is (= "deploy-t-peirce taken" (line lines "lock")))
    (is (= {:action "reboot" :outcome "succeeded" :path "swamp" :revision nil}
           (select-keys run [:action :outcome :path :revision])))
    (is (booted-again? run "t-peirce"))
    (is (nil? (world/swamp-get w "t-peirce" "inflight.json")))
    (let [{:keys [lines]} (world/deploy w ["history" "t-peirce"] :env as-agent)]
      (is (= ["reboot" "succeeded"] [(line lines "action") (line lines "outcome")])))))

(deftest restarts-a-guest-and-records-its-new-boot
  (let [{:keys [w state runner-b sys-b]} (guest-world)
        {:keys [exit lines]} (world/deploy w (into ["reboot" "g"] direct) :env as-agent)
        [record] (world/records w)
        [before after] (map #(get-in record [:systems % :guestBootId]) [:before :after])]
    (is (= 0 exit) (str/join "\n" lines))
    (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts"))))))
    (is (= {:action "reboot" :kind "guest" :outcome "succeeded" :revision nil}
           (select-keys record [:action :kind :outcome :revision])))
    (is (and (= "boot-vm-g" before) (str/starts-with? (str after) "boot-vm-g-")) (pr-str (:systems record)))
    (is (= [runner-b sys-b] (map #(str (fs/read-link (fs/path state %))) ["current" "toplevel"])) "the runner is left alone")))

(deftest fails-a-guest-restart-whose-boot-before-is-unread
  (let [{:keys [w]} (guest-world)]
    (fs/delete (fs/path w "m" "vm-g" "boot_id"))
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "g"] direct) :env as-agent :boot-ms 4000)
          [record] (world/records w)]
      (is (= ["restart g"] (str/split-lines (slurp (str (fs/path w "vm-starts"))))))
      (is (= 1 exit) (str/join "\n" lines))
      (is (= ["failed" "cannot tell that g runs a new boot: its boot id before the reboot is unknown"]
             [(:outcome record) (:error record)])))))

(deftest fails-a-guest-restart-whose-new-boot-never-finishes-starting
  (let [{:keys [w]} (guest-world)]
    (on-boot! w :states (repeat 1000 "starting"))
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "g"] direct) :env as-agent :boot-ms 4000)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= ["failed" "g runs a new boot that had not finished starting: starting"] [(:outcome record) (:error record)])))))

(deftest collects-a-reboot-whose-caller-died
  (let [{:keys [w]} (world-with)
        dir (fs/path w "state" "nixcfg-deploy" "direct")]
    (fs/create-dirs dir)
    (spit (str (fs/path dir "r1.json"))
          (json/generate-string (run-record {:id "r1" :target "t-peirce" :machine "t-peirce" :action "reboot" :reached "activate"})))
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= {:id "r1" :action "reboot" :outcome "unknown"} (select-keys (first (world/records w)) [:id :action :outcome]))))))

(deftest refuses-a-reboot-whose-boot-id-it-cannot-read
  (let [{:keys [w]} (world-with)
        boot-id (fs/path w "m" "t-peirce" "boot_id")]
    (fs/delete boot-id)
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent :reboot-ms 4000)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= ["failed-before-activation" "cannot read the boot id of t-peirce"] [(:outcome record) (:error record)]))
      (is (not (fs/exists? boot-id)) "nothing rebooted"))))

(deftest refuses-a-reboot-when-the-machine-booted-again-since-its-boot-id-was-read
  (let [{:keys [w]} (world-with)
        m (fs/path w "m" "t-peirce")]
    (spit (str (fs/path m "units-hook")) "rm $W/m/t-peirce/units-hook; echo boot-t-peirce-2 > $W/m/t-peirce/boot_id\n")
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent :reboot-ms 4000)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= ["failed-before-activation" "t-peirce booted again since its boot id boot-t-peirce was read; nothing was rebooted"]
             [(:outcome record) (:error record)]))
      (is (= "boot-t-peirce-2" (str/trim (slurp (str (fs/path m "boot_id"))))) "nothing rebooted"))))

(deftest fails-a-reboot-whose-machine-boots-again-before-its-checks
  (let [{:keys [w]} (world-with)
        m (fs/path w "m" "t-peirce")]
    (spit (str (fs/path w "hook")) (str "case \"$1\" in *list-units*) rm $W/m/t-peirce/call-hook; echo boot-t-peirce-C > $W/m/t-peirce/boot_id\n"
                                        "  printf 'starting\\nstarting\\n' > $W/m/t-peirce/system-states;; esac\n"))
    (spit (str (fs/path m "on-boot")) "cp $W/hook $W/m/t-peirce/call-hook\n")
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "t-peirce"] direct) :env as-agent)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "failed" (:outcome record)))
      (is (re-matches #"t-peirce booted again during the reboot's checks: boot-t-peirce-\d+ gave way to boot-t-peirce-C" (str (:error record)))
          (:error record))
      (is (= "boot-t-peirce-C" (get-in record [:systems :after :bootId]))))))

(deftest a-guest-reboot-whose-new-boot-units-cannot-be-read-ends-unknown
  (let [{:keys [w]} (guest-world)]
    (on-boot! w :states (repeat 1000 "degraded"))
    (spit (str (fs/path w "m" "vm-g" "on-boot")) "touch $W/m/vm-g/units-fail\n" :append true)
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "g"] direct) :env as-agent :settle-ms 4000 :boot-ms 4000)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= ["unknown" "cannot read the units of g's new boot"] [(:outcome record) (:error record)])))))

(deftest collecting-a-reboot-keeps-the-new-boot-id-it-saw
  (let [{:keys [w]} (world-with)
        dir (fs/path w "state" "nixcfg-deploy" "direct")]
    (fs/create-dirs dir)
    (spit (str (fs/path w "m" "t-peirce" "boot_id")) "boot-t-peirce-2\n")
    (spit (str (fs/path dir "r1.json"))
          (json/generate-string (run-record {:id "r1" :target "t-peirce" :machine "t-peirce" :action "reboot" :reached "verify"
                                             :systems {:before {:bootId "boot-t-peirce"} :after {:bootId "boot-t-peirce-2"}}})))
    (let [{:keys [exit lines]} (world/deploy w ["--direct" "collect" "t-peirce"] :env as-agent)
          [record] (world/records w)]
      (is (= 0 exit) (str/join "\n" lines))
      (is (= ["unknown" {:before {:bootId "boot-t-peirce"} :after {:bootId "boot-t-peirce-2"}}]
             [(:outcome record) (:systems record)])))))

(deftest fails-a-guest-reboot-whose-service-is-down-after-it
  (let [{:keys [w]} (guest-world)]
    (spit (str (fs/path w "m" "vm-g" "on-boot")) "touch $W/m/t-dewey/vm-down\n")
    (let [{:keys [exit lines]} (world/deploy w (into ["reboot" "g"] direct) :env as-agent :settle-ms 4000 :boot-ms 4000)
          [record] (world/records w)]
      (is (= 1 exit) (str/join "\n" lines))
      (is (= "failed" (:outcome record)))
      (is (some #{"verify    guest service is inactive, expected active"} lines) (str/join "\n" lines)))))
