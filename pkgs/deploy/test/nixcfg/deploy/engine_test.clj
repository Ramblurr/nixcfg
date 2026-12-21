(ns nixcfg.deploy.engine-test
  (:require
   [babashka.fs :as fs]
   [babashka.process :as p]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [nixcfg.deploy.engine :as engine]
   [nixcfg.deploy.remote :as remote]))

(defn- units [m] (update-vals m (fn [[load active sub]] {:load load :active active :sub sub})))

(defn- checks [before after switch-lines sockets]
  (engine/unit-checks before after (engine/left-stopped switch-lines) sockets))

(def running ["loaded" "active" "running"])

(deftest flags-only-what-the-change-broke
  (let [before (units {"a.service" running "b.service" ["loaded" "failed" "failed"] "c.service" running})]
    (is (= {:newFailedUnits ["c.service"] :stoppedUnits [] :badLoadStates []}
           (checks before (units {"a.service" running "b.service" ["loaded" "failed" "failed"]
                                  "c.service" ["loaded" "failed" "failed"]})
                   [] [])))))

(deftest flags-a-unit-file-that-turned-bad
  (is (= {:newFailedUnits [] :stoppedUnits [] :badLoadStates ["user@3007.service"]}
         (checks (units {"user@3007.service" running})
                 (units {"user@3007.service" ["bad-setting" "active" "running"]})
                 [] [])))
  (testing "a unit already bad before is not flagged again"
    (is (= [] (:badLoadStates (checks (units {"x.service" ["error" "inactive" "dead"]})
                                      (units {"x.service" ["error" "inactive" "dead"]})
                                      [] []))))))

(deftest flags-units-the-switch-stopped-and-left-stopped
  (let [before (units {"user@3007.service" running "web.service" running})]
    (is (= ["user@3007.service"]
           (:stoppedUnits (checks before
                                  (units {"user@3007.service" ["loaded" "inactive" "dead"]
                                          "web.service" running})
                                  ["stopping the following units: user@3007.service, web.service"
                                   "starting the following units: web.service"]
                                  []))))
    (testing "removed, masked and dry-run units are not stopped units"
      (is (= [] (:stoppedUnits (checks before
                                       (units {"user@3007.service" ["not-found" "inactive" "dead"]
                                               "web.service" ["masked" "inactive" "dead"]})
                                       ["stopping the following units: user@3007.service, web.service"
                                        "would stop the following units: x.service"]
                                       [])))))))

(deftest lets-a-live-socket-start-a-stopped-service-again
  (let [before (units {"cups.service" running "op@1-2.service" running})
        after  (units {"cups.service" ["loaded" "inactive" "dead"] "cups.socket" ["loaded" "active" "listening"]
                       "op@1-2.service" ["loaded" "inactive" "dead"] "op.socket" ["loaded" "active" "listening"]})]
    (is (= [] (:stoppedUnits (checks before after
                                     ["stopping the following units: cups.service, op@1-2.service"]
                                     [{:unit "cups.socket" :activates "cups.service"}
                                      {:unit "op.socket" :activates nil}]))))
    (testing "a dead socket does not excuse its service"
      (is (= ["cups.service"]
             (:stoppedUnits (checks before (assoc after "cups.socket" {:load "loaded" :active "inactive" :sub "dead"})
                                    ["stopping the following units: cups.service"]
                                    [{:unit "cups.socket" :activates ["cups.service"]}])))))))

(deftest takes-a-oneshot-that-ran-to-success-for-no-stop
  (let [before (units {"tailscaled-set.service" ["loaded" "active" "exited"]})
        after  (units {"tailscaled-set.service" ["loaded" "inactive" "dead"]})
        lines  ["stopping the following units: tailscaled-set.service"]]
    (is (= [] (:stoppedUnits (checks before (assoc-in after ["tailscaled-set.service" :done?] true) lines []))))
    (testing "a oneshot stopped and not run again is a stopped unit"
      (is (= ["tailscaled-set.service"] (:stoppedUnits (checks before after lines [])))))))

(deftest ignores-sessions-and-its-own-unit
  (is (= {:newFailedUnits [] :stoppedUnits [] :badLoadStates []}
         (checks {}
                 (units {"session-4.scope" ["loaded" "failed" "failed"]
                         "nixcfg-activate.service" ["loaded" "failed" "failed"]
                         "run-u12.service" ["loaded" "failed" "failed"]})
                 [] []))))

(defn- managers [m] (update-vals m (fn [active] {:active active :job nil})))

(deftest flags-user-managers-the-change-stopped
  (is (= ["user@1000.service" "user@3100.service"]
         (engine/stopped-managers (managers {"user@3100.service" "active" "user@1000.service" "active" "user@1001.service" "active"})
                                  (managers {"user@3100.service" "inactive" "user@1000.service" "failed" "user@1001.service" "active"}))))
  (testing "a manager inactive before, starting again, or no longer lingering is not flagged"
    (is (= [] (engine/stopped-managers (managers {"user@1000.service" "inactive" "user@1001.service" "active" "user@1002.service" "active"})
                                       (managers {"user@1000.service" "inactive" "user@1001.service" "activating"}))))))

(deftest plans-each-action
  (is (= [:hot-switch :install] (engine/plan {:name "g" :kind "guest" :activation "microvm-hot"} "switch")))
  (is (= [:install :restart] (engine/plan {:name "w" :kind "guest" :activation "microvm-restart"} "switch")))
  (is (= "ward cannot test: it has no hot switch; it runs a new system only after a restart"
         (ex-message (try (engine/plan {:name "ward" :kind "guest" :activation "microvm-restart"} "test")
                          (catch Exception e e))))))

(deftest gives-nix-an-ssh-that-only-uses-the-shared-connection
  (let [dir  (str (fs/create-temp-dir {:prefix "nix-ssh-test."}))
        bin  (fs/path dir "bin")
        fake (fs/path bin "ssh")]
    (try
      (fs/create-dirs bin)
      (spit (str fake) "#!/bin/sh\nfor a in \"$@\"; do printf '%s\\n' \"$a\"; done\n")
      (fs/set-posix-file-permissions fake "rwx------")
      (let [wrapper (with-redefs [fs/which (fn [_] (str fake))] (#'remote/nix-ssh! {:control-dir dir}))
            out     (:out (p/shell {:out :string} wrapper "root@m" "-x" "-o" "BatchMode=yes" "-o" "ControlPath=/x/cm-%C"
                                   "-oPermitLocalCommand=yes" "-oLocalCommand=echo started" "-S" "none" "--" "nix-store" "--serve"))]
        (is (= ["started" "-o" "ControlMaster=no" "-o" "ProxyCommand=false" "root@m" "-x" "-o" "BatchMode=yes"
                "-o" "ControlPath=/x/cm-%C" "--" "nix-store" "--serve"]
               (str/split-lines out))
            "says started, goes only through the control connection, and drops -S none and the LocalCommand")
        (is (= ["started" "-o" "ControlMaster=no" "-o" "ProxyCommand=false" "root@m" "-x"
                "-o" "ControlPath=/x/cm-%C" "--" "nix-daemon" "--stdio"]
               (str/split-lines (:out (p/shell {:out :string} wrapper "root@m" "-x" "-o" "ControlPath=/x/cm-%C"
                                               "-oPermitLocalCommand=yes" "-oLocalCommand=echo started"
                                               "-S" "/tmp/nix-1/ssh.sock" "--" "nix-daemon" "--stdio"))))
            "drops the ssh-ng master's socket, so the session goes through the shared connection")
        (is (= ["-o" "ControlMaster=no" "-o" "ProxyCommand=false" "h" "true"]
               (str/split-lines (:out (p/shell {:out :string} wrapper "h" "-S" "/other" "true"))))
            "drops any -S and says nothing without the LocalCommand")
        (let [master (p/shell {:continue true :out :string} wrapper "root@m" "-M" "-N" "-oControlPersist=no"
                              "-oPermitLocalCommand=yes" "-oLocalCommand=echo started" "-S" "/tmp/nix-1/ssh.sock")]
          (is (= [0 ["started"]] [(:exit master) (str/split-lines (:out master))])
              "answers Nix's own master with started and starts no SSH"))
        (is (= 255 (:exit (p/shell {:continue true :out :string} wrapper "-O" "check" "root@m")))
            "answers Nix's master check no, so that Nix waits for started"))
      (finally (fs/delete-tree dir)))))

(defn- nix-log
  "Returns the events `events`, maps, as `nix copy --log-format internal-json` prints them."
  [& events]
  (map #(str "@nix " (cheshire.core/generate-string %)) events))

(deftest reads-the-progress-of-a-copy-from-its-nix-log
  (let [copy  (fn [lines elapsed] (remote/copy-text (reduce remote/copy-event {} lines) elapsed))
        start (nix-log {:action "start" :id 1 :parent 0 :type 103 :text "copying 2 paths" :fields []}
                       {:action "start" :id 2 :parent 0 :type 100 :fields ["/nix/store/a" "local" "ssh://x"]}
                       {:action "start" :id 3 :parent 1 :type 100 :fields ["/nix/store/b" "local" "ssh://x"]})]
    (is (= "4 s" (copy start 4200)) "before Nix says how far it got, only the time shows")
    (is (= "1m 05s, 1/2 paths, 3.0 MiB of 4.0 MiB"
           (copy (concat start
                         (nix-log {:action "result" :id 1 :type 106 :fields [100 4194304]}
                                  {:action "result" :id 2 :type 105 :fields [1048576 2097152 0 0]}
                                  {:action "result" :id 2 :type 105 :fields [2097152 2097152 0 0]}
                                  {:action "stop" :id 2}
                                  {:action "result" :id 3 :type 105 :fields [1048576 2097152 0 0]}
                                  {:action "result" :id 1 :type 105 :fields [1 2 1 0]}))
                 65000))
        "each path's bytes count once, as Nix last said them")
    (is (= "2 s, 0/2 paths"
           (copy (concat start (nix-log {:action "result" :id 1 :type 105 :fields [0 2 0 0]})) 2000)))
    (testing "what a person would have read is kept for a failure, the last line of it"
      (is (= "error: cannot connect to x"
             (:said (reduce remote/copy-event {}
                            (concat start ["ssh: some plain line"]
                                    (nix-log {:action "msg" :level 0 :msg "\u001b[31;1merror:\u001b[0m cannot connect to x"}))))))
      (is (= "ssh: Could not resolve hostname x"
             (:said (reduce remote/copy-event {} (concat start ["ssh: Could not resolve hostname x"]
                                                         (nix-log {:action "stop" :id 3})))))
          "a line that is not Nix's JSON is kept, and Nix's own events are not")
      (is (= "@nix {broken" (:said (reduce remote/copy-event {} (concat start ["@nix {broken"]))))
          "a line that is not JSON is kept as it is"))))
