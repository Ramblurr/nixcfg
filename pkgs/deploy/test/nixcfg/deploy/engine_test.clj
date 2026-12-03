(ns nixcfg.deploy.engine-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [nixcfg.deploy.engine :as engine]))

(defn- units [m] (update-vals m (fn [[load active sub]] {:load load :active active :sub sub})))

;; `shown` is `{unit [active file-state wanted-by triggered-by & [load transient?]]}`.
(defn- shown [m]
  (update-vals m (fn [[active file-state wanted-by triggered-by load transient?]]
                   {:load (or load "loaded") :active active :sub "dead" :file-state file-state
                    :wanted-by wanted-by :triggered-by triggered-by :transient? (boolean transient?)})))

(defn- checks [before after shown]
  (engine/unit-checks before after shown))

(def running ["loaded" "active" "running"])

(def dead ["loaded" "inactive" "dead"])

(deftest flags-only-what-the-change-broke
  (let [before (units {"a.service" running "b.service" ["loaded" "failed" "failed"] "c.service" running})]
    (is (= {:newFailedUnits ["c.service"] :stoppedUnits [] :badLoadStates []}
           (checks before (units {"a.service" running "b.service" ["loaded" "failed" "failed"]
                                  "c.service" ["loaded" "failed" "failed"]})
                   {})))))

(deftest flags-a-unit-file-that-turned-bad
  (is (= {:newFailedUnits [] :stoppedUnits [] :badLoadStates ["user@3007.service"]}
         (checks (units {"user@3007.service" running})
                 (units {"user@3007.service" ["bad-setting" "active" "running"]})
                 {})))
  (testing "a unit already bad before is not flagged again"
    (is (= [] (:badLoadStates (checks (units {"x.service" ["error" "inactive" "dead"]})
                                      (units {"x.service" ["error" "inactive" "dead"]})
                                      {}))))))

(deftest flags-units-left-stopped-that-the-new-system-still-wants
  (let [before (units {"web.service" running "api.service" running "db.service" running "multi-user.target" ["loaded" "active" "active"]})
        after  (units {"web.service" dead "api.service" ["loaded" "failed" "failed"] "multi-user.target" ["loaded" "active" "active"]})]
    (is (= ["api.service" "db.service" "web.service"]
           (:stoppedUnits (checks before after (shown {"web.service" ["inactive" "static" ["multi-user.target"] []]
                                                       "api.service" ["failed" "enabled" [] []]
                                                       "db.service"  ["inactive" "enabled" [] []]}))))
        "wanted by an active target, enabled, or gone from the list and still wanted")
    (is (= ["api.service"]
           (:stoppedUnits (checks before after (shown {"web.service" ["active" "static" ["multi-user.target"] []]
                                                       "api.service" ["failed" "enabled-runtime" [] []]}))))
        "a unit active again is not stopped, and a unit not shown is not judged")))

(deftest takes-no-intended-removal-for-a-stop
  (let [before (units {"worker@daily.service" running "old.service" running "gone.service" running
                       "masked.service" running "run-x.service" running "tmp.service" running "job.service" running
                       "oneshot.service" ["loaded" "activating" "start"]})
        after  (units {"worker@daily.service" dead "job.service" dead "oneshot.service" dead
                       "multi-user.target" ["loaded" "active" "active"]})]
    (is (= []
           (:stoppedUnits (checks before after
                                  (shown {"worker@daily.service" ["inactive" "static" [] []]
                                          "old.service"          ["inactive" "disabled" [] []]
                                          "gone.service"         ["inactive" "" [] [] "not-found"]
                                          "masked.service"       ["inactive" "masked" ["multi-user.target"] [] "masked"]
                                          "tmp.service"          ["inactive" "transient" ["multi-user.target"] [] "loaded" true]
                                          "job.service"          ["inactive" "static" ["after.service"] []]
                                          "oneshot.service"      ["inactive" "enabled" ["multi-user.target"] []]}))))
        (str "a removed template instance, a unit nothing wants, a removed, masked or transient unit, one wanted only"
             " by an inactive unit, and a oneshot that ran and ended are not stopped units"))))

(deftest lets-an-active-trigger-start-a-stopped-unit-again
  (let [before (units {"cups.service" running "op@1-2.service" running "backup.service" running "watch.service" running})
        live   {"cups.socket" ["loaded" "active" "listening"] "op.socket" ["loaded" "active" "listening"]
                "backup.timer" ["loaded" "active" "waiting"] "watch.path" ["loaded" "active" "waiting"]
                "multi-user.target" ["loaded" "active" "active"]}
        stops  (shown {"cups.service"   ["inactive" "enabled" ["multi-user.target"] ["cups.socket"]]
                       "op@1-2.service" ["inactive" "static" ["multi-user.target"] ["op.socket"]]
                       "backup.service" ["inactive" "static" ["multi-user.target"] ["backup.timer"]]
                       "watch.service"  ["inactive" "static" ["multi-user.target"] ["watch.path"]]})]
    (is (= [] (:stoppedUnits (checks before (units live) stops))))
    (testing "a dead trigger does not excuse its unit"
      (is (= ["cups.service"]
             (:stoppedUnits (checks before (units (assoc live "cups.socket" dead)) stops)))))))

(deftest ignores-sessions-and-its-own-unit
  (is (= {:newFailedUnits [] :stoppedUnits [] :badLoadStates []}
         (checks (units {"session-4.scope" running "nixcfg-activate.service" running "run-u12.service" running
                         "dev-vda.device" ["loaded" "active" "plugged"] "user-1000.slice" ["loaded" "active" "active"]})
                 (units {"session-4.scope" ["loaded" "failed" "failed"]
                         "nixcfg-activate.service" ["loaded" "failed" "failed"]
                         "run-u12.service" ["loaded" "failed" "failed"]})
                 (shown (zipmap ["session-4.scope" "nixcfg-activate.service" "run-u12.service" "dev-vda.device" "user-1000.slice"]
                                (repeat ["inactive" "enabled" [] []])))))))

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
