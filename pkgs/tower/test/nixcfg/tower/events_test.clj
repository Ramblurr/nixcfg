(ns nixcfg.tower.events-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [nixcfg.tower.derive :as derive]
   [nixcfg.tower.events :as events]
   [nixcfg.tower.fixtures :as fixtures])
  (:import
   [java.time Instant]))

(def ^:private calm (fixtures/snapshot "calm"))

(defn- record-events [raw] (events/record-events raw (derive/state raw)))

(deftest merging-the-same-events-again-adds-nothing
  (let [{:keys [log added]} (events/merge-events [] (record-events calm))]
    (is (= [(count log) []] [(count added) (:added (events/merge-events log (record-events calm)))]))))

(deftest a-restart-adds-no-record-event-twice
  (let [log      (:log (events/merge-events [] (record-events calm)))
        reloaded (mapv #(json/parse-string % true) (map json/generate-string log))]
    (is (= {:log log :added []} (events/merge-events reloaded (record-events calm))))))

(deftest the-log-keeps-time-order-and-its-capacity
  (let [e   (fn [i] {:id (str "e" i) :at (str (Instant/ofEpochSecond (* 60 i)))})
        log (:log (events/merge-events [] (map e (range 10 (+ 10 events/capacity)))))
        {:keys [log added]} (events/merge-events log [(e 5) (e (+ 20 events/capacity))])]
    (is (= [events/capacity "e11" (str "e" (+ 20 events/capacity)) [(str "e" (+ 20 events/capacity))]]
           [(count log) (:id (first log)) (:id (last log)) (mapv :id added)]))))

(deftest record-events-of-a-landing-a-deploy-and-a-hold
  (let [sub  {:id "s1" :by "claude" :state "landed" :attempts 1 :reason "Landed." :submittedAt "2026-12-03T16:00:00Z"
              :runId "run-1" :checks {:kind "nixbot" :build 538 :url "https://ci.example/builds/538"}
              :history [{:at "2026-12-03T16:00:00Z" :from nil :to "queued" :note "submitted by claude"}
                        {:at "2026-12-03T16:00:02Z" :from "queued" :to "landing" :note "run run-1"}
                        {:at "2026-12-03T16:05:00Z" :from "landing" :to "landed" :note ""}]
              :public {:branch "b" :count 1} :private nil}
        step (fn [n s] {:name n :status s :startedAt "2026-12-03T16:01:00Z" :completedAt "2026-12-03T16:02:00Z"
                        :artifacts []})
        raw  {:ledger   {:submissions [sub] :queue nil :hosts []}
              :land-run {:id "run-1" :status "failed" :steps [(step "rebase-public" "succeeded")
                                                              (step "lint-public" "failed")]}
              :runs     [{:id "20261203T160600Z-witt-ab12" :target "witt" :action "switch" :outcome "failed"
                          :by {:actor "casey" :label "casey"} :startedAt "2026-12-03T16:06:00Z"
                          :finishedAt "2026-12-03T16:07:30Z" :error "boom" :collected nil}]
              :deploys  [{:model "deploy-witt" :spec "hold" :version 2
                          :attributes {:hold     {:reason "unknown" :run "r2" :since "2026-12-03T16:08:00Z" :note nil}
                                       :released {:by {:actor "casey" :label "casey"} :reason "checked"
                                                  :at "2026-12-03T15:00:00Z"
                                                  :was {:reason "unknown" :run "r1" :since "2026-12-03T14:00:00Z"
                                                        :note nil}}}}]}]
    (is (= [["land/s1/0-queued" "info" "submitted by claude"]
            ["land/s1/1-landing" "info" "landing, attempt 1"]
            ["land/s1/2-landed" "ok" "landed"]
            ["land/s1/run-1/rebase" "ok" "rebase passed"]
            ["land/s1/run-1/lint" "fail" "lint failed"]
            ["deploy/20261203T160600Z-witt-ab12/started" "info" "switch started"]
            ["deploy/20261203T160600Z-witt-ab12/finished" "fail" "switch failed in 1m 30s: boom"]
            ["hold/witt/r2/held" "fail" "held: unknown"]
            ["hold/witt/r1/released" "ok" "released: checked"]]
           (mapv (juxt :id :level :text) (record-events raw))))))

(deftest a-member-that-left-its-batch-gets-no-stage-events-from-after-it-left
  (let [member (fn [id & moves]
                 {:id id :by "claude" :state (:to (last moves)) :attempts 1 :runId "run-1"
                  :candidateBranch "queue/s1-1" :submittedAt "2026-12-03T16:00:00Z"
                  :history (into [{:at "2026-12-03T16:00:10Z" :to "landing" :note "run run-1"}] moves)})
        step   (fn [n at] {:name n :status "succeeded" :startedAt at :completedAt at :artifacts []})
        raw    {:ledger   {:submissions [(member "s1" {:at "2026-12-03T16:10:30Z" :to "landed" :note ""})
                                         (member "s2" {:at "2026-12-03T16:01:00Z" :to "rejected" :note ""})]
                           :queue nil :hosts []}
                :land-run {:id "run-1" :status "succeeded"
                           :steps [(step "begin" "2026-12-03T16:00:10Z") (step "stacked" "2026-12-03T16:01:00Z")
                                   (step "ready" "2026-12-03T16:01:05Z") (step "pin" "2026-12-03T16:01:20Z")
                                   (step "lint-public" "2026-12-03T16:02:00Z")
                                   (step "verified" "2026-12-03T16:09:00Z") (step "promoted" "2026-12-03T16:10:00Z")]}}]
    (is (= {"s1" ["start passed" "rebase passed" "pin passed" "lint passed" "nixbot passed" "promote passed"]
            "s2" ["start passed"]}
           (update-vals (group-by :subject (filter #(re-find #"/run-1/" (:id %)) (record-events raw)))
                        #(mapv :text %))))))

(deftest an-inflight-deploy-emits-its-start-before-a-result
  (let [raw {:deploys [{:model "deploy-witt" :spec "inflight"
                       :attributes {:run {:id "r1" :action "switch" :target "witt"
                                          :startedAt "2026-12-03T16:06:00Z"}}}]}]
    (is (= ["deploy/r1/started"] (mapv :id (record-events raw))))))

(deftest collected-outcome-corrects-an-unknown-result
  (let [t "2026-12-03T16:07:30Z"
        unknown {:id "r1" :version 8 :target "witt" :action "switch" :outcome "unknown"
                 :startedAt "2026-12-03T16:06:00Z" :finishedAt t}
        settled (assoc unknown :version 9 :outcome "succeeded"
                       :amended {:from "unknown" :at "2026-12-03T17:00:00Z"})
        old (:log (events/merge-events [] (record-events {:runs [unknown]})))
        added (:added (events/merge-events old (record-events {:runs [settled unknown]})))
        fleet (:fleet (derive/state {:runs [settled unknown] :inventory {:hosts ["witt"]}}))]
    (is (= [[["deploy/r1/amended" "ok" "2026-12-03T17:00:00Z"]] "succeeded"]
           [(mapv (juxt :id :level :at) added) (get-in fleet [0 :last :outcome])]))))

(defn- state [& {:keys [paused runner serve?]}]
  {:health  {:queue {:paused paused} :runner {:state runner}}
   :sources {:serve {:ok? serve? :error (when-not serve? "connection refused")}}})

(deftest diff-events
  (let [now   (Instant/parse "2026-12-03T17:00:00Z")
        calm' (state :runner "idle" :serve? true)]
    (testing "a first state shows nothing"
      (is (= nil (events/diff-events nil calm' now))))
    (testing "an unpause, a runner change and serve going down and up"
      (is (= [["queue/unpaused/2026-12-03T17:00:00Z" "unpaused after frozen"]
              ["runner/running/2026-12-03T17:00:00Z" "runner running"]
              ["tower/serve-down/2026-12-03T17:00:00Z" "serve does not answer: connection refused"]]
             (mapv (juxt :id :text)
                   (events/diff-events (state :paused {:reason "frozen"} :runner "idle" :serve? true)
                                       (state :runner "running" :serve? false)
                                       now))))
      (is (= [["tower/serve-up/2026-12-03T17:00:00Z" "serve answers again"]]
             (mapv (juxt :id :text) (events/diff-events (state :runner "idle" :serve? false) calm' now)))))
    (testing "an unchanged state shows nothing"
      (is (= [] (events/diff-events calm' calm' now))))))
