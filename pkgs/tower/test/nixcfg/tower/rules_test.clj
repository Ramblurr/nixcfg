(ns nixcfg.tower.rules-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [nixcfg.tower.derive :as derive]
   [nixcfg.tower.fixtures :as fixtures]
   [nixcfg.tower.rules :as rules])
  (:import
   [java.time Instant]))

(def ^:private calm
  (update-in (fixtures/snapshot "calm") [:ledger :submissions]
             (fn [subs] (vec (remove #(= "rejected" (:state %)) subs)))))

(def ^:private now (Instant/parse "2026-12-03T17:00:00Z"))

(defn- at [minutes-ago] (str (.minusSeconds now (* 60 minutes-ago))))

(defn- ids
  "Returns the ids and rules of the items that need Casey in `raw` at `now`, with `dismissed`."
  ([raw] (ids raw #{}))
  ([raw dismissed]
   (mapv (juxt :rule :id) (rules/needs-you raw (derive/state raw) [] now {} dismissed))))

(deftest calm-needs-nothing
  (is (= [] (ids calm))))

(defn- connect [pid alive? since]
  {:pid pid :alive? alive? :machine "addams" :alias "addams" :by "casey" :action "switch" :since since})

(deftest touch
  (is (= [["touch" "touch/addams/42"]] (ids (assoc calm :connects [(connect 42 true (at 1))]))))
  (testing "a wait younger than 5 s, a dead process and a removed file need nothing"
    (is (= [] (ids (assoc calm :connects [(connect 42 true (str (.minusSeconds now 2)))]))))
    (is (= [] (ids (assoc calm :connects [(connect 42 false (at 1))]))))
    (is (= [] (ids (assoc calm :connects []))))))

(defn- host [reasons owed]
  {:name "addams" :hold (when (seq reasons) {:since (at 10) :reasons reasons}) :owed owed})

(def ^:private approval {:kind "approval" :submission "s1" :since (at 10) :declined false})

(def ^:private owed-switch {:action "switch" :since (at 10) :submission "s1" :manual []})

(deftest approval-and-owed
  (is (= [["approval" "approval/addams/s1"] ["owed" "owed/addams/s1"]]
         (ids (assoc-in calm [:ledger :hosts] [(host [approval] owed-switch)]))))
  (testing "a failed deploy owes Casey only with a manual step for him"
    (let [failed {:kind "failed" :submission "s1" :since (at 10)}]
      (is (= [] (ids (assoc-in calm [:ledger :hosts] [(host [failed] owed-switch)]))))
      (is (= [["owed" "owed/addams/s1"]]
             (ids (assoc-in calm [:ledger :hosts]
                            [(host [failed] (assoc owed-switch :manual [{:by "x" :submission "s1" :note "n"
                                                                          :forCasey true}]))]))))))
  (testing "a declined approval and a lifted hold need nothing"
    (is (= [] (ids (assoc-in calm [:ledger :hosts] [(host [(assoc approval :declined true)] owed-switch)]))))
    (is (= [] (ids (assoc-in calm [:ledger :hosts] [(host [] nil)]))))))

(defn- paused [reason minutes-ago]
  (assoc-in calm [:ledger :queue :paused] {:reason reason :detail "d" :by "lane" :since (at minutes-ago)}))

(deftest queue-casey
  (is (= [["queue-casey" (str "queue/frozen/" (at 1))]] (ids (paused "frozen" 1))))
  (is (= [["queue-casey" (str "queue/stray/" (at 1))]] (ids (paused "stray" 1))))
  (is (= [["queue-casey" (str "queue/nixbot-unreachable/" (at 30))]] (ids (paused "nixbot-unreachable" 30))))
  (is (= [["queue-casey" (str "queue/push-pending/" (at 45))]] (ids (paused "push-pending" 45))))
  (is (= [] (ids (paused "unknown" 45))))
  (is (= [] (ids (assoc-in (paused "push-pending" 45) [:runner :state] "running"))))
  (testing "a short nixbot or push pause clears itself"
    (is (= [] (ids (paused "nixbot-unreachable" 29))))
    (is (= [] (ids (paused "push-pending" 10))))))

(deftest runner
  (is (= [["runner" (str "runner/degraded/" (at 5))]]
         (ids (update calm :runner assoc :state "degraded" :since (at 5)))))
  (is (= [["runner" (str "runner/held/" (at 1))]] (ids (update calm :runner assoc :held? true :since (at 1)))))
  (testing "a short degraded spell needs nothing"
    (is (= [] (ids (update calm :runner assoc :state "degraded" :since (at 4)))))))

(defn- hold-record [hold]
  {:model "deploy-addams" :spec "hold" :version 9 :attributes {:hold hold}})

(deftest held
  (let [hold {:reason "unknown" :run "20261203T150000Z-addams-ab12" :since (at 20) :note "activation finished"}]
    (is (= [["held" "held/addams/20261203T150000Z-addams-ab12"]]
           (ids (update calm :deploys conj (hold-record hold)))))
    (is (= [] (ids (update calm :deploys conj (hold-record nil)))))))

(defn- submission [id by branch state minutes-ago]
  {:id id :by by :state state :submittedAt (at (inc minutes-ago)) :reason "Nixbot failed"
   :history [{:at (at (inc minutes-ago)) :to "queued"} {:at (at minutes-ago) :to state}]
   :public {:branch branch :count 1} :private nil :checks nil})

(defn- with-subs [& subs] (update-in calm [:ledger :submissions] into subs))

(deftest rejected-mine
  (is (= [["rejected-mine" "rejected/r1"]] (ids (with-subs (submission "r1" "casey" "fix" "rejected" 10)))))
  (testing "it clears when Casey submits the branch again, dismisses it, or after 24 h"
    (is (= [] (ids (with-subs (submission "r1" "casey" "fix" "rejected" 10)
                              (submission "r2" "casey" "fix" "queued" 5)))))
    (is (= [] (ids (with-subs (submission "r1" "casey" "fix" "rejected" 10)) #{"rejected/r1"})))
    (is (= [] (ids (with-subs (submission "r1" "casey" "fix" "rejected" (* 24 60))))))))

(deftest abandoned-landing
  (is (= [["agent-abandoned" "abandoned/land/r1"]] (ids (with-subs (submission "r1" "claude" "fix" "rejected" 30)))))
  (testing "an agent still within the wait, or one that submitted again, is still on it"
    (is (= [] (ids (with-subs (submission "r1" "claude" "fix" "rejected" 29)))))
    (is (= [] (ids (with-subs (submission "r1" "claude" "fix" "rejected" 40)
                              (submission "r2" "claude" "fix" "queued" 35)))))
    (let [thread "t3 59c687e7-481e-4b7b-b33f-623e6deaa9f7"]
      (is (= [] (ids (with-subs (submission "r1" thread "fix" "rejected" 40)
                                (submission "r2" thread "other" "queued" 35)))))))
  (testing "Casey may dismiss it"
    (is (= [] (ids (with-subs (submission "r1" "claude" "fix" "rejected" 30)) #{"abandoned/land/r1"})))))

(defn- deploy-run [id target outcome label minutes-ago]
  {:id id :target target :machine target :kind "host" :action "switch" :outcome outcome
   :by {:actor (if (= "casey" label) "casey" "agent") :label label}
   :startedAt (at (inc minutes-ago)) :finishedAt (at minutes-ago) :sha "x" :rebootPending false :bootId "b"
   :reached "activate" :collected nil :error "activation failed"})

(def ^:private agent-label "t3 0b6c1d2e-0000-4000-8000-000000000001")

(deftest abandoned-deploy
  (let [failed (deploy-run "20261203T162000Z-witt-aaaa" "witt" "failed" agent-label 30)]
    (is (= [["agent-abandoned" "abandoned/deploy/20261203T162000Z-witt-aaaa"]] (ids (update calm :runs conj failed))))
    (testing "a young failure, Casey's own, a later run of the target or by the agent, or a dismissal needs nothing"
      (is (= [] (ids (update calm :runs conj (deploy-run "20261203T163200Z-witt-aaaa" "witt" "failed" agent-label 20)))))
      (is (= [] (ids (update calm :runs conj (deploy-run "20261203T162000Z-witt-aaaa" "witt" "failed" "casey" 30)))))
      (is (= [] (ids (update calm :runs conj failed
                             (deploy-run "20261203T163500Z-witt-bbbb" "witt" "succeeded" "casey" 20)))))
      (is (= [] (ids (update calm :runs conj failed
                             (deploy-run "20261203T163500Z-addams-cccc" "addams" "succeeded" agent-label 20)))))
      (is (= [] (ids (update calm :runs conj failed) #{"abandoned/deploy/20261203T162000Z-witt-aaaa"}))))))

(deftest abandoned-items-clear-on-pickup-or-expiry
  (let [failed (deploy-run "r1" "witt" "failed" agent-label 40)
        raw    (assoc calm :runs [failed])
        retry  (assoc failed :id "r2" :startedAt (at 4) :by {:actor "casey" :label "casey"})]
    (is (= [[] [] [] []]
           [(ids (assoc raw :deploys [{:model "deploy-witt" :spec "inflight" :attributes {:run retry}}]))
            (ids (update-in raw [:ledger :submissions] conj
                            (submission "s1" agent-label "other-work" "queued" 10)))
            (ids (assoc raw :runs [(assoc failed :finishedAt (at (* 24 60)))]))
            (ids (with-subs (submission "s1" agent-label "other-work" "rejected" (* 24 60))))]))))

(deftest stale-evidence-cannot-escalate-waits
  (let [raw (-> calm
                (assoc :connects [(connect 42 true (at 1))])
                (update :runner assoc :state "degraded" :since (at 6))
                (assoc-in [:sources :connects :ok?] false)
                (assoc-in [:sources :runner :ok?] false))]
    (is (= [] (ids raw)))))

(deftest held-items-cannot-be-dismissed
  (let [hold {:reason "unknown" :run "r" :since (at 20) :note nil}]
    (is (= [["held" "held/addams/r"]] (ids (update calm :deploys conj (hold-record hold)) #{"held/addams/r"})))))

(defn- after-outage
  "Returns the items that need Casey once sources `failing` are unavailable and `f` changed the reads, after
  a tick of `raw` with every source available."
  [raw failing f]
  (let [prev  (rules/needs-you raw (derive/state raw) [] now {} #{})
        stale (reduce #(assoc-in %1 [:sources %2 :ok?] false) (f raw) failing)]
    [(mapv :id prev) (mapv :id (rules/needs-you stale (derive/state stale) prev now {} #{}))]))

(deftest every-rule-keeps-its-items-while-its-inputs-are-unavailable
  (let [hold    (hold-record {:reason "unknown" :run "r" :since (at 20) :note nil})
        failed  (deploy-run "20261203T162000Z-witt-aaaa" "witt" "failed" agent-label 40)
        cases   {"touch"             [(assoc calm :connects [(connect 42 true (at 1))]) [:connects]
                                      #(assoc % :connects [])]
                 "approval, owed"    [(assoc-in calm [:ledger :hosts] [(host [approval] owed-switch)]) [:ledger]
                                      #(assoc-in % [:ledger :hosts] [])]
                 "queue frozen"      [(paused "frozen" 1) [:ledger] #(assoc-in % [:ledger :queue :paused] nil)]
                 "queue push"        [(paused "push-pending" 45) [:runner] identity]
                 "runner"            [(update calm :runner assoc :state "degraded" :since (at 6)) [:runner]
                                      #(assoc-in % [:runner :state] "idle")]
                 "held, deploys"     [(update calm :deploys conj hold) [:deploys] #(assoc % :deploys (:deploys calm))]
                 "held, inventory"   [(update calm :deploys conj hold) [:inventory]
                                      #(assoc-in % [:inventory :hosts] [])]
                 "rejected-mine"     [(with-subs (submission "r1" "casey" "fix" "rejected" 10)) [:ledger]
                                      #(assoc-in % [:ledger :submissions] [])]
                 "abandoned landing" [(with-subs (submission "r1" "claude" "fix" "rejected" 30)) [:ledger]
                                      #(assoc-in % [:ledger :submissions] [])]
                 "abandoned deploy"  [(update calm :runs conj failed) [:runs] #(assoc % :runs (:runs calm))]}]
    (is (= (update-vals cases (fn [[raw]] (let [[prev] (after-outage raw [] identity)] [prev prev])))
           (update-vals cases (fn [[raw failing f]] (after-outage raw failing f)))))))

(deftest only-a-push-pending-pause-waits-for-the-runner
  (let [runner-down #(assoc-in % [:sources :runner :ok?] false)]
    (is (= [[] [["queue-casey" (str "queue/frozen/" (at 1))]]]
           [(ids (runner-down (paused "push-pending" 45))) (ids (runner-down (paused "frozen" 1)))]))))
