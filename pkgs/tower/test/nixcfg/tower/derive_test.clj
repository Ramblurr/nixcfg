(ns nixcfg.tower.derive-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [nixcfg.tower.derive :as derive]
   [nixcfg.tower.fixtures :as fixtures]))

(def ^:private calm (fixtures/snapshot "calm"))

(deftest calm-snapshot
  (let [s (derive/state calm)]
    (is (= {:landing nil :waiting [] :deploys [] :needs-you []
            :queue   {:paused nil :promoting? false}
            :runner  "idle"
            :fleet   [["addams" []] ["debord" ["ward"]] ["dewey" ["immich-home" "opencloud-home"]] ["james" []]
                      ["ludwig" []] ["mali" []] ["mootforge" ["anvil"]] ["octoprint" []] ["peirce" []]
                      ["quine" []] ["thingstead" ["homestead" "workstead"]] ["thinkpad1" []]
                      ["witt" []] ["wyoming-satellite-bedroom" []]]}
           (-> (select-keys s [:landing :waiting :deploys :needs-you])
               (assoc :queue (get-in s [:health :queue])
                      :runner (get-in s [:health :runner :state])
                      :fleet (mapv (juxt :name #(mapv :name (:guests %))) (:fleet s))))))))

(deftest thread-id-is-any-run-of-non-whitespace-after-t3
  (is (= "97f51de6-5d28-45fb-8f71-a595bc964a32" (derive/thread-id "t3 97f51de6-5d28-45fb-8f71-a595bc964a32")))
  (is (= "thread:delegated-task:command%3A4f1c9e2a" (derive/thread-id "t3 thread:delegated-task:command%3A4f1c9e2a")))
  (is (= [nil nil nil nil] (map derive/thread-id ["casey" "t3 " "t3 a b" nil]))))

(deftest behind-counts-landings-after-the-deployed-commit
  (let [fleet (into {} (map (juxt :name identity)) (:fleet (derive/state calm)))]
    (is (= {"addams" {:n 5 :more? false :off-main? false}
            "witt"   {:n 30 :more? false :off-main? false}
            "ludwig" nil}
           (update-vals (select-keys fleet ["addams" "witt" "ludwig"]) :behind)))))

(deftest behind-marks-a-branch-deploy-and-a-short-ledger
  (let [landed (fn [sha] {:state "landed" :landed {:private sha}})
        subs   [(landed "c1") (landed "c2") (landed "c3")]]
    (testing "a commit main lacks is off main"
      (is (= {:n 0 :more? false :off-main? true}
             (derive/behind "x" [{:sha "x" :ancestor? false :revs []}] subs))))
    (testing "the oldest landing the ledger keeps is after the commit, so older ones may be missing"
      (is (= {:n 3 :more? true :off-main? false}
             (derive/behind "x" [{:sha "x" :ancestor? true :revs ["c3" "c2" "c1" "c0"]}] subs))))
    (testing "a truncated history is a lower bound"
      (is (= {:n 1 :more? true :off-main? false}
             (derive/behind "x" [{:sha "x" :ancestor? true :revs ["c3"] :truncated? true}] subs))))
    (testing "the ledger reaches back past the commit"
      (is (= {:n 1 :more? false :off-main? false}
             (derive/behind "c2" [{:sha "c2" :ancestor? true :revs ["c3"]}] subs))))
    (testing "the members of a batch share one landed pair, one landing on main"
      (is (= {:n 1 :more? false :off-main? false}
             (derive/behind "c2" [{:sha "c2" :ancestor? true :revs ["c3"]}] (conj subs (landed "c3") (landed "c3"))))))))

(defn- run [id action outcome & {:as more}]
  (merge {:id id :action action :outcome outcome :finishedAt (str "2026-12-03T1" id ":00:00Z")
          :rebootPending false :bootId "b1"}
         more))

(deftest reboot-pending
  (let [boot (run "1" "boot" "succeeded")]
    (is (= [{:pending? false :since-run nil :source nil}
            {:pending? true :since-run "1" :source "runs"}
            {:pending? true :since-run "2" :source "runs"}
            {:pending? true :since-run "1" :source "boot-time"}
            {:pending? false :since-run "1" :source "boot-time"}
            {:pending? false :since-run "1" :source "reboot-run"}
            {:pending? false :since-run "1" :source "reboot-run"}
            {:pending? true :since-run "1" :source "runs"}
            {:pending? false :since-run "1" :source "boot-id"}
            {:pending? false :since-run nil :source nil}
            {:pending? true :since-run "1" :source "runs"}]
           [(derive/reboot [(run "1" "switch" "succeeded")] nil)
            (derive/reboot [boot] nil)
            (derive/reboot [(run "1" "switch" "succeeded") (run "2" "switch" "succeeded" :rebootPending true)] nil)
            (derive/reboot [boot] "2026-12-03T10:30:00Z")
            (derive/reboot [boot] "2026-12-03T11:30:00Z")
            (derive/reboot [boot (run "2" "reboot" "succeeded" :afterBootId "b2")] nil)
            (derive/reboot [boot (run "2" "reboot" "failed" :afterBootId "b2")] nil)
            (derive/reboot [boot (run "2" "reboot" "unknown")] nil)
            (derive/reboot [boot (run "2" "dry-activate" "succeeded" :bootId "b2")] nil)
            (derive/reboot [boot (run "2" "switch" "succeeded")] nil)
            (derive/reboot [boot (run "2" "switch" "failed")] nil)]))))

(def ^:private land-steps
  ["observe-public-local" "observe-nixbot" "begin" "rebase-public" "rebase-private" "rebased" "pin" "commit-pin"
   "lint-public" "lint-private" "quick-checks" "push-candidate-public" "push-candidate-private" "nixbot"
   "build-public" "build-private" "verified" "plan" "fast-forward-public" "push-main-public" "promoted" "finish"
   "delete-candidate-public"])

(defn- land-run
  "Returns a land run whose steps up to `running` succeeded, with `running` running and the rest pending."
  [running]
  (let [[done [r & todo]] (split-with #(not= running %) land-steps)
        t                 "2026-12-03T16:30:00Z"]
    {:id    "run-1" :status "running"
     :steps (vec (concat (for [s done] {:name s :status "succeeded" :startedAt t :completedAt t :artifacts []})
                         [{:name r :status "running" :startedAt t :completedAt nil :artifacts []}]
                         (for [s todo] {:name s :status "pending" :startedAt nil :completedAt nil :artifacts []})))}))

(deftest a-stacked-run-has-a-rebase-stage
  (let [t   "2026-12-16T12:00:00Z"
        run {:id    "run-2" :status "running"
             :steps (vec (concat (for [s ["begin" "stack-public" "stack-private" "stacked" "ready"]]
                                   {:name s :status "succeeded" :startedAt t :completedAt t :artifacts []})
                                 [{:name "pin" :status "running" :startedAt t :completedAt nil :artifacts []}]))}]
    (is (= [["start" "ok"] ["rebase" "ok"] ["pin" "running"]]
           (take 3 (mapv (juxt :stage :status) (derive/pipeline run)))))))

(def ^:private links
  {:nixbot  "https://ci.example.com/repos/github/o/fleet/builds/"
   :public  "https://github.com/o/nixcfg/tree/"
   :private "https://github.com/o/fleet/tree/"})

(deftest landing-pipeline-mid-nixbot
  (let [sub {:id "s1" :by "claude" :state "landing" :runId "run-1" :attempts 1 :submittedAt "2026-12-03T16:29:00Z"
             :history [{:at "2026-12-03T16:29:00Z" :to "queued"} {:at "2026-12-03T16:30:00Z" :to "landing"}]
             :checks nil :public {:branch "feature" :count 1} :private nil}
        raw (-> calm
                (update-in [:ledger :submissions] conj sub)
                (assoc :land-run (land-run "nixbot") :links links
                       :builds [{:number 539 :status "building" :branch "queue/other-1"}
                                {:number 538 :status "building" :branch "queue/s1-1"}]))
        l   (derive/landing raw)]
    (is (= {:stages [["start" "ok"] ["rebase" "ok"] ["pin" "ok"] ["lint" "ok"] ["nixbot" "running"]
                     ["promote" "pending"]]
            :view   {:id "s1" :by "claude" :agent nil :state "landing" :since "2026-12-03T16:30:00Z"
                     :attempt 1 :branch "queue/s1-1" :started "2026-12-03T16:30:00Z"
                     :build {:n 538 :url "https://ci.example.com/repos/github/o/fleet/builds/538"}
                     :links [{:label "nixbot build #538" :url "https://ci.example.com/repos/github/o/fleet/builds/538"}
                             {:label "queue/s1-1" :url "https://github.com/o/nixcfg/tree/queue/s1-1"}]}}
           {:stages (mapv (juxt :stage :status) (:stages l))
            :view   (dissoc l :stages :members)}))
    (is (= ["s1"] (mapv :id (:members l))))))

(deftest a-batch-lands-as-its-leader-with-every-member
  (let [sub   (fn [id at side]
                (assoc
                 {:id id :by (str "agent-" id) :state "landing" :runId "run-1" :attempts 1 :submittedAt at
                  :candidateBranch "queue/s1-1"
                  :history [{:at at :to "queued"} {:at "2026-12-03T16:30:00Z" :to "landing"}]
                  :checks nil :public nil :private nil}
                 side {:branch id :count 1}))
        raw   (-> calm
                  (update-in [:ledger :submissions] into [(sub "s3" "2026-12-03T16:29:30Z" :public)
                                                          (sub "s1" "2026-12-03T16:29:00Z" :private)
                                                          (sub "s2" "2026-12-03T16:29:10Z" :public)])
                  (assoc :land-run (land-run "nixbot") :links links
                         :builds [{:number 538 :status "building" :branch "queue/s1-1"}]))
        l     (derive/landing raw)
        build {:label "nixbot build #538" :url "https://ci.example.com/repos/github/o/fleet/builds/538"}
        queue {:label "queue/s1-1" :url "https://github.com/o/nixcfg/tree/queue/s1-1"}]
    (testing "the oldest member leads, and the branch is the one the ledger records"
      (is (= ["s1" "queue/s1-1"] [(:id l) (:branch l)])))
    (testing "every member is listed in submit order, each with the batch's one build"
      (is (= [["s1" 538] ["s2" 538] ["s3" 538]] (mapv (juxt :id (comp :n :build)) (:members l)))))
    (testing "a member in public puts the batch's queue branch in the public repository"
      (is (= [build queue] (:links l))))))

;; s1, s2 and s3 began run-1 on queue/s1-1; stacking rejected s2 and sent s3 back, and s1 landed alone on
;; it. s4 and s5 began run-2 on queue/s4-1 and went back together when its build failed. A member sent back
;; keeps its candidate branch but no run id, as the queue leaves it.
(defn- batch-member [id run branch & moves]
  {:id id :by "claude" :state (:to (last moves)) :attempts 1 :candidateBranch branch
   :runId (when-not (= "queued" (:to (last moves))) run)
   :submittedAt "2026-12-03T16:00:00Z" :public {:branch id :count 1} :private nil :checks nil
   :history (into [{:at "2026-12-03T16:00:00Z" :to "queued" :note "submitted by claude"}
                   {:at "2026-12-03T16:00:10Z" :to "landing" :note (str "run " run)}]
                  moves)})

(def ^:private run-1 "11111111-1111-4111-8111-111111111111")
(def ^:private run-2 "22222222-2222-4222-8222-222222222222")

(def ^:private dropped-batch
  {:links  links
   :builds [{:number 540 :branch "queue/s1-1"} {:number 541 :branch "queue/s4-1"}]
   :ledger {:submissions
            [(batch-member "s1" run-1 "queue/s1-1" {:at "2026-12-03T16:10:30Z" :to "landed" :note ""})
             (batch-member "s2" run-1 "queue/s1-1" {:at "2026-12-03T16:01:00Z" :to "rejected" :note ""})
             (batch-member "s3" run-1 "queue/s1-1" {:at "2026-12-03T16:01:00Z" :to "queued" :note "trying alone"})
             (batch-member "s4" run-2 "queue/s4-1" {:at "2026-12-03T16:20:00Z" :to "queued" :note "trying alone"})
             (batch-member "s5" run-2 "queue/s4-1" {:at "2026-12-03T16:20:00Z" :to "queued" :note "trying alone"})]}})

(deftest a-member-that-left-its-batch-does-not-take-the-build-of-the-members-that-went-on
  (is (= {"s1" 540 "s2" nil "s3" nil "s4" 541 "s5" 541}
         (into {} (for [s (get-in dropped-batch [:ledger :submissions])]
                    [(:id s) (:n (derive/submission-build dropped-batch s))])))))

(deftest a-submission-links-its-build-and-its-queue-branch-only-while-the-branch-exists
  (let [sub    {:id "s1" :state "landing" :runId "run-1" :attempts 2 :public nil :private {:branch "f" :count 1}}
        pushed {:id "run-1" :steps [{:name "push-candidate-private" :status "succeeded"}]}
        build  {:label "nixbot build #7" :url "https://ci.example.com/repos/github/o/fleet/builds/7"}
        branch {:label "queue/s1-2" :url "https://github.com/o/fleet/tree/queue/s1-2"}]
    (is (= [[]
            [branch]
            [build branch]
            [build]
            []]
           [(derive/submission-links {:links links :builds [{:number 5 :branch "queue/s1-1"}]} sub)
            (derive/submission-links {:links links :land-run pushed} sub)
            (derive/submission-links {:links links :land-run pushed :builds [{:number 7 :branch "queue/s1-2"}]} sub)
            (derive/submission-links {:links links} (assoc sub :state "rejected" :checks {:kind "nixbot" :build 7}))
            (derive/submission-links {} (assoc sub :checks {:kind "nixbot" :build 7}))]))))

(deftest recorded-landing-mid-nixbot
  (let [l (derive/landing (fixtures/snapshot "landing"))]
    (is (= {:id      "20261203-agents-global-rules" :attempt 1 :build nil
            :stages  [["start" "ok"] ["rebase" "ok"] ["pin" "ok"] ["lint" "ok"] ["nixbot" "running"]
                      ["promote" "pending"]]}
           (-> (select-keys l [:id :attempt :build])
               (assoc :stages (mapv (juxt :stage :status) (:stages l))))))))

(def ^:private log-lines
  ["2026-12-03T16:36:57.862Z [INF] model·method·run·deploy-quine·deploy: deploy: log: /home/x/data/log"
   "2026-12-03T16:36:57.970Z [INF] model·method·run·deploy-quine·deploy: run       20261203T163657Z-quine-935b"
   "2026-12-03T16:36:58.075Z [INF] model·method·run·deploy-quine·deploy: copy      skipped; quine is this machine"
   "2026-12-03T16:37:04.442Z [INF] model·method·run·deploy-quine·deploy: activate  6.3 s"
   "2026-12-03T16:37:05.085Z [INF] model·method·run·deploy-quine·deploy: disposition {\"runId\":\"x\"}"])

(deftest deploy-lines-follow-their-run
  (is (= [{:at "2026-12-03T16:36:57.970Z" :label "run" :text "20261203T163657Z-quine-935b"}
          {:at "2026-12-03T16:36:58.075Z" :label "copy" :text "skipped; quine is this machine"}
          {:at "2026-12-03T16:37:04.442Z" :label "activate" :text "6.3 s"}]
         (derive/deploy-lines log-lines "20261203T163657Z-quine-935b")))
  (is (= [] (derive/deploy-lines log-lines "20261203T170000Z-quine-0000"))))

(deftest health-and-promotion-require-evidence
  (let [t "2026-12-03T16:30:00Z"
        step (fn [name status] {:name name :status status :completedAt t})
        rejected (-> calm
                     (assoc-in [:ledger :submissions] [])
                     (assoc :land-run {:steps [(step "observe-nixbot" "succeeded") (step "promoted" "skipped")
                                               (step "finish" "succeeded")
                                               (step "delete-candidate-public" "succeeded")]}))]
    (is (= [{:ok? nil :as-of nil} "skipped"]
           [(get-in (derive/state rejected) [:health :nixbot])
            (:status (last (derive/pipeline (:land-run rejected))))]))))

(deftest nixbot-health-is-the-newest-probe-or-pause
  (let [broken  {:id "b" :state "rejected" :finishedAt "2026-12-03T16:40:00Z" :history []
                 :reason "Nixbot broken" :checks nil}
        built   {:id "land-2" :status "succeeded"
                 :steps [{:name "nixbot" :status "succeeded" :completedAt "2026-12-03T16:50:00Z"
                          :artifacts ["build-540"]}]}
        probe   (fn [reachable at] {:reachable reachable :at at})
        pause   {:reason "nixbot-unreachable" :by "lane" :since "2026-12-03T16:55:00Z"}
        nixbot  #(get-in (derive/state %) [:health :nixbot])
        history (-> calm (update-in [:ledger :submissions] conj broken) (assoc :land-runs [built]))]
    (is (= [{:ok? nil :as-of nil}
            {:ok? true :as-of "2026-12-03T16:58:00Z"}
            {:ok? false :as-of "2026-12-03T16:56:00Z"}
            {:ok? false :as-of "2026-12-03T16:55:00Z"}
            {:ok? true :as-of "2026-12-03T17:10:00Z"}]
           (mapv nixbot
                 [history
                  (assoc history :nixbot (probe true "2026-12-03T16:58:00Z"))
                  (assoc calm :nixbot (probe false "2026-12-03T16:56:00Z"))
                  (-> calm (assoc :nixbot (probe true "2026-12-03T16:30:00Z"))
                      (assoc-in [:ledger :queue :paused] pause))
                  (-> calm (assoc :nixbot (probe true "2026-12-03T17:10:00Z"))
                      (assoc-in [:ledger :queue :paused] pause))])))))

(deftest state-survives-json
  (let [s (derive/state calm)]
    (is (= s (json/parse-string (json/generate-string s) true)))))
