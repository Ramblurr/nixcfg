(ns nixcfg.deploy.human-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [nixcfg.deploy.human :as human]))

(def plain (human/terminal false {}))

(def now (java.time.Instant/parse "2026-12-03T09:30:00Z"))

(defn- draw
  "Returns what a person sees of the plain-format `lines`."
  [lines]
  (loop [state (human/printer plain) [line & more] lines out []]
    (if line
      (let [[state drawn] (apply human/emit state (human/parse-line line))]
        (recur state more (into out drawn)))
      (into out (second (human/finish state))))))

(deftest colours-only-a-terminal-that-takes-colour
  (is (= {:color? true :unicode? true :live? true} (human/terminal true {"TERM" "xterm"})))
  (is (= {:color? false :unicode? true :live? false} (human/terminal false {"TERM" "xterm"})))
  (is (= {:color? false :unicode? true :live? true} (human/terminal true {"TERM" "xterm" "NO_COLOR" "1"})))
  (is (= {:color? true :unicode? true :live? true} (human/terminal true {"NO_COLOR" ""})) "an empty NO_COLOR is unset")
  (is (= {:color? false :unicode? true :live? true} (human/terminal true {"NO_COLOR" " "})) "any other NO_COLOR is set")
  (is (= {:color? false :unicode? false :live? false} (human/terminal true {"TERM" "dumb"})))
  (is (= "\u001b[32mok\u001b[0m" (human/paint (human/terminal true {}) :green "ok")))
  (is (= "ok" (human/paint plain :green "ok"))))

(deftest reads-closure-diff-lines
  (is (= {:package "claude-code" :old "2.1.332" :new "2.1.334" :bytes (* 14.1 1024 1024)}
         (human/parse-change "claude-code: 2.1.332 → 2.1.334, \u001b[31;1m14.1 MiB\u001b[0m")))
  (is (= {:package "foo" :old nil :new "1.0" :bytes nil} (human/parse-change "foo: ∅ → 1.0")))
  (is (= {:package "bar" :old "2.0, 3.0" :new nil :bytes -1024.0} (human/parse-change "bar: 2.0, 3.0 → ∅, -1.0 KiB")))
  (is (nil? (human/parse-change "unavailable"))))

(deftest shows-package-changes-as-one-table
  (is (= ["commit abc"
          ""
          "t-peirce"
          "  running nixos-system-t-peirce"
          ""
          "  2 packages changed, 1 added, +3.0 MiB"
          "  claude-code  2.1.332  →  2.1.334    +2.0 MiB"
          "  swamp        1        →  2        -512.0 KiB"
          "  foo          (added)  →  1.0        +1.5 MiB"
          ""]
         (draw ["revision  abc" "target    t-peirce" "running   /nix/store/00000000000000000000000000000000-nixos-system-t-peirce"
                "changes   claude-code: 2.1.332 → 2.1.334, 2.0 MiB" "changes   swamp: 1 → 2, -512.0 KiB"
                "changes   foo: ∅ → 1.0, 1.5 MiB"])))
  (is (= ["  no package changes" ""] (drop 2 (draw ["target    t-peirce" "changes   none"]))))
  (is (= ["  ! package changes unavailable" ""] (drop 2 (draw ["target    t-peirce" "changes   unavailable"])))))

(def ^:private long-changes
  ["hello: 1.0 → 1.1, +1.0 KiB"
   "python3.13-some-very-long-package-name: 2026.11.24-unstable-abcdef → 2026.12.21-unstable-0123456789, +14.1 MiB"
   "linux-firmware-with-a-name: 20261101 → 20261201-with-a-long-suffix-here"])

(deftest cuts-long-package-changes-to-the-terminal
  (let [term (assoc plain :width 80)]
    (testing "a package or version longer than 25 characters ends in an ellipsis, 25 in all"
      (is (= ["3 packages changed, +14.1 MiB"
              "hello                      1.0                        →  1.1                         +1.0 KiB"
              "python3.13-some-very-lon…  2026.11.24-unstable-abcd…  →  2026.12.21-unstable-0123…  +14.1 MiB"
              "linux-firmware-with-a-na…  20261101                   →  20261201-with-a-long-suf…"]
             (human/changes-lines (assoc term :width 200) long-changes "")))
      (is (= "python3.13-some-very-l..." (subs (last (human/changes-lines (assoc plain :width 200 :unicode? false)
                                                                               (take 2 long-changes) ""))
                                               0 25))
          "a dumb terminal gets three dots"))
    (testing "on a narrow terminal the widest columns give way, each to 8 at the least"
      (let [lines (human/changes-lines term long-changes "  ")]
        (is (every? #(<= (count %) 80) lines))
        (is (= "  python3.13-some-ver…  2026.11.24-unstable…  →  2026.12.21-unstable…  +14.1 MiB" (nth lines 2))))
      (is (= "python3…  2026.11…  →  2026.12…  +14.1 MiB" (nth (human/changes-lines (assoc term :width 10) long-changes "") 2))))
    (testing "with --full nothing is cut"
      (is (= "  python3.13-some-very-long-package-name  2026.11.24-unstable-abcdef  →  2026.12.21-unstable-0123456789    +14.1 MiB"
             (nth (human/changes-lines (assoc term :full? true) long-changes "  ") 2))))
    (testing "short changes show as before"
      (is (= ["1 package changed, +1.0 KiB" "hello  1.0  →  1.1  +1.0 KiB"]
             (human/changes-lines term (take 1 long-changes) ""))))))

(defn- screen
  "Returns what a printer for `term` writes for the plain-format `lines`, live lines included."
  [term lines]
  (loop [state (human/printer term) [line & more] lines out ""]
    (let [[after drawn] (if line (apply human/emit state (human/parse-line line)) (human/finish state))
          out           (str out (human/screen state after drawn))]
      (if line (recur after more out) out))))

(deftest draws-copy-progress-over-itself-on-a-terminal
  (let [lines ["target    t-peirce (host)" "copying   2 s" "copying   3 s, 1 of 2 paths, 2.0 MiB" "copy      3.4 s"]]
    (is (= (str "t-peirce (host)\n"
                "  copying 2 s\r             \r"
                "  copying 3 s, 1 of 2 paths, 2.0 MiB\r                                    \r"
                "  ✓ copied in 3.4 s\n")
           (screen (human/terminal true {"TERM" "xterm" "NO_COLOR" "1"}) lines))
        "each progress line replaces the last, and the result clears it")
    (is (= "t-peirce (host)\n  copying 2 s\r             \r\n✗ t-peirce failed\n"
           (screen (human/terminal true {"TERM" "xterm" "NO_COLOR" "1"})
                   ["target    t-peirce (host)" "copying   2 s" "result    failed"]))
        "a failure clears it too")
    (is (= "t-peirce (host)\n  copying 3 s,…\r               \r"
           (screen (assoc (human/terminal true {"TERM" "xterm" "NO_COLOR" "1"}) :width 16)
                   [(first lines) (nth lines 2)]))
        "a line wider than the terminal is cut, so it never wraps")
    (is (= "t-peirce (host)\n  ✓ copied in 3.4 s\n" (screen plain lines)) "redirected, no progress shows")
    (is (= "t-peirce (host)\n  ok copied in 3.4 s\n" (screen (human/terminal true {"TERM" "dumb"}) lines))
        "on a dumb terminal, no progress shows")))

(deftest shows-a-deploy-as-phases-and-one-result
  (is (= ["commit abcdef12 2026-12-02 t-peirce: raise memory" "✓ built in 1.0 s"]
         (draw ["revision  abcdef12 2026-12-02 t-peirce: raise memory" "build     1.0 s"])))
  (is (= ["ok built in 1.0 s"]
         (second (human/emit (human/printer (human/terminal false {"TERM" "dumb"})) "build" "1.0 s")))
      "a dumb terminal gets plain symbols")
  (let [lines (draw ["target    t-peirce (host)" "lock      deploy-t-peirce taken" "copy      0.2 s" "log       activating"
                     "activate  1.1 s" "verify    no new failed, stopped or broken units" "verify    stopped units: a.service"
                     "changes   hello: 1.0 → 1.1" "result    failed" "next      deploy --direct collect t-peirce"])]
    (is (= ["t-peirce (host)"
            "  lock deploy-t-peirce taken"
            "  ✓ copied in 0.2 s"
            "    │ activating"
            "  ✓ activated in 1.1 s"
            "  ✓ no new failed, stopped or broken units"
            "  ✗ stopped units: a.service"
            ""
            "  1 package changed"
            "  hello  1.0  →  1.1"
            ""
            "✗ t-peirce failed"
            "→ deploy --direct collect t-peirce"]
           lines)))
  (is (= ["" "? t-peirce result unknown"] (drop 1 (draw ["target    t-peirce" "result    unknown"]))))
  (is (= ["" "✗ t-peirce failed before activation; nothing was activated"]
         (drop 1 (draw ["target    t-peirce" "result    failed-before-activation"]))))
  (is (= ["mystery   kept as it is"] (draw ["mystery   kept as it is"])) "a line it does not know passes unchanged"))

(def ^:private held-next "→ t-dewey is held: check t-dewey, then deploy release t-dewey --reason \"...\"")

(deftest shows-every-outcome-swamp-stores
  (testing "an outcome a result line of the same run said already is not said again"
    (is (= ["" "✓ t-peirce succeeded in 1.0 s"]
           (drop 2 (draw ["target    t-peirce (host)" "run       r1" "result    succeeded in 1.0 s" "run       r1 t-peirce succeeded"])))))
  (testing "a run Swamp finished without the engine's result shows its outcome"
    (is (= ["  run r1" "  engine    gave no record of run r1" "" "✗ t-peirce failed"]
           (rest (draw ["target    t-peirce (host)" "run       r1" "engine    gave no record of run r1"
                        "run       r1 t-peirce failed"])))))
  (testing "an unknown outcome always shows, with the hold it leaves on the machine"
    (is (= ["" "? immich-home result unknown" held-next]
           (drop 3 (draw ["target    immich-home (guest on t-dewey)" "run       r1" "fence     no activation of this run can start now"
                          "run       r1 immich-home unknown"]))))
    (is (= ["" "? immich-home result unknown" held-next]
           (drop 2 (draw ["target    immich-home (guest on t-dewey)" "run       r1" "result    unknown"
                          "run       r1 immich-home unknown"])))
        "after the engine's own unknown, only the hold is added")
    (is (= ["" "✗ t-dewey failed" "" "? t-dewey result unknown" held-next]
           (drop 2 (draw ["target    t-dewey (host)" "run       r1" "result    failed" "run       r1 t-dewey unknown"])))
        "an unknown the result did not say shows in full"))
  (testing "an outcome Swamp stores for another target than the result said shows"
    (is (= ["" "✗ t-dewey failed" "" "✗ immich-home failed"]
           (drop 2 (draw ["target    t-dewey (host)" "run       r1" "result    failed" "run       r1 immich-home failed"]))))))

(deftest names-the-run-a-recovery-settles
  (let [a "20261203T060822Z-opencloud-home-17ed"
        b "20261203T061500Z-immich-home-0a1b"]
    (is (= [(str "  orphan    run " a " (switch opencloud-home, pid 4) left inflight; collecting it")
            (str "  run " a) "" "✗ opencloud-home failed"
            (str "orphan    run " a " failed")
            (str "run " b) "" "✓ immich-home succeeded in 9.0 s"]
           (drop 1 (draw ["target    immich-home (guest on t-dewey)"
                          (str "orphan    run " a " (switch opencloud-home, pid 4) left inflight; collecting it")
                          (str "run       " a) "result    failed" (str "run       " a " opencloud-home failed")
                          (str "orphan    run " a " failed")
                          (str "run       " b) "result    succeeded in 9.0 s" (str "run       " b " immich-home succeeded")])))
        "the orphan of guest A settled before guest B is A's, said once")))

(deftest shows-a-refusal-with-what-to-do-next
  (is (= ["✗ t-peirce is busy"
          "    holder    t3 thread-9 (agent)"
          "    run       r1"
          "→ deploy switch t-peirce --wait"]
         (draw ["busy      t-peirce" "holder    t3 thread-9 (agent)" "run       r1" "next      deploy switch t-peirce --wait"])))
  (is (= ["✗ t-peirce is held" "    why       lost t-peirce" "→ deploy release t-peirce --reason \"...\""]
         (draw ["held      t-peirce" "why       lost t-peirce" "next      deploy release t-peirce --reason \"...\""]))))

(def ^:private idle ["inflight  none" "hold      none" "direct    0 not imported, 0 unfinished, 0 invalid"])

(deftest shows-every-machine-in-one-table
  (let [lines (human/status-lines
               plain now
               [{:machine "t-dewey" :lines (conj idle "last      immich-home 20261203T074912Z-immich-home-3aee switch succeeded")
                 :runs    [{:id "20261203T074912Z-immich-home-3aee" :revision {:short "e4a9daf2"}
                            :finishedAt "2026-12-03T07:50:00Z"}]}
                {:machine "t-mali"
                 :lines   ["inflight  none"
                           "hold      since 2026-12-03T05:01:40Z by run 20261203T050102Z-t-mali-77aa: lost t-mali"
                           "last      t-mali 20261203T050102Z-t-mali-77aa switch unknown"
                           "direct    2 not imported, 0 unfinished, 0 invalid"]}
                {:machine "t-peirce"
                 :lines   ["inflight  r1 switch t-peirce by t3 thread-9, activate, since 2026-12-03T09:28:00Z" "hold      none"
                           "direct    0 not imported, 0 unfinished, 0 invalid"]}
                {:machine "t-quine" :lines idle}])]
    (is (= ["MACHINE   STATE   LAST DEPLOY           AGE     COMMIT"
            "t-dewey   idle    ✓ switch immich-home  1h ago  e4a9daf2"
            "t-mali    ✗ held  ? switch unknown      4h ago"
            "  held since 4h ago by run 20261203T050102Z-t-mali-77aa: lost t-mali"
            "  → check t-mali, then deploy release t-mali --reason \"...\""
            "  ! 2 direct runs not imported → deploy import"
            "t-peirce  ● busy  -"
            "  switch t-peirce by t3 thread-9, at activate, started 2m ago (run r1)"
            "t-quine   idle    -"
            ""
            "4 machines: 1 busy, 1 held"]
           lines))))

(deftest shows-a-failed-target-behind-a-newer-success
  (is (= ["MACHINE  STATE  LAST DEPLOY  AGE     COMMIT"
          "t-dewey  idle   ✓ switch     1h ago  e4a9daf2"
          "  ✗ switch immich-home failed, 1h ago (run 20261203T074912Z-immich-home-3aee)"
          "  ? test paperless-home unknown, 1d ago (run 20261202T074912Z-paperless-home-1111)"
          "t-quine  idle   -"
          ""
          "2 machines, all idle"]
         (human/status-lines
          plain now
          [{:machine "t-dewey"
            :lines   (into idle ["last      immich-home 20261203T074912Z-immich-home-3aee switch failed"
                                 "last      paperless-home 20261202T074912Z-paperless-home-1111 test unknown"
                                 "last      t-ok 20261203T070000Z-t-ok-0001 switch succeeded"
                                 "last      t-dewey 20261203T081000Z-t-dewey-0001 switch succeeded"])
            :runs    [{:id "20261203T081000Z-t-dewey-0001" :revision {:short "e4a9daf2"} :finishedAt "2026-12-03T08:20:00Z"}]}
           {:machine "t-quine" :lines idle}]))))

(deftest shows-a-machine-it-could-not-read-as-unread
  (testing "a status a signal cut short is unread, with the facts that came"
    (is (= ["MACHINE   STATE     LAST DEPLOY  AGE  COMMIT"
            "t-dewey   ? unread  -"
            "t-peirce  ● busy    -"
            "  switch t-peirce by t3 thread-9 (run r1)"
            "t-quine   idle      -"
            ""
            "3 machines: 1 busy, 2 unread"]
           (human/status-lines plain now [{:machine "t-dewey" :lines ["inflight  none" "hold      none"] :cut? true}
                                          {:machine "t-peirce" :lines ["inflight  r1 switch t-peirce by t3 thread-9"] :cut? true}
                                          {:machine "t-quine" :lines idle}]))))
  (testing "one machine's status cut short does not say it has no deploys"
    (is (= ["t-dewey  ? unread" "" "last deploys not read" "" "Run 'deploy history <target>' for earlier runs."]
           (human/status-lines plain now [{:machine "t-dewey" :lines ["inflight  none"] :cut? true}])))))

(deftest shows-status-without-the-run-records
  (is (= ["MACHINE   STATE  LAST DEPLOY"
          "t-dewey   idle   ✓ switch"
          "t-peirce  idle   -"
          "commit and age unavailable"
          ""
          "2 machines, all idle"]
         (human/status-lines plain now [{:machine "t-dewey" :lines (conj idle "last      t-dewey 20261203T081000Z-t-dewey-0001 switch succeeded")}
                                        {:machine "t-peirce" :lines idle}]
                             :records? false)))
  (is (= ["t-dewey  idle" "" "TARGET   LAST DEPLOY" "t-dewey  ✓ switch" "commit and age unavailable" ""
          "Run 'deploy history <target>' for earlier runs."]
         (human/status-lines plain now [{:machine "t-dewey" :lines (conj idle "last      t-dewey 20261203T081000Z-t-dewey-0001 switch succeeded")}]
                             :records? false))))

(deftest shows-one-machine-by-target
  (is (= ["t-dewey  idle"
          ""
          "TARGET       LAST DEPLOY    AGE     COMMIT"
          "immich-home  ✗ test failed  1h ago  e4a9daf2 immich: 2.3.1"
          "t-dewey      ✓ switch       2d ago"
          ""
          "Run 'deploy history <target>' for earlier runs."]
         (human/status-lines plain now
                             [{:machine "t-dewey"
                               :lines   (into idle ["last      t-dewey 20261201T074912Z-t-dewey-0001 switch succeeded"
                                                    "last      immich-home 20261203T074912Z-immich-home-3aee test failed"])
                               :runs    [{:id "20261203T074912Z-immich-home-3aee" :revision {:short "e4a9daf2" :subject "immich: 2.3.1"}}]}])))
  (testing "a status Swamp could not give is a problem, named"
    (is (= ["t-dewey  ? unread" "  swamp: Lock timed out" "" "last deploys not read" "" "Run 'deploy history <target>' for earlier runs."]
           (human/status-lines plain now [{:machine "t-dewey" :lines [] :problem "Lock timed out"}])))))

(deftest shows-history-one-run-a-line
  (let [r {:id "20261203T081152Z-t-witt-fe0f" :target "t-witt" :machine "t-witt" :kind "host" :action "switch"
           :outcome "succeeded" :revision {:short "f810395e" :date "2026-12-03" :subject "flake: update"}
           :by {:actor "agent" :label "t3 97f51de6-5d28-45fb-8f71-a595bc964a32"} :path "swamp"
           :startedAt "2026-12-03T08:11:52.681Z" :finishedAt "2026-12-03T08:12:30.181Z"
           :changes ["hello: 1.0 → 1.1, 1.0 KiB"]}]
    (is (= ["AGE     TARGET  ACTION  RESULT       COMMIT    BY           RUN"
            "1h ago  t-witt  switch  ✓ succeeded  f810395e  t3 97f51de6  20261203T081152Z-t-witt-fe0f"
            ""
            "Run 'deploy history <run>' for one run's details."]
           (human/history-lines plain now [r])))
    (testing "one run's card has every fact and its changes"
      (let [lines (human/run-lines plain now r)]
        (is (= "20261203T081152Z-t-witt-fe0f" (first lines)))
        (is (some #{"  result   ✓ succeeded in 37.5 s"} lines) (str/join "\n" lines))
        (is (some #{"  by       t3 97f51de6-5d28-45fb-8f71-a595bc964a32 (agent)"} lines))
        (is (= ["1 package changed, +1.0 KiB" "hello  1.0  →  1.1  +1.0 KiB"] (take-last 2 lines)))))
    (testing "a card says what the checks could not tell and a pending reboot"
      (let [lines (human/run-lines plain now (assoc r :checks {:rebootPending true :incomplete ["stoppedUnits" "userManagers"]}))]
        (is (= ["  reboot   ! needed for the new kernel" "  checks   ! unknown: stopped units, user managers"]
               (filter #(re-find #"^  (reboot|checks) " %) lines))
            (str/join "\n" lines))))))
