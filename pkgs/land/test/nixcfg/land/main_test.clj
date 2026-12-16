(ns nixcfg.land.main-test
  (:require
   [babashka.classpath :as cp]
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [nixcfg.land.core :as core]))

(def ^:private identity-env
  {"GIT_AUTHOR_NAME" "Test" "GIT_AUTHOR_EMAIL" "test@example.invalid"
   "GIT_COMMITTER_NAME" "Test" "GIT_COMMITTER_EMAIL" "test@example.invalid" "GIT_CONFIG_NOSYSTEM" "1"})

(defn- git [dir & args]
  (let [{:keys [exit out err]} (apply p/shell {:dir (str dir) :extra-env identity-env :out :string :err :string :continue true}
                                      "git" args)]
    (when-not (zero? exit) (throw (ex-info (str "git " (str/join " " args) ": " err) {})))
    (str/trim out)))

(defn- commit! [dir file text message]
  (spit (str (fs/path dir file)) text)
  (git dir "add" file)
  (git dir "commit" "-q" "-m" message)
  (git dir "rev-parse" "HEAD"))

(defn- repo! [home name]
  (let [dir (fs/path home name)]
    (fs/create-dirs dir)
    (git dir "init" "-q" "-b" "main")
    (commit! dir "README" name "init")
    (git dir "checkout" "-q" "-b" "operator")
    (git dir "worktree" "add" "-q" ".worktrees/main" "main")
    (str dir)))

(def ^:private git-wrapper
  "A `git` for `land` that runs the real one. Before a `git merge-base` it checks out the branch that file
  `switch-at-merge-base` names; before a `git status` it creates `git-held` and waits for `release-git`
  when `hold-at-status` exists. Each file is used once."
  "#!/bin/sh
f=\"$LAND_FAKE\"
if [ \"$1\" = merge-base ] && [ -e \"$f/switch-at-merge-base\" ]; then
  b=$(cat \"$f/switch-at-merge-base\"); rm -f \"$f/switch-at-merge-base\"
  \"$LAND_REAL_GIT\" checkout -q \"$b\"
fi
if [ \"$1\" = status ] && [ -e \"$f/hold-at-status\" ]; then
  rm -f \"$f/hold-at-status\"; : > \"$f/git-held\"
  while [ ! -e \"$f/release-git\" ]; do sleep 0.05; done
fi
exec \"$LAND_REAL_GIT\" \"$@\"
")

(defn- world
  "Returns a home with `nixcfg` and `nixcfg-private`, each on branch `operator` with main in
  `.worktrees/main`, a fake `swamp`, a `git` wrapper and the state they keep."
  []
  (let [home (str (fs/create-temp-dir {:prefix "land-test."}))
        fake (str (fs/path home "fake"))
        bin  (fs/path home "bin")]
    (fs/create-dirs fake)
    (fs/create-dirs bin)
    (spit (str (fs/path bin "swamp"))
          "#!/bin/sh\nexec bb --config /dev/null --classpath \"$LAND_TEST_CP\" -m nixcfg.land.fake-swamp \"$@\"\n")
    (spit (str (fs/path bin "git")) git-wrapper)
    (doseq [f ["swamp" "git"]] (fs/set-posix-file-permissions (fs/path bin f) "rwxr-xr-x"))
    {:home    home
     :fake    fake
     :bin     (str bin)
     :public  (repo! home "nixcfg")
     :private (repo! home "nixcfg-private")}))

(defn- env [{:keys [home fake bin]}]
  (merge identity-env
         {"HOME" home "LAND_FAKE" fake "LAND_TEST_CP" (cp/get-classpath) "LAND_REAL_GIT" (str (fs/which "git"))
          "PATH" (str bin ":" (System/getenv "PATH")) "T3CODE_THREAD_ID" ""}))

(defn- land-argv
  "Returns the command that runs `land` from source with `args`, reading the ledger every 50 ms."
  [args]
  (concat ["bb" "--config" "/dev/null" "--classpath" (cp/get-classpath) "-e"
           (str "(require 'nixcfg.land.main)"
                "(alter-var-root #'nixcfg.land.main/poll-ms (constantly 50))"
                "(apply nixcfg.land.main/-main *command-line-args*)")]
          args))

(defn- land-as
  "Runs `land` with `args` in `dir` inside T3 thread `thread`, or outside T3 when it is blank, and
  returns its exit code and output."
  [w thread dir & args]
  (apply p/shell {:dir (str dir) :extra-env (assoc (env w) "T3CODE_THREAD_ID" thread) :out :string :err :string
                  :continue true}
         (land-argv args)))

(defn- land
  "Runs `land` with `args` in `dir` outside T3 and returns its exit code and output."
  [w dir & args]
  (apply land-as w "" dir args))

(defn- start-land
  "Starts `land` with `args` in `dir` and returns its process."
  [w dir & args]
  (apply p/process {:dir (str dir) :extra-env (env w) :out :string :err :string} (land-argv args)))

(defn- start-land-to
  "Starts `land` with `args` in `dir`, writing its output to file `log`, and returns its process."
  [w dir log & args]
  (apply p/process {:dir (str dir) :extra-env (env w) :out (fs/file log) :err :string} (land-argv args)))

(defn- await!
  "Waits up to ten seconds for `(ready?)`."
  [ready?]
  (loop [n 0]
    (when (and (< n 400) (not (ready?)))
      (Thread/sleep 25)
      (recur (inc n)))))

(defn- interrupt!
  "Sends SIGINT to `proc` once `(ready?)`, and returns its exit code and output."
  [proc ready?]
  (await! ready?)
  (p/shell "kill" "-INT" (str (.pid (:proc proc))))
  @proc)

(defn- script! [{:keys [fake]} steps] (spit (str (fs/path fake "script.edn")) (pr-str steps)))

(defn- touch! [{:keys [fake]} name & [text]] (spit (str (fs/path fake name)) (or text "")))

(defn- ledger [{:keys [fake]}]
  (let [f (fs/path fake "ledger.json")]
    (when (fs/exists? f) (json/parse-string (slurp (str f)) true))))

(defn- ledger! [{:keys [fake]} l] (spit (str (fs/path fake "ledger.json")) (json/generate-string l)))

(defn- queue-steps!
  "Lets the fake queue take `steps` while no `land` runs."
  [w steps]
  (script! w steps)
  (dotimes [_ (count steps)]
    (p/shell {:extra-env (env w) :out :string} (str (fs/path (:bin w) "swamp")) "data" "get" "land-queue" "ledger" "--json")))

(defn- calls [{:keys [fake]}]
  (let [f (fs/path fake "calls.edn")]
    (if (fs/exists? f) (mapv edn/read-string (str/split-lines (slurp (str f)))) [])))

(defn- submits [w]
  (for [{:keys [args]} (calls w) :when (= "submit" (nth args 3 nil))]
    (json/parse-string (nth args 7) true)))

(defn- lines [out] (str/split-lines out))

(defn- said [out label] (some #(when (str/starts-with? % (str (format "%-9s" label) " ")) (subs % 10)) (lines out)))

(defn- labels [out] (map #(str/trimr (subs % 0 (min 9 (count %)))) (lines out)))

(defn- said-all [out label] (keep #(when (str/starts-with? % (str (format "%-9s" label) " ")) (subs % 10)) (lines out)))

(defn- labelled? [out] (every? #(re-matches #"[a-z]{1,9} +\S.*" %) (lines out)))

(defn- subjects [repo ref] (str/split-lines (git repo "log" "--format=%s" ref)))

(defn- tip [repo] (git repo "rev-parse" "refs/heads/operator"))

(defn- main-wt [repo] (fs/path repo ".worktrees" "main"))

(deftest help-reads-nothing
  (let [w (world)]
    (doseq [args [["--help"] ["-h"]]]
      (let [{:keys [exit out]} (apply p/shell {:dir (:public w) :extra-env (env w) :out :string :continue true}
                                      (System/getenv "LAND") args)]
        (is (= 0 exit))
        (is (str/starts-with? out "Usage: land [OPTIONS]"))))
    (is (= [] (calls w)))))

(deftest refuses-unknown-options-and-arguments
  (let [w (world)]
    (doseq [args [["--force"] ["now"]]]
      (let [{:keys [exit out]} (apply land w (:public w) args)]
        (is (= 1 exit) (pr-str args))
        (is (said out "error"))
        (is (= "land --help" (said out "next")))))
    (is (= [] (calls w)))))

(deftest refuses-what-it-must-not-land
  (let [w (world)]
    (testing "outside the two repositories"
      (let [other (fs/path (:home w) "other")]
        (fs/create-dirs other)
        (git other "init" "-q")
        (let [{:keys [exit out]} (land w other)]
          (is (= 1 exit))
          (is (str/starts-with? (said out "error") "not in a checkout of ~/nixcfg or ~/nixcfg-private")))))
    (testing "main and a detached HEAD"
      (is (= "this is main; land lands a branch" (said (:out (land w (main-wt (:public w)))) "error")))
      (git (:public w) "checkout" "-q" "--detach")
      (is (str/starts-with? (said (:out (land w (:public w))) "error") "HEAD is detached"))
      (git (:public w) "checkout" "-q" "operator"))
    (testing "a worktree of the queue"
      (git (:private w) "worktree" "add" "-q" "-b" "queue/candidate" ".worktrees/candidate" "main")
      (let [{:keys [exit out]} (land w (fs/path (:private w) ".worktrees" "candidate"))]
        (is (= 1 exit))
        (is (= "~/nixcfg-private/.worktrees/candidate belongs to the land queue" (said out "error")))))
    (testing "a branch the other repository has checked out in a worktree of the queue"
      (git (:public w) "worktree" "add" "-q" "-b" "update/inputs" ".worktrees/daily-update" "main")
      (git (:private w) "checkout" "-q" "-b" "update/inputs")
      (let [{:keys [exit out]} (land w (:private w))]
        (is (= 1 exit))
        (is (= "update/inputs is checked out in ~/nixcfg/.worktrees/daily-update, which belongs to the land queue"
               (said out "error"))))
      (git (:private w) "checkout" "-q" "operator"))
    (testing "a merge commit main lacks"
      (git (:public w) "checkout" "-q" "-b" "side" "main")
      (commit! (:public w) "s" "s" "s: add")
      (git (:public w) "checkout" "-q" "operator")
      (commit! (:public w) "a" "a" "a: add")
      (git (:public w) "merge" "-q" "--no-ff" "-m" "merge side" "side")
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 1 exit))
        (is (= "operator in ~/nixcfg has a merge commit main lacks" (said out "error")))))
    (is (empty? (submits w)))))

(deftest nothing-to-land
  (let [w (world)]
    (testing "a branch without commits"
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit))
        (is (= "nothing to land: operator has no commits main lacks" (said out "land")))))
    (testing "a commit whose patch main has already"
      (let [sha (commit! (:public w) "a" "a" "a: add")]
        (git (main-wt (:public w)) "cherry-pick" "-x" sha)
        (let [{:keys [exit out]} (land w (:public w))]
          (is (= 0 exit))
          (is (str/starts-with? (said out "land") "nothing to land")))))
    (is (empty? (submits w)))))

(deftest lands-one-repository
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")]
    (spit (str (fs/path (:public w) "scratch")) "untracked")
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land w (:public w))
          id                 (said out "id")
          [input]            (submits w)]
      (is (= 0 exit) out)
      (is (labelled? out) out)
      (is (= "operator" (said out "branch")))
      (is (= (str "1 commit, tip " (subs sha 0 12)) (said out "public")))
      (testing "the private branch has no commits main lacks, so it stays out"
        (is (= {:id id :by "casey" :public "operator"} input)))
      (is (= (core/land-id "operator" {:public sha}) id))
      (is (= sha (get-in (ledger w) [:submissions 0 :public :tip])))
      (is (= "run run-1" (said out "landing")))
      (is (= id (said out "landed")))
      (is (re-matches #"[0-9a-f]{12} \d{4}-\d{2}-\d{2} a: add" (last (said-all out "public"))))
      (testing "untracked files do not keep the branch from its rebase"
        (is (= "operator onto main in ~/nixcfg" (said out "rebased")))
        (is (= (git (:public w) "rev-parse" "main") (tip (:public w))))
        (is (= "untracked" (slurp (str (fs/path (:public w) "scratch"))))))
      (is (every? #(= (str (main-wt (:private w))) (:cwd %)) (calls w)) "Swamp runs in the private main worktree"))))

(def ^:private thread-a "0b5c3c84-6f1e-4d7a-9a3e-2f4b8d1c9e70")

(def ^:private thread-b "5d2a9e41-3c7b-4f08-b6e1-9a0c7d4e2f13")

(def ^:private delegate "thread:delegated-task:command%3A4f1c9e2a-land-retry")

(deftest names-the-t3-thread-that-lands
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land-as w thread-a (:public w))]
      (is (= 0 exit) out)
      (is (= (str "t3 " thread-a) (:by (first (submits w))))))))

(deftest trims-the-thread-id
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land-as w (str thread-a "\n") (:public w))]
      (is (= 0 exit) out)
      (is (= (str "t3 " thread-a) (:by (first (submits w))))))))

(deftest refuses-a-thread-id-with-whitespace
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (let [{:keys [exit out]} (land-as w "thread one" (:public w))]
      (is (= 1 exit) out)
      (is (= "T3CODE_THREAD_ID holds whitespace; land names a T3 thread by an id without any" (said out "error")))
      (is (empty? (submits w))))))

(deftest a-delegate-retries-its-rejection
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")
        id  (core/land-id "operator" {:public sha})]
    (script! w [["begin"] ["rejected" "Lint failed: nixfmt"]])
    (let [{:keys [exit out]} (land-as w delegate (:public w))]
      (is (= 1 exit) out)
      (is (= "Lint failed: nixfmt" (said out "rejected"))))
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land-as w delegate (:public w) "--retry")]
      (is (= 0 exit) out)
      (is (= [(str "t3 " delegate)] (distinct (map :by (submits w)))))
      (is (= [id (str id "-r1")] (map :id (submits w)))))))

(deftest lands-a-pair-and-rebases-only-here
  (let [w     (world)
        wt    (fs/path (:private w) ".worktrees" "feature")
        pubwt (fs/path (:home w) "pub-feature")
        _     (git (:private w) "worktree" "add" "-q" "-b" "feature" (str wt) "main")
        _     (git (:public w) "worktree" "add" "-q" "-b" "feature" (str pubwt) "main")
        priv  (commit! wt "p" "p" "p: add")
        pub   (commit! pubwt "q" "q" "q: add")]
    (script! w [["begin"] ["promote-public"] ["landed"]])
    (let [{:keys [exit out]} (land w wt)
          id                 (said out "id")
          [input]            (submits w)]
      (is (= 0 exit) out)
      (is (= (core/land-id "feature" {:public pub :private priv}) id))
      (is (= {:id id :by "casey" :public "feature" :private "feature"} input))
      (is (some #(re-find #"flake: update nixcfg for " %) (said-all out "private")))
      (is (= ["feature onto main in ~/nixcfg-private/.worktrees/feature"] (said-all out "rebased")))
      (is (= (str "rebase feature in ~/pub-feature: git rebase --onto refs/heads/main " (subs pub 0 12)) (said out "next"))
          "the hint names the worktree that has the branch, not the primary checkout")
      (is (= pub (git pubwt "rev-parse" "HEAD")) "the public worktree is not touched"))))

(deftest later-commits-stay-out
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (touch! w "commit-after-submit" (:public w))
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land w (:public w))]
      (is (= 0 exit) out)
      (is (= ["a: add" "init"] (subjects (:public w) "main")) "the commit made after the submit did not land")
      (is (= ["later work" "a: add" "init"] (subjects (:public w) "operator")))
      (is (= "operator onto main in ~/nixcfg" (said out "rebased"))))))

(deftest reports-a-branch-that-moved-before-the-queue-read-it
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")]
    (touch! w "move-before-submit" (:public w))
    (let [{:keys [exit out]} (land w (:public w))
          queued             (get-in (ledger w) [:submissions 0 :public :tip])]
      (is (= 1 exit) out)
      (is (not= sha queued))
      (is (= (str "the queue holds " (subs queued 0 12) ", land read " (subs sha 0 12)) (last (said-all out "public"))))
      (is (= "operator moved between land reading it and the queue reading it" (said out "error")))
      (is (str/ends-with? (said out "next") "stays submitted; withdraw it unless those commits should land"))
      (is (= "queued" (get-in (ledger w) [:submissions 0 :state]))))))

(deftest leaves-a-dirty-worktree-alone
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (spit (str (fs/path (:public w) "README")) "edited")
    (script! w [["landed"]])
    (let [before             (tip (:public w))
          {:keys [exit out]} (land w (:public w))]
      (is (= 0 exit) out)
      (is (= "operator in ~/nixcfg has uncommitted changes; not rebased" (said out "kept")))
      (is (= before (tip (:public w))))
      (is (= "edited" (slurp (str (fs/path (:public w) "README"))))))))

(deftest rerun-after-a-landing
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")
        id  (core/land-id "operator" {:public sha})]
    (testing "Ctrl-C while queued stops waiting and leaves the submission"
      (let [proc               (start-land w (:public w))
            {:keys [exit out]} (interrupt! proc #(<= 3 (count (calls w))))
            id                 (said out "id")]
        (is (= 130 exit) out)
        (is (= (str "stopped waiting; " id " goes on") (said out "interrupt")))
        (is (= "land shows the result" (said out "next")))))
    (testing "the queue lands it while land does not run; land again says what landed, rebases and submits nothing"
      (queue-steps! w [["begin"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= ["branch" "landed" "public" "private" "land" "rebased"] (labels out)))
        (is (= id (said out "landed")))
        (is (re-matches #"[0-9a-f]{12} \d{4}-\d{2}-\d{2} a: add" (said out "public")))
        (is (= "nothing to land: operator has no commits main lacks" (said out "land")))
        (is (= "operator onto main in ~/nixcfg" (said out "rebased")))
        (is (= (git (:public w) "rev-parse" "main") (tip (:public w))))
        (is (= 1 (count (submits w))))))
    (testing "a landed commit whose patch differs from the branch's is not submitted again"
      (let [wt (main-wt (:public w))]
        (git (:public w) "reset" "-q" "--hard" sha)
        (spit (str (fs/path wt "a")) "a, resolved")
        (git wt "commit" "-q" "-a" "--amend" "-m" "a: add")
        (is (= "+" (subs (git (:public w) "cherry" "main" "operator") 0 1)))
        (let [{:keys [exit out]} (land w (:public w))]
          (is (= 0 exit) out)
          (is (str/starts-with? (said out "land") "nothing to land"))
          (is (= "operator onto main in ~/nixcfg" (said out "rebased")))
          (is (= (git (:public w) "rev-parse" "main") (tip (:public w))))
          (is (= [id] (map :id (submits w)))))))))

(deftest interrupt-before-the-submit-is-acknowledged
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (touch! w "hold-reply")
    (let [proc               (start-land w (:public w))
          {:keys [exit out]} (interrupt! proc #(fs/exists? (fs/path (:fake w) "submit-held")))
          id                 (said out "id")]
      (is (= 130 exit) out)
      (is (= (str "stopped; " id " may have been submitted") (said out "interrupt")))
      (is (= "land again is safe: it follows the submission or makes it" (said out "next")))
      (touch! w "release-submit")
      (script! w [["begin"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= (str id " (landing, submitted before)") (said out "id")))
        (is (= id (said out "landed")))
        (is (= 1 (count (submits w))))))))

(deftest reports-the-pause-while-waiting
  (testing "a frozen queue parks the submission at begin"
    (let [w (world)]
      (commit! (:public w) "a" "a" "a: add")
      (ledger! w {:queue {:paused {:reason "frozen" :by "casey" :detail "maintenance"}} :submissions [] :ids []})
      (script! w [["begin"] ["unpause"] ["begin"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= "the queue parked it; it goes on when the pause clears" (said out "parked")))
        (is (= "frozen by casey: maintenance" (said out "paused")))
        (is (= "the queue is no longer paused" (said out "resumed")))
        (is (said out "landed")))))
  (testing "a paused promotion is no rejection"
    (let [w (world)]
      (commit! (:public w) "a" "a" "a: add")
      (script! w [["begin"] ["promote-public"] ["push-pending" "push of public main failed"] ["unpause"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= "push-pending by queue: push of public main failed" (said out "paused")))
        (is (nil? (said out "rejected")))
        (is (said out "landed"))))))

(deftest follows-a-landing-sent-back-alone
  (testing "a batch that fails sends it back; land waits and says its run alone"
    (let [w (world)]
      (commit! (:public w) "a" "a" "a: add")
      (script! w [["begin"] ["requeue"] ["begin" "run-2"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= ["run run-1" "run run-2"] (said-all out "landing")) out)
        (is (= ["landing" "queued" "landing" "landed"] (filter #{"landing" "queued" "landed"} (labels out))) out)
        (is (nil? (said out "rejected")))
        (is (said out "landed")))))
  (testing "a requeue between two reads still shows the new run"
    (let [w (world)]
      (commit! (:public w) "a" "a" "a: add")
      (script! w [["begin"] ["requeue-begin" "run-2"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= ["run run-1" "run run-2"] (said-all out "landing")) out)
        (is (said out "landed"))))))

(deftest a-rejection-waits-for-retry
  (let [w     (world)
        wt    (fs/path (:private w) ".worktrees" "feature")
        pubwt (fs/path (:home w) "pub-feature")
        _     (git (:private w) "worktree" "add" "-q" "-b" "feature" (str wt) "main")
        _     (git (:public w) "worktree" "add" "-q" "-b" "feature" (str pubwt) "main")
        priv  (commit! wt "p" "p" "p: add")
        pub   (commit! pubwt "q" "q" "q: add")
        id    (core/land-id "feature" {:public pub :private priv})]
    (script! w [["begin"] ["rejected" "Lint failed: nixfmt"]])
    (let [{:keys [exit out]} (land w wt)]
      (is (= 1 exit) out)
      (is (= "Lint failed: nixfmt" (said out "rejected")))
      (is (= "land --retry, or commit a fix" (said out "next"))))
    (testing "the public commit lands on its own; plain land still submits nothing"
      (git (main-wt (:public w)) "cherry-pick" "-x" pub)
      (is (str/starts-with? (git pubwt "cherry" "main" "feature") "-"))
      (let [{:keys [exit out]} (land w wt)]
        (is (= 1 exit) out)
        (is (= (str id ": Lint failed: nixfmt") (said out "rejected")))
        (is (= "land --retry, or commit a fix" (said out "next")))
        (is (= 1 (count (submits w))))))
    (testing "land --retry submits the same pair again under a new id"
      (script! w [["begin"] ["landed"]])
      (let [{:keys [exit out]} (land w wt "--retry")
            input              (last (submits w))]
        (is (= 0 exit) out)
        (is (= {:id (str id "-r1") :by "casey" :public "feature" :private "feature"} input))
        (is (= {:public {:branch "feature" :tip pub} :private {:branch "feature" :tip priv}}
               (select-keys (core/submission (ledger w) (str id "-r1")) [:public :private])))))
    (testing "land --retry after a landing refuses"
      (let [{:keys [exit out]} (land w wt "--retry")]
        (is (= 1 exit))
        (is (= (str "land --retry submits a rejected or withdrawn attempt again; " id "-r1 is landed")
               (said out "error")))))))

(deftest concurrent-retries-pick-one-id
  (let [w     (world)
        wt    (fs/path (:private w) ".worktrees" "feature")
        pubwt (fs/path (:public w) ".worktrees" "feature")
        _     (git (:private w) "worktree" "add" "-q" "-b" "feature" (str wt) "main")
        _     (git (:public w) "worktree" "add" "-q" "-b" "feature" (str pubwt) "main")
        priv  (commit! wt "p" "p" "p: add")
        pub   (commit! pubwt "q" "q" "q: add")
        id    (core/land-id "feature" {:public pub :private priv})]
    (script! w [["begin"] ["withdrawn"]])
    (is (= 1 (:exit (land w wt))))
    (script! w [])
    (touch! w "hold-submit")
    (let [log-a     (str (fs/path (:home w) "a.log"))
          log-b     (str (fs/path (:home w) "b.log"))
          first-one (start-land-to w pubwt log-a "--retry")]
      (await! #(fs/exists? (fs/path (:fake w) "submit-held")))
      (let [second-one (start-land-to w wt log-b "--retry")]
        (await! #(or (< 2 (count (submits w))) (str/includes? (slurp log-b) "waiting for it")))
        (touch! w "release-submit")
        (await! #(or (< 2 (count (submits w))) (str/includes? (slurp log-b) "submitted before")))
        (script! w [["begin"] ["landed"]])
        (let [a @first-one b @second-one]
          (is (= 0 (:exit a)) (slurp log-a))
          (is (= 0 (:exit b)) (slurp log-b))
          (is (= [(str id "-r1")] (map :id (rest (submits w)))))
          (is (= [id (str id "-r1")] (:ids (ledger w)))))))))

(deftest following-names-the-side-it-leaves-out
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (is (= 130 (:exit (interrupt! (start-land w (:public w)) #(<= 3 (count (calls w)))))))
    (let [q (commit! (:private w) "q" "q" "q: add")]
      (script! w [["begin"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= (str "private " (subs q 0 12) " not in this landing; run land again after it finishes")
               (said out "note")))
        (is (= 1 (count (submits w))))))))

(deftest an-unchanged-half-waits-for-retry
  (let [w     (world)
        wt    (fs/path (:private w) ".worktrees" "feature")
        pubwt (fs/path (:home w) "pub-feature")
        _     (git (:private w) "worktree" "add" "-q" "-b" "feature" (str wt) "main")
        _     (git (:public w) "worktree" "add" "-q" "-b" "feature" (str pubwt) "main")
        priv  (commit! wt "p" "p" "p: add")
        pub   (commit! pubwt "q" "q" "q: add")
        id    (core/land-id "feature" {:public pub :private priv})]
    (script! w [["begin"] ["rejected" "Lint failed: nixfmt"]])
    (is (= 1 (:exit (land w wt))))
    (git (main-wt (:public w)) "cherry-pick" "-x" pub)
    (git pubwt "reset" "-q" "--hard" "refs/heads/main")
    (script! w [["begin"] ["landed"]])
    (testing "the public half landed and its branch moved; the private half is unchanged"
      (let [{:keys [exit out]} (land w wt)]
        (is (= 1 exit) out)
        (is (= (str id ": Lint failed: nixfmt") (said out "rejected")))
        (is (= "land --retry, or commit a fix" (said out "next")))
        (is (= 1 (count (submits w))))))
    (testing "a fix on one side lands the branch as it is now, with the unchanged side"
      (let [fix (commit! pubwt "q" "q2" "q: fix")
            {:keys [exit out]} (land w wt)]
        (is (= 0 exit) out)
        (is (= 2 (count (submits w))))
        (is (= {:public fix :private priv} (core/tips (last (:submissions (ledger w))))) out)))))

(deftest rebases-only-the-branch-it-checked
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (git (:public w) "checkout" "-q" "-b" "other")
    (let [other (commit! (:public w) "b" "b" "b: add")]
      (git (:public w) "checkout" "-q" "operator")
      (touch! w "switch-at-merge-base" "other")
      (script! w [["begin"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= "~/nixcfg no longer has operator checked out; not rebased" (said out "kept")))
        (is (nil? (said out "rebased")))
        (is (= other (git (:public w) "rev-parse" "refs/heads/other")))))))

(deftest interrupt-after-the-landing
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (touch! w "hold-at-status")
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (interrupt! (start-land w (:public w)) #(fs/exists? (fs/path (:fake w) "git-held")))
          id                 (said out "id")]
      (touch! w "release-git")
      (is (= 130 exit) out)
      (is (= id (said out "landed")))
      (is (= (str "stopped; " id " is finished (landed)") (said out "interrupt")))
      (is (= "land shows the result" (said out "next"))))))

(defn- merge-branch!
  "Gives branch `operator` of `repo` a commit and a merge commit that main lacks, and returns its tip."
  [repo]
  (git repo "checkout" "-q" "-b" "side" "main")
  (commit! repo "s" "s" "s: add")
  (git repo "checkout" "-q" "operator")
  (commit! repo "a" "a" "a: add")
  (git repo "merge" "-q" "--no-ff" "-m" "merge side" "side")
  (tip repo))

(defn- ended!
  "Writes a ledger whose one submission, `id`, withdrew `tip` of public branch `operator`."
  [w id tip & {:as more}]
  (ledger! w {:queue {:paused nil} :ids [id]
              :submissions [(merge {:id id :by "casey" :state "withdrawn" :reason "Withdrawn by casey."
                                    :public {:branch "operator" :tip tip}}
                                   more)]}))

(def ^:private handoffs
  "Who made an attempt, and the T3 thread that takes it over, blank for Casey."
  [["casey" thread-a]
   [(str "t3 " thread-a) ""]
   [(str "t3 " thread-a) thread-b]])

(deftest retries-an-attempt-whoever-made-it
  (doseq [[made thread] handoffs]
    (testing (str made " to " (if (seq thread) thread "casey"))
      (let [w   (world)
            sha (commit! (:public w) "a" "a" "a: add")
            id  (core/land-id "operator" {:public sha})]
        (ended! w id sha :by made :state "rejected" :reason "Lint failed: nixfmt")
        (script! w [["begin"] ["landed"]])
        (let [{:keys [exit out]} (land-as w thread (:public w) "--retry")]
          (is (= 0 exit) out)
          (is (= [{:id (str id "-r1") :by (if (seq thread) (str "t3 " thread) "casey") :public "operator"}]
                 (submits w))))))))

(deftest follows-an-open-attempt-whoever-made-it
  (doseq [[made thread] handoffs]
    (testing (str made " to " (if (seq thread) thread "casey"))
      (let [w   (world)
            sha (commit! (:public w) "a" "a" "a: add")
            id  (core/land-id "operator" {:public sha})]
        (ended! w id sha :by made :state "queued" :reason nil)
        (script! w [["begin"] ["landed"]])
        (let [{:keys [exit out]} (land-as w thread (:public w))]
          (is (= 0 exit) out)
          (is (= (str id " (landing, submitted before)") (said out "id")))
          (is (empty? (submits w))))))))

(deftest a-manual-request-hides-no-attempt-of-land
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")
        id  (core/land-id "operator" {:public sha})
        cli {:id id :by "casey" :state "rejected" :reason "Lint failed: nixfmt" :public {:branch "operator" :tip sha}}]
    (ledger! w {:queue {:paused nil} :ids [id "20261203-operator"]
                :submissions [cli (assoc cli :id "20261203-operator" :by (str "t3 " delegate))]})
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land w (:public w) "--retry")]
      (is (= 0 exit) out)
      (is (= [{:id (str id "-r1") :by "casey" :public "operator"}] (submits w))))))

(deftest follows-an-open-request-casey-made-by-hand
  (doseq [[label run] [["run by Casey" #(land %1 %2)] ["run in a T3 thread" #(land-as %1 thread-a %2)]]]
    (testing label
      (let [w   (world)
            sha (commit! (:public w) "a" "a" "a: add")]
        (ended! w "20261203-operator" sha :state "parked" :reason "queue paused: frozen")
        (script! w [["begin"] ["landed"]])
        (let [{:keys [exit out]} (run w (:public w))]
          (is (= 0 exit) out)
          (is (= "20261203-operator (landing, submitted before)" (said out "id")))
          (is (empty? (submits w))))))))

(deftest attempts-of-others-stay-out
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")]
    (ended! w "fix-thing" sha :by "claude" :state "rejected" :reason "Lint failed: nixfmt")
    (let [{:keys [exit out]} (land w (:public w) "--retry")]
      (is (= 1 exit) out)
      (is (= "the ledger holds no submission of operator to retry" (said out "error"))))))

(deftest retry-refuses-a-merge-commit
  (let [w   (world)
        sha (merge-branch! (:public w))]
    (ended! w (core/land-id "operator" {:public sha}) sha)
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land w (:public w) "--retry")]
      (is (= 1 exit) out)
      (is (= "operator in ~/nixcfg has a merge commit main lacks" (said out "error")))
      (is (empty? (submits w))))))

(deftest retries-only-what-land-submitted
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")]
    (script! w [["begin"] ["landed"]])
    (testing "a request Casey made by hand"
      (ended! w "fix-thing" sha :localOnly {:reason "nixbot down"})
      (let [{:keys [exit out]} (land w (:public w) "--retry")]
        (is (= 1 exit) out)
        (is (= "land --retry submits again only what land submitted; fix-thing is not" (said out "error")))
        (is (empty? (submits w)))))
    (testing "a land id whose recorded tips are not the ones it names"
      (let [id (core/land-id "operator" {:public (apply str (repeat 40 "e"))})]
        (ended! w id sha)
        (script! w [["begin"] ["landed"]])
        (let [{:keys [exit out]} (land w (:public w) "--retry")]
          (is (= 1 exit) out)
          (is (= (str "the queue holds " (subs sha 0 12) ", land read other commits") (said out "public")))
          (is (= "operator moved between land reading it and the queue reading it" (said out "error")))
          (is (empty? (submits w))))))))

(deftest retries-no-request-with-settings-land-never-sends
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")
        id  (str (core/land-id "operator" {:public sha}) "-r1")]
    (ended! w id sha :localOnly true)
    (script! w [["begin"] ["landed"]])
    (let [{:keys [exit out]} (land w (:public w) "--retry")]
      (is (= 1 exit) out)
      (is (= (str "land --retry submits again only what land submitted; " id " has settings land never sends")
             (said out "error")))
      (is (empty? (submits w))))))

(deftest a-landed-bad-capture-blocks-nothing-new
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (touch! w "move-before-submit" (:public w))
    (is (= 1 (:exit (land w (:public w)))))
    (let [held (get-in (ledger w) [:submissions 0 :public :tip])]
      (git (main-wt (:public w)) "cherry-pick" "--allow-empty" "--keep-redundant-commits" (str "refs/heads/main.." held))
      (ledger! w (update-in (ledger w) [:submissions 0] assoc :state "landed" :reason "Landed."))
      (git (:public w) "reset" "-q" "--hard" "refs/heads/main"))
    (let [z (commit! (:public w) "z" "z" "z: add")]
      (script! w [["begin"] ["landed"]])
      (let [{:keys [exit out]} (land w (:public w))]
        (is (= 0 exit) out)
        (is (= 2 (count (submits w))))
        (is (= {:public z} (core/tips (last (:submissions (ledger w))))) out)))))

(deftest a-bad-capture-stays-reported
  (let [w (world)]
    (commit! (:public w) "a" "a" "a: add")
    (touch! w "move-before-submit" (:public w))
    (is (= 1 (:exit (land w (:public w)))))
    (script! w [["begin"] ["landed"]])
    (testing "land again while it is open warns again and reports no success"
      (let [{:keys [exit out]} (land w (:public w))
            {:keys [id public]} (get-in (ledger w) [:submissions 0])]
        (is (= 1 exit) out)
        (is (= (str "the queue holds " (subs (:tip public) 0 12) ", land read other commits") (said out "public")))
        (is (= "operator moved between land reading it and the queue reading it" (said out "error")))
        (is (= (str id " stays submitted; withdraw it unless those commits should land") (said out "next")))
        (is (nil? (said out "landed")))
        (is (= 1 (count (submits w))))))))

(deftest overlapping-runs-submit-once
  (let [w     (world)
        pub   (commit! (:public w) "a" "a" "a: add")
        log-a (str (fs/path (:home w) "a.log"))
        log-b (str (fs/path (:home w) "b.log"))]
    (touch! w "hold-submit")
    (let [a (start-land-to w (:public w) log-a)]
      (await! #(fs/exists? (fs/path (:fake w) "submit-held")))
      (let [q (commit! (:private w) "q" "q" "q: add")
            b (start-land-to w (:private w) log-b)]
        (await! #(or (< 1 (count (submits w))) (str/includes? (slurp log-b) "waiting for it")))
        (touch! w "release-submit")
        (await! #(or (< 1 (count (submits w))) (str/includes? (slurp log-b) "submitted before")))
        (script! w [["begin"] ["landed"] ["begin"] ["landed"]])
        (let [ra @a rb @b out-b (slurp log-b)]
          (is (= 0 (:exit ra)) (slurp log-a))
          (is (= 0 (:exit rb)) out-b)
          (is (= [(core/land-id "operator" {:public pub})] (distinct (map :id (submits w)))))
          (is (= (str "private " (subs q 0 12) " not in this landing; run land again after it finishes")
                 (said out-b "note"))))))))

(deftest refuses-an-archived-attempt
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")
        id  (core/land-id "operator" {:public sha})]
    (ledger! w {:queue {:paused nil} :ids [id] :submissions []})
    (let [{:keys [exit out]} (land w (:public w))]
      (is (= 1 exit))
      (is (= (str id " submitted these commits and the ledger no longer keeps it") (said out "error")))
      (is (empty? (submits w))))))

(deftest says-what-swamp-refused
  (let [w   (world)
        sha (commit! (:public w) "a" "a" "a: add")
        id  (core/land-id "operator" {:public sha})]
    (ledger! w {:queue {:paused nil} :ids [id]
                :submissions [{:id id :by "claude" :state "queued" :public {:branch "other" :tip sha}}]})
    (let [{:keys [exit out]} (land w (:public w))]
      (is (= 1 exit))
      (is (= (str "Id " id " is already used by a different request") (said out "swamp")))
      (is (= (str id " may have been submitted; land again is safe") (said out "next"))))))

(deftest submits-an-id-again-as-its-maker
  (let [ledger {:submissions [{:id "land-x-0123456789ab" :by (str "t3 " thread-a)}]}]
    (is (= (str "t3 " thread-a) (core/submitter ledger "land-x-0123456789ab" "casey")))
    (is (= "casey" (core/submitter ledger "land-x-0123456789ab-r1" "casey")))))

(deftest ids
  (testing "valid queue ids, with room for a retry suffix, from any branch name"
    (doseq [branch ["operator" "Feature/Big_Thing" "___" (apply str (repeat 90 "x")) "a..b"]]
      (let [id (core/land-id branch {:public (apply str (repeat 40 "a")) :private (apply str (repeat 40 "b"))})]
        (is (re-matches #"land-[a-z0-9][a-z0-9._-]*-[0-9a-f]{12}" id) id)
        (is (<= (count (str id "-r9999")) 80) id))))
  (testing "the sides are part of the id"
    (let [sha (apply str (repeat 40 "c"))]
      (is (not= (core/land-id "x" {:public sha}) (core/land-id "x" {:private sha})))))
  (testing "a retry takes the next number of its id, archived ids included"
    (let [tips {:public (apply str (repeat 40 "d"))}
          base (core/land-id "x" tips)]
      (is (= (str base "-r3")
             (core/retry-id {:ids [base (str base "-r2") "other-r7"]} "x" {:tips tips}))))))
