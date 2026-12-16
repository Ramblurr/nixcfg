(ns nixcfg.land.main
  "The `land` command: submits the commits of the current branch that main lacks to the land queue,
  waits for the result and says it."
  (:require
   [babashka.cli :as cli]
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.string :as str]
   [nixcfg.land.core :as core])
  (:import
   (java.nio.channels FileChannel)
   (java.nio.file OpenOption StandardOpenOption)))

(def checkouts
  "The primary checkout of each repository, under the home directory. The private flake pins the public
  one as git+file:///home/ramblurr/nixcfg?ref=main."
  {:public "nixcfg" :private "nixcfg-private"})

(def server "ws://127.0.0.1:9090")

(def main-ref "refs/heads/main")

(def protected-worktrees
  "The worktrees the land queue owns, as path suffixes."
  [".worktrees/main" ".worktrees/candidate" ".worktrees/daily-update"])

(def poll-ms
  "How long `land` waits between two reads of the ledger."
  10000)

(def usage
  "Usage: land [OPTIONS]

Land the commits of the current branch that main lacks, through the land queue.
Run it in your own worktree of ~/nixcfg or ~/nixcfg-private. When the other
repository has a branch of the same name with commits main lacks, both land
together. The queue reads the branch tips when land submits; later commits stay
out. land waits for the result, says what landed and then rebases this
worktree's branch onto main when it has no uncommitted changes.

Run land again at any time. While a submission of the branch is open, land
follows it and submits nothing. After a rejection or a withdrawal, land says
why and submits nothing until a side has new commits: commit a fix and run
land, or run land --retry to submit the same commits again. Ctrl-C
stops waiting; the landing goes on.

Options:
      --retry  Submit the rejected or withdrawn commits of this branch again
  -h, --help   Show this help

Exit codes: 0 landed or nothing to land, 1 rejected, withdrawn or an error,
130 interrupted.")

(def spec {:help  {:alias :h :coerce :boolean}
           :retry {:coerce :boolean}})

(defn say
  "Prints `text` labelled `label` as one line, in one write."
  [label text]
  (print (str (format "%-9s" label) " " text "\n"))
  (flush))

(defn- stop! [exit & lines]
  (doseq [[label text] (partition 2 lines)] (say label text))
  (throw (ex-info "stop" {:exit exit})))

(defn- by
  "Returns who lands: the T3 thread this runs in, as `deploy` names it, or Casey."
  []
  (let [thread (System/getenv "T3CODE_THREAD_ID")]
    (if (str/blank? thread)
      "casey"
      (or (core/t3-label thread)
          (stop! 1 "error" "T3CODE_THREAD_ID holds whitespace; land names a T3 thread by an id without any")))))

(def ^:private phase
  "What a Ctrl-C stops: nothing yet, the submit of `:id`, the wait for `:id`, the work after `:id`
  finished in `:state`, or a rebase, which finishes first."
  (atom {:at :start}))

(defn- on-interrupt! []
  (let [{:keys [at id state]} @phase]
    (if (= :rebase at)
      (swap! phase assoc :interrupted true)
      (do (case at
            :submit   (do (say "interrupt" (str "stopped; " id " may have been submitted"))
                          (say "next" "land again is safe: it follows the submission or makes it"))
            :wait     (do (say "interrupt" (str "stopped waiting; " id " goes on"))
                          (say "next" "land shows the result"))
            :finished (do (say "interrupt" (str "stopped; " id " is finished (" state ")"))
                          (say "next" "land shows the result"))
            (say "interrupt" "stopped; nothing submitted"))
          (System/exit 130)))))

(defn- sh [dir & args]
  (apply p/shell {:dir (str dir) :out :string :err :string :continue true} args))

(defn- git [dir & args]
  (let [{:keys [exit out err]} (apply sh dir "git" args)]
    (when-not (zero? exit) (stop! 1 "error" (str "git " (first args) ": " (str/trim err))))
    (str/trim out)))

(defn- git? [dir & args] (zero? (:exit (apply sh dir "git" args))))

(defn- tilde [path]
  (let [home (System/getenv "HOME")]
    (if (and (seq home) (str/starts-with? (str path) (str home "/")))
      (str "~" (subs (str path) (count home)))
      (str path))))

(defn- repos
  "Returns the primary checkout of each repository."
  []
  (let [home (System/getenv "HOME")]
    (when (str/blank? home) (stop! 1 "error" "HOME is not set"))
    (update-vals checkouts #(str (fs/path home %)))))

(defn- checkout-side
  "Returns the side of `repos` that `dir` is a checkout of, or stops."
  [repos dir]
  (let [{:keys [exit out]} (sh dir "git" "rev-parse" "--path-format=absolute" "--git-common-dir")
        common             (when (zero? exit) (str (fs/canonicalize (str/trim out))))]
    (or (some (fn [[side repo]]
                (when (and common (fs/exists? (fs/path repo ".git"))
                           (= common (str (fs/canonicalize (fs/path repo ".git")))))
                  side))
              repos)
        (stop! 1 "error" (str "not in a checkout of " (str/join " or " (map tilde (vals repos))))))))

(defn- head-ref [dir]
  (let [{:keys [exit out]} (sh dir "git" "symbolic-ref" "--quiet" "HEAD")]
    (when (zero? exit) (str/trim out))))

(defn- current-branch [dir]
  (let [ref (head-ref dir)]
    (if (and ref (str/starts-with? ref "refs/heads/"))
      (subs ref (count "refs/heads/"))
      (stop! 1 "error" "HEAD is detached; check out the branch to land"))))

(def ^:private lock
  "The open channel of the lock file while this process holds the lock, or nil."
  (atom nil))

(defn- lock!
  "Takes the lock that lets one `land` at a time read the ledger and submit, a lock file in the git
  directory of `repo`. Says so when it waits for another `land`."
  [repo]
  (let [path (fs/path (git repo "rev-parse" "--path-format=absolute" "--git-common-dir") "land.lock")
        ch   (FileChannel/open path (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/WRITE]))]
    (when-not (.tryLock ch)
      (say "wait" "another land reads the queue; waiting for it")
      (.lock ch))
    (reset! lock ch)))

(defn- unlock! []
  (when-let [^FileChannel ch @lock]
    (reset! lock nil)
    (.close ch)))

(defn- protected? [path]
  (some #(str/ends-with? (str path) (str "/" %)) protected-worktrees))

(defn- worktrees
  "Returns each worktree of `repo` as `{:path :ref}`."
  [repo]
  (let [{:keys [exit out err]} (sh repo "git" "worktree" "list" "--porcelain" "-z")]
    (when-not (zero? exit) (stop! 1 "error" (str "git worktree: " (str/trim err))))
    (for [record (str/split out #"\u0000\u0000")
          :let   [fields (str/split record #"\u0000")]
          :when  (some #(str/starts-with? % "worktree ") fields)]
      {:path (some #(second (re-matches #"(?s)worktree (.+)" %)) fields)
       :ref  (some #(second (re-matches #"(?s)branch (.+)" %)) fields)})))

(defn- check-worktrees!
  "Stops when `dir` or a worktree that has `branch` checked out in a repository of `heads` belongs to
  the land queue."
  [repos heads dir branch]
  (let [top (git dir "rev-parse" "--show-toplevel")]
    (when (protected? top)
      (stop! 1 "error" (str (tilde top) " belongs to the land queue") "next" "run land in your own worktree")))
  (doseq [side (keys heads)
          {:keys [path ref]} (worktrees (repos side))
          :when (and (= ref (str "refs/heads/" branch)) (protected? path))]
    (stop! 1 "error" (str branch " is checked out in " (tilde path) ", which belongs to the land queue"))))

(defn- branch-tip
  "Returns the full OID of `branch` in `repo`, or nil when `repo` has no such branch."
  [repo branch]
  (let [{:keys [exit out]} (sh repo "git" "rev-parse" "--verify" "--quiet" (str "refs/heads/" branch "^{commit}"))]
    (when (zero? exit) (str/trim out))))

(defn- rebase-next
  "Returns where and how to rebase `branch` of `side` onto main after `tip`: in the worktree that has it
  checked out."
  [repos side branch tip]
  (let [ref  (str "refs/heads/" branch)
        cmd  (str "git rebase --onto refs/heads/main " (core/short-sha tip))
        path (some #(when (= ref (:ref %)) (:path %)) (worktrees (repos side)))]
    (if path
      (str "rebase " branch " in " (tilde path) ": " cmd)
      (str "rebase " branch " from a worktree of " (tilde (repos side)) " with " branch " checked out: " cmd))))

(defn- ancestor? [repo a b] (git? repo "merge-base" "--is-ancestor" a b))

(defn- unlanded
  "Returns how many commits of `tip` main lacks, patch-identical ones and those of `since` not counted."
  [repo tip since]
  (->> (apply git repo "cherry" main-ref tip (when since [since]))
       str/split-lines
       (filter #(str/starts-with? % "+"))
       count))

(defn- merges? [repo tip since]
  (seq (apply git repo "rev-list" "--merges" tip (str "^" main-ref) (when since [(str "^" since)]))))

(defn- swamp-dir
  "Returns the private worktree that has main checked out, where Swamp runs."
  [repos]
  (or (some #(when (= main-ref (:ref %)) (:path %)) (worktrees (:private repos)))
      (stop! 1 "error" "no worktree of ~/nixcfg-private has main checked out; Swamp runs there")))

(defn- json-in
  "Returns the JSON object that starts at the first line of `s` beginning with `{`, or nil."
  [s]
  (when-let [text (re-find #"(?ms)^\{.*" (str s))]
    (try (json/parse-string text true) (catch Exception _ nil))))

(defn- swamp-error
  "Returns what Swamp's output says went wrong, in one line."
  [out err]
  (or (some #(let [e (:error (json-in %))] (if (map? e) (:message e) e)) [err out])
      (some->> (str/split-lines (str err)) (keep #(second (re-matches #"Error: (.*)" %))) last)
      (some->> (str/split-lines (str err)) (remove str/blank?) last str/trim)
      "no output"))

(defn- swamp! [dir & args]
  (let [{:keys [exit out err]} (try (apply sh dir "swamp" args)
                                    (catch java.io.IOException e {:exit 127 :err (str "cannot run swamp: " (ex-message e))}))]
    (if (zero? exit)
      (or (json-in out) (throw (ex-info "Swamp printed no JSON" {:swamp true})))
      (throw (ex-info (swamp-error out err) {:swamp true})))))

(defn- swamp-step
  "Returns `(f)`, or stops saying what Swamp said went wrong, then `next-lines`."
  [f & next-lines]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (if (:swamp (ex-data e)) (apply stop! 1 "swamp" (ex-message e) next-lines) (throw e)))))

(defn- read-ledger [dir]
  (:content (swamp! dir "data" "get" "land-queue" "ledger" "--json")))

(defn- rebase-branch!
  "Rebases `branch` of worktree `cwd`, at `before`, onto main after `tip`, and returns false when a failed
  rebase could not be undone."
  [cwd branch ref tip before here]
  (swap! phase assoc :at :rebase)
  (if (git? cwd "rebase" "--no-autostash" "--no-update-refs" "--onto" main-ref tip branch)
    (do (say "rebased" (str branch " onto main in " here)) true)
    (let [aborted (git? cwd "rebase" "--abort")
          after   (git cwd "rev-parse" ref)]
      (if (and aborted (= before after) (= ref (head-ref cwd)))
        (do (say "kept" (str "git rebase failed; aborted, " branch " is unchanged at " (core/short-sha before)))
            (say "next" (str "git rebase --onto refs/heads/main " (core/short-sha tip) " " branch " by hand"))
            true)
        (do (say "error" (str "git rebase failed, then git rebase --abort " (if aborted "succeeded" "failed")
                              "; " branch " is at " (core/short-sha after) ", was " (core/short-sha before)))
            (say "next" (str "git status in " here " shows the rebase; finish or abort it by hand"))
            false)))))

(defn- rebase!
  "Rebases the commits after `tip` of the branch of `ctx` onto main in the worktree `land` runs in, when
  that worktree still has the branch checked out and no uncommitted changes. Returns false when a failed
  rebase could not be undone."
  [{:keys [cwd branch]} tip]
  (unlock!)
  (let [ref  (str "refs/heads/" branch)
        here (tilde (git cwd "rev-parse" "--show-toplevel"))
        gone #(do (say "kept" (str here " no longer has " branch " checked out; not rebased")) true)]
    (cond
      (not= ref (head-ref cwd))
      (gone)

      (seq (git cwd "status" "--porcelain" "--untracked-files=no"))
      (do (say "kept" (str branch " in " here " has uncommitted changes; not rebased")) true)

      (not (ancestor? cwd tip ref))
      (do (say "kept" (str branch " no longer holds " (core/short-sha tip) "; not rebased")) true)

      :else
      (let [before (git cwd "rev-parse" ref)]
        (if (not= ref (head-ref cwd))
          (gone)
          (rebase-branch! cwd branch ref tip before here))))))

(defn- read-again [dir failures]
  (try (read-ledger dir)
       (catch clojure.lang.ExceptionInfo e
         (when-not (:swamp (ex-data e)) (throw e))
         (when (<= 2 failures) (stop! 1 "swamp" (ex-message e) "next" "land shows the result"))
         ::failed)))

(defn- rebased-exit
  "Returns the exit code after a rebase that ended `ok`: 130 when a Ctrl-C came during it."
  [ok]
  (cond (:interrupted @phase) 130
        ok                    0
        :else                 1))

(defn- watch!
  "Waits for submission `id` to finish, starting from `ledger`, saying each state it reaches and each
  pause of the queue, and returns it. A landing sent back from a batch and begun again alone between two
  reads is a new run, so it compares state and run."
  [dir id ledger]
  (unlock!)
  (reset! phase {:at :wait :id id})
  (loop [ledger ledger seen nil pause nil failures 0]
    (let [ledger (or ledger (read-again dir failures))]
      (if (= ::failed ledger)
        (do (Thread/sleep (long poll-ms)) (recur nil seen pause (inc failures)))
        (let [s     (core/submission ledger id)
              state (:state s)
              state-run [state (:runId s)]
              now   (core/pause-text ledger)]
          (when-not s
            (stop! 1 "error" (str id " finished and the ledger no longer keeps it")
                   "next" "git log refs/heads/main shows whether it landed"))
          (when (not= state-run seen)
            (case state
              "queued"  (say "queued" "waiting; Ctrl-C stops waiting, the landing goes on")
              "landing" (say "landing" (str "run " (:runId s)))
              "parked"  (say "parked" "the queue parked it; it goes on when the pause clears")
              nil))
          (when (not= now pause)
            (say (if now "paused" "resumed") (or now "the queue is no longer paused")))
          (if (core/open-states state)
            (do (Thread/sleep (long poll-ms)) (recur nil state-run now 0))
            (do (reset! phase {:at :finished :id id :state state}) s)))))))

(defn- next-after-end
  "Returns what to do after submission `s` of `branch` was rejected or withdrawn and no side of the
  branch has moved since."
  [s branch]
  (if (core/land-made? branch (:id s)) "land --retry, or commit a fix" "commit a fix and land"))

(defn- follow!
  "Waits for submission `id`, starting from `ledger`, says how it ended, rebases after a landing and
  returns the exit code."
  [{:keys [dir side branch repos] :as ctx} id ledger]
  (let [s (watch! dir id ledger)]
    (case (:state s)
      "landed"
      (do (say "landed" id)
          (doseq [[label text] (core/landed-lines s)] (say label text))
          (let [ok (if-let [tip (get-in s [side :tip])] (rebase! ctx tip) true)]
            (doseq [other core/sides
                    :let [tip (get-in s [other :tip])]
                    :when (and tip (not= side other))]
              (say "next" (rebase-next repos other branch tip)))
            (rebased-exit ok)))

      (do (say (:state s) (or (:reason s) "no reason given"))
          (say "next" (next-after-end s branch))
          1))))

(defn- follow-open!
  "Follows open submission `s`, made before, after saying each side of the branch with commits `s` does
  not hold."
  [{:keys [heads repos ledger] :as ctx} s]
  (say "id" (str (:id s) " (" (:state s) ", submitted before)"))
  (doseq [[side tip] heads
          :when (pos? (unlanded (repos side) tip (get-in s [side :tip])))]
    (say "note" (str (name side) " " (core/short-sha tip) " not in this landing; run land again after it finishes")))
  (follow! ctx (:id s) ledger))

(defn- bad-capture!
  "Stops after saying `lines`, `[side text]`, on how the tips submission `s` of `branch` recorded differ
  from the ones `land` read."
  [branch s lines]
  (doseq [[side text] lines] (say (name side) text))
  (stop! 1 "error" (str branch " moved between land reading it and the queue reading it")
         "next" (case (:state s)
                  ("queued" "landing" "parked") (str (:id s) " stays submitted; withdraw it unless those commits should land")
                  "landed"                      (str (:id s) " landed them; git log refs/heads/main shows them")
                  (str "commit to " branch " and land"))))

(defn- check-capture!
  "Stops when submission `s` has an id `land` made for `branch` and the tips it recorded are not the
  ones the id names."
  [branch s]
  (when (and (core/land-made? branch (:id s)) (not (core/names-its-tips? branch s)))
    (bad-capture! branch s (for [[side tip] (:tips s)]
                             [side (str "the queue holds " (core/short-sha tip) ", land read other commits")]))))

(defn- check-merges!
  "Stops when a side of `tips` has a merge commit that main and the tip of that side in `since` lack."
  [{:keys [repos branch]} tips since]
  (doseq [[side tip] tips :when (merges? (repos side) tip (get since side))]
    (stop! 1 "error" (str branch " in " (tilde (repos side)) " has a merge commit main lacks")
           "next" "the land queue lands linear history; rebase it onto main")))

(defn- submit!
  "Submits the branch of `ctx` on each side of `tips` as `id`, checks the queue recorded `tips` and
  follows the submission."
  [{:keys [dir branch ledger by] :as ctx} id tips]
  (say "id" id)
  (reset! phase {:at :submit :id id})
  (swamp-step #(swamp! dir "behavior" "run" "land-queue" "submit" "--server" server
                       "--input" (json/generate-string (core/submit-input id (core/submitter ledger id by) branch tips)) "--json")
              "next" (str id " may have been submitted; land again is safe"))
  (reset! phase {:at :wait :id id})
  (let [ledger (swamp-step #(read-ledger dir) "next" "land shows the result")
        s      (core/submission ledger id)]
    (when-not s
      (stop! 1 "error" (str "the ledger has no " id " after its submit") "next" "land again is safe"))
    (when-let [moved (seq (core/moved s tips))]
      (bad-capture! branch s (for [[side recorded wanted] moved]
                               [side (str "the queue holds " (if recorded (core/short-sha recorded) "nothing")
                                          ", land read " (if wanted (core/short-sha wanted) "nothing"))])))
    (follow! ctx id ledger)))

(defn- retry!
  "Submits again the sides and tips of attempt `s`, rejected or withdrawn, or follows it when it is
  open."
  [{:keys [ledger branch heads] :as ctx} s]
  (cond
    (nil? s)
    (stop! 1 "error" (str "the ledger holds no submission of " branch " to retry") "next" "land")

    (core/open-states (:state s))
    (follow-open! ctx s)

    (not (core/land-made? branch (:id s)))
    (stop! 1 "error" (str "land --retry submits again only what land submitted; " (:id s) " is not") "next" "land")

    (not (core/ended-states (:state s)))
    (stop! 1 "error" (str "land --retry submits a rejected or withdrawn attempt again; " (:id s) " is " (:state s))
           "next" "land")

    (some #(let [v (get s %)] (if (coll? v) (seq v) v)) [:deploy :manual :highImpact :localOnly])
    (stop! 1 "error" (str "land --retry submits again only what land submitted; " (:id s) " has settings land never sends")
           "next" "submit it again by hand with those settings")

    (not (core/same-tips? s heads))
    (stop! 1 "error" (str branch " moved since " (:id s) "; land --retry submits only the same commits")
           "next" "land submits the branch as it is now")

    :else
    (do (check-merges! ctx (:tips s) nil)
        (submit! ctx (core/retry-id ledger branch s) (:tips s)))))

(defn- land-new!
  "Submits the commits of the branch of `ctx` that main lacks, after the tips of `latest` when it
  landed."
  [{:keys [repos branch heads ledger] :as ctx} latest]
  (let [since  (when (= "landed" (:state latest))
                 (into {} (for [[side tip] (:tips latest)
                                :when (and (heads side) (ancestor? (repos side) tip (heads side)))]
                            [side tip])))
        _      (check-merges! ctx heads since)
        counts (into {} (for [[side tip] heads] [side (unlanded (repos side) tip (get since side))]))
        todo   (into {} (for [[side n] counts :when (pos? n)] [side (heads side)]))]
    ;; A landed tip that main itself holds is no rewritten copy, and later commits on it land as usual.
    (doseq [[side tip] since :when (and (todo side) (not (ancestor? (repos side) tip main-ref)))]
      (stop! 1 "error" (str branch " in " (tilde (repos side)) " still holds the commits " (:id latest) " landed")
             "next" (str (rebase-next repos side branch tip) ", then land")))
    (if (empty? todo)
      (do (when (= "landed" (:state latest))
            (say "landed" (:id latest))
            (doseq [[label text] (core/landed-lines latest)] (say label text)))
          (say "land" (str "nothing to land: " branch " has no commits main lacks"))
          (if-let [tip (get since (:side ctx))]
            (rebased-exit (rebase! ctx tip))
            0))
      (let [id (core/land-id branch todo)]
        (doseq [[side tip] todo]
          (say (name side) (str (core/plural (counts side) "commit") ", tip " (core/short-sha tip))))
        (when (and (some #{id} (:ids ledger)) (not (core/submission ledger id)))
          (stop! 1 "error" (str id " was submitted before and the ledger no longer keeps it")
                 "next" "git log refs/heads/main shows whether it landed"))
        (submit! ctx id todo)))))

(defn- land!
  "Lands the current branch, or with `retry?` submits its rejected or withdrawn commits again."
  [retry?]
  (let [repos  (repos)
        cwd    (str (fs/cwd))
        side   (checkout-side repos cwd)
        branch (current-branch cwd)
        _      (when (= "main" branch) (stop! 1 "error" "this is main; land lands a branch"))
        by     (by)
        heads  (into {} (for [s core/sides :let [tip (branch-tip (repos s) branch)] :when tip] [s tip]))
        _      (check-worktrees! repos heads cwd branch)
        dir    (swamp-dir repos)
        _      (say "branch" branch)
        _      (lock! (:private repos))
        ledger (swamp-step #(read-ledger dir))
        latest (core/latest-attempt ledger by branch heads)
        s      (:submission latest)
        ended  (core/ended-states (:state s))
        ctx    {:repos repos :cwd cwd :side side :branch branch :heads heads :dir dir :ledger ledger :by by}
        ;; After a rejection, a side with commits made since the attempt is new work, and the branch
        ;; lands as it is now; with none, the attempt would only repeat.
        held   (and ended
                    (some (fn [[side tip]] (pos? (unlanded (repos side) tip nil))) heads)
                    (not-any? (fn [[side tip]]
                                (let [was (get-in s [:tips side])]
                                  (and (not= tip was) (pos? (unlanded (repos side) tip was)))))
                              heads))]
    (when (and s (not= "landed" (:state s)) (or retry? (not ended) held))
      (check-capture! branch s))
    (cond
      (:archived latest)
      (stop! 1 "error" (str (:archived latest) " submitted these commits and the ledger no longer keeps it")
             "next" "git log refs/heads/main shows whether they landed; a new commit makes a new submission")

      retry?
      (retry! ctx s)

      (core/open-states (:state s))
      (follow-open! ctx s)

      held
      (stop! 1 (:state s) (str (:id s) ": " (or (:reason s) "no reason given"))
             "next" (next-after-end s branch))

      :else
      (land-new! ctx s))))

(defn run
  "Runs `land` with command-line `args` and returns the exit code."
  [args]
  (try
    (let [{:keys [opts args]} (cli/parse-args args {:spec spec :restrict (keys spec)})]
      (cond
        (:help opts) (do (println usage) 0)
        (seq args)   (stop! 1 "error" (str "land takes no arguments: " (str/join " " args)) "next" "land --help")
        :else        (try (land! (:retry opts)) (finally (unlock!)))))
    (catch clojure.lang.ExceptionInfo e
      (let [{:keys [exit type]} (ex-data e)]
        (cond exit                       exit
              (= :org.babashka/cli type) (do (say "error" (ex-message e)) (say "next" "land --help") 1)
              :else                      (throw e))))))

(defn -main [& args]
  (sun.misc.Signal/handle (sun.misc.Signal. "INT") (reify sun.misc.SignalHandler (handle [_ _] (on-interrupt!))))
  (System/exit (run args)))
