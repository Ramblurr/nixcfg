(ns nixcfg.deploy.engine
  "Deploys one evaluated target from built paths: prepare, activate in the
  machine's `nixcfg-activate.service`, verify. Reports through the `io`
  callbacks `:say` (label, text) and `:save` (run record)."
  (:require
   [cheshire.core :as json]
   [clojure.set :as set]
   [clojure.string :as str]
   [nixcfg.deploy.remote :as remote]))

(def unit "nixcfg-activate.service")

(def plans
  "Steps of the activation unit, by target activation and action."
  {["nixos" "switch"]             [:profile :switch-to-configuration]
   ["nixos" "boot"]               [:profile :switch-to-configuration]
   ["nixos" "test"]               [:switch-to-configuration]
   ["nixos" "dry-activate"]       [:switch-to-configuration]
   ["program" "switch"]           [:program]
   ["program" "boot"]             [:program]
   ["program" "test"]             [:program]
   ["program" "dry-activate"]     [:program]
   ["microvm-hot" "switch"]       [:hot-switch :install]
   ["microvm-hot" "boot"]         [:hot-switch :install]
   ["microvm-hot" "test"]         [:hot-switch]
   ["microvm-hot" "dry-activate"] [:hot-switch]
   ["microvm-hot" "install"]      [:install :start]
   ["microvm-hot" "rollback"]     [:rollback]
   ["microvm-restart" "switch"]   [:install :restart]
   ["microvm-restart" "boot"]     [:install]
   ["microvm-restart" "install"]  [:install :start]
   ["microvm-restart" "rollback"] [:rollback]})

(def refusals
  {"microvm-restart/test"         "it has no hot switch; it runs a new system only after a restart"
   "microvm-restart/dry-activate" "its store is a read-only image and its system has no switch-to-configuration"
   "rollback"                     "host rollback needs the Swamp deploy history, which is not built yet"
   "install"                      "it is a host; install applies only to guests"})

(def expectations
  "What verify requires after each action, as `[path want]`. `want` is `:out`
  (the deployed system), `:before` (unchanged), `:to` (the pinned rollback
  runner), a literal, or a path into the snapshot after the change."
  {:host  {"switch"       [[[:current] :out] [[:profile] :out]]
           "boot"         [[[:current] :before] [[:profile] :out]]
           "test"         [[[:current] :out]]
           "dry-activate" [[[:current] :before] [[:profile] :before]]}
   :guest {"switch"       [[[:current] :out] [[:runner :toplevel] :out]]
           "boot"         [[[:runner :toplevel] :out]]
           "test"         [[[:current] :out]]
           "dry-activate" [[[:current] :before] [[:runner :current] :before]]
           "install"      [[[:runner :toplevel] :out] [[:vm] "active"]]
           "rollback"     [[[:runner :current] :to] [[:current] [:runner :toplevel]] [[:vm] "active"]]}})

(def path-names
  {[:current]          "running system"
   [:profile]          "boot profile"
   [:runner :toplevel] "runner system"
   [:runner :current]  "current runner"
   [:vm]               "guest service"})

(def q remote/quote-arg)

(defn guest? [target] (= "guest" (:kind target)))

(defn- fail [outcome msg & [data]]
  (throw (ex-info msg (merge {:outcome outcome :exit 1} data))))

(defn plan
  "Returns the activation steps for `action` on `target`, or throws why not."
  [{:keys [name activation]} action]
  (or (plans [activation action])
      (fail "failed-before-activation"
            (str name " cannot " action ": "
                 (or (refusals (str activation "/" action)) (refusals action))))))

(defn artifacts
  "Returns the `{:out :drv}` paths the activation `steps` of `target` need built."
  [target steps]
  (distinct (keep {:profile                 (:system target)
                   :switch-to-configuration (:system target)
                   :program                 (:system target)
                   :hot-switch              (get-in target [:guest :switch])
                   :install                 (get-in target [:guest :install])}
                  steps)))

(defn- state-dir [{:keys [guest name]}] (str (:stateDir guest) "/" name))

(defn- guest-service [target] (str "microvm@" (:name target) ".service"))

(defn- guest-system-cmd [target]
  (str "ssh -n -o BatchMode=yes -o ConnectTimeout=5 " (q (str "root@" (get-in target [:guest :vsock])))
       " readlink -e /run/current-system 2>/dev/null"))

(defn- rollback-script
  "Moves the runner links from `from` to `to`, after it checks that `to` can
  boot a system, and restarts the guest unless it already runs that system."
  [target {:keys [from to]}]
  (str "cd " (q (state-dir target)) "\n"
       "sys=$(grep -o -m1 'init=/[^ ]*/init' " (q (str to "/bin/microvm-run")) " || true)\n"
       "sys=${sys#init=}\n"
       "sys=${sys%/init}\n"
       "[ -n \"$sys\" ] && [ -e \"$sys\" ] || { echo " (q (str "the old runner " to " has no system to boot")) " >&2; exit 1; }\n"
       "cur=$(readlink current)\n"
       "if [ \"$cur\" = " (q from) " ]; then\n"
       "  [ \"$(readlink old)\" = " (q to) " ] || { echo 'the old runner changed since the plan' >&2; exit 1; }\n"
       "  ln -sfnT " (q to) " current.new\n"
       "  mv -Tf current.new current\n"
       "  ln -sfnT " (q from) " old.new\n"
       "  mv -Tf old.new old\n"
       "  ln -sfnT " (q from) " rollback-from\n"
       "elif [ \"$cur\" != " (q to) " ]; then\n"
       "  echo \"the current runner is $cur, not the planned one\" >&2; exit 1\n"
       "fi\n"
       "ln -sfnT \"$sys\" toplevel.new\n"
       "mv -Tf toplevel.new toplevel\n"
       "[ \"$(" (guest-system-cmd target) ")\" = \"$sys\" ] || systemctl restart " (guest-service target)))

(defn unit-script
  "Returns the shell script the activation unit runs for `steps`."
  [target action steps {:keys [pin install-script]}]
  (let [out (get-in target [:system :out])]
    (str/join "\n" (cons "set -e"
                         (for [step steps]
                           (case step
                             :profile                 (str "nix-env -p /nix/var/nix/profiles/system --set " (q out))
                             :switch-to-configuration (str (q (str out "/bin/switch-to-configuration")) " " action)
                             :program                 (str (q (str out "/" (:program target))) " " action " " (q out))
                             :hot-switch              (str (q (str (get-in target [:guest :switch :out]) "/bin/microvm-switch"))
                                                           " " (q (str "root@" (get-in target [:guest :vsock]))) " " action)
                             :install                 (str "bash -e <<'NIXCFG_INSTALL'\n" install-script "\nNIXCFG_INSTALL\n"
                                                           "rm -f " (q (str (state-dir target) "/rollback-from")))
                             :start                   (str "systemctl start " (guest-service target))
                             :restart                 (str "[ \"$(" (guest-system-cmd target) ")\" = " (q out)
                                                           " ] || systemctl restart " (guest-service target))
                             :rollback                (rollback-script target pin)))))))

(defn- parse-props [text]
  (into {} (for [line (str/split-lines text)
                 :let [[k v] (str/split line #"=" 2)]
                 :when (seq k)]
             [k (or v "")])))

(defn- links
  "Returns the shell command that reads each system link of `target`, by snapshot path."
  [target]
  (if (guest? target)
    (into {} (for [l ["current" "old" "toplevel" "rollback-from"]]
               [[:runner (keyword l)] (str "readlink " (q (str (state-dir target) "/" l)))]))
    {[:current] "readlink -e /run/current-system" [:profile] "readlink -e /nix/var/nix/profiles/system"}))

(defn- parse-units [text]
  (let [rows (try (json/parse-string text true) (catch Exception _ nil))]
    (when-not (and (sequential? rows) (every? :unit rows) (seq rows))
      (throw (ex-info "systemctl list-units gave no units" {})))
    (into {} (for [{:keys [unit load active sub]} rows] [unit {:load load :active active :sub sub}]))))

(defn snapshot
  "Reads the systems and units of `target`'s machine. With `out`, also reads
  whether booting `out` needs a reboot. Throws when the units cannot be read."
  [conn target out]
  (let [paths (links target)
        props (parse-props
               (remote/exec! conn
                             (str (str/join (for [[path cmd] paths]
                                              (str "printf '" (str/join "." (map name path)) "=%s\\n' \"$(" cmd ")\"\n")))
                                  (when (guest? target)
                                    (str "vm=$(systemctl is-active " (guest-service target) ")\n"
                                         "printf 'vm=%s\\n' \"$vm\"\n"
                                         "[ \"$vm\" != active ] || printf 'current=%s\\n' \"$(" (guest-system-cmd target) ")\"\n"))
                                  (when out
                                    (str "for f in kernel initrd kernel-params; do cmp -s /run/booted-system/$f "
                                         (q out) "/$f || echo reboot=$f; done\n"))
                                  "units=$(systemctl list-units --all --output=json) || exit 1\n"
                                  "printf 'units=%s\\n' \"$units\"")))]
    (reduce (fn [snap path] (assoc-in snap path (not-empty (props (str/join "." (map name path))))))
            {:current (not-empty (props "current")) :vm (not-empty (props "vm"))
             :reboot? (contains? props "reboot") :units (parse-units (props "units"))}
            (keys paths))))

(defn left-stopped
  "Returns the units switch-to-configuration reported stopping and did not
  report starting again, from its output `lines`."
  [lines]
  (let [said (fn [verbs]
               (set (for [line lines
                          :let [[_ verb units] (re-find #"^\s*(stopping|starting|restarting) the following units: (.+)$" line)]
                          :when (verbs verb)
                          u (str/split units #",\s*")]
                      u)))]
    (set/difference (said #{"stopping"}) (said #{"starting" "restarting"}))))

(def ^:private ignored #"^(session-[^.]+\.scope|nixcfg-activate\.service|run-[^.]+\.(service|scope))$")

(defn- socket-starts?
  "Returns whether a socket of `sockets`, rows of `systemctl list-sockets
  --output=json`, is active in `units` and activates unit `u`. An Accept=yes
  socket `foo.socket` starts `foo@<connection>.service`."
  [sockets units u]
  (some (fn [{:keys [unit activates]}]
          (and (= "active" (get-in units [unit :active]))
               (if activates
                 (contains? (set (flatten [activates])) u)
                 (and (str/starts-with? u (str/replace unit #"\.socket$" "@")) (str/ends-with? u ".service")))))
        sockets))

(defn unit-checks
  "Compares unit states `before` and `after` a change. `left-stopped` are the
  units the switch stopped and did not start; a stopped unit that an active
  socket of `sockets` can start again is not flagged."
  [before after left-stopped sockets]
  (let [watched (remove #(re-find ignored (key %)) after)
        failed  (fn [units] (set (for [[u s] units :when (= "failed" (:active s))] u)))]
    {:newFailedUnits (sort (set/difference (failed watched) (failed before)))
     :stoppedUnits   (sort (for [[u s] watched
                                 :when (and (left-stopped u) (= "inactive" (:active s))
                                            (not (#{"not-found" "masked"} (:load s)))
                                            (not (socket-starts? sockets after u)))]
                             u))
     :badLoadStates  (sort (for [[u s] watched
                                 :when (and (#{"bad-setting" "error"} (:load s))
                                            (not= (:load s) (get-in before [u :load])))]
                             u))}))

(defn verify-failures
  "Returns a line for each expectation the snapshot `after` does not meet."
  [target action before after {:keys [to]}]
  (for [[path want] (get-in expectations [(if (guest? target) :guest :host) action])
        :let [expected (cond (= want :out) (get-in target [:system :out])
                             (= want :before) (get-in before path)
                             (= want :to) to
                             (vector? want) (get-in after want)
                             :else want)
              got      (get-in after path)]
        :when (or (nil? expected) (not= expected got))]
    (str (path-names path) " is " (or got "unknown") ", expected " (or expected "unknown"))))

(def ^:private transitional #{"activating" "deactivating" "reloading"})

(def ^:private lease "/run/nixcfg-activate.lease")

(def ^:private lease-age (str "$(( $(date +%s) - $(stat -c %Y " lease " 2>/dev/null || echo 0) ))"))

(def ^:private lock "exec 9>>/run/nixcfg-activate.lock\nflock 9\n")

(defn- if-run
  "Returns shell text that runs `body` when the Description in `subject` names run `id`."
  [subject id body]
  (str "case " subject " in *" (q (str " run " id " by ")) "*) " body ";; esac\n"))

(defn- unit-state
  "Reads the activation unit's properties, the seconds since its run last
  answered as `LeaseAge`, and its output lines. The run `owner` renews its lease."
  ([conn] (unit-state conn {}))
  ([conn {:keys [owner] :as opts}]
   (let [[props journal] (str/split (remote/exec! conn (str "p=$(systemctl show -p LoadState,ActiveState,Result,ExecMainStatus,"
                                                            "InvocationID,Description,InactiveExitTimestampMonotonic " unit ") || exit 1\n"
                                                            (when owner (if-run "\"$p\"" owner (str "touch " lease)))
                                                            "printf '%s\\nLeaseAge=%s\\n--journal--\\n' \"$p\" " lease-age "\n"
                                                            "inv=$(printf '%s\\n' \"$p\" | sed -n 's/^InvocationID=//p')\n"
                                                            "[ -z \"$inv\" ] || journalctl --no-pager --quiet --output=cat "
                                                            "_SYSTEMD_INVOCATION_ID=$inv 2>/dev/null || true")
                                                  opts)
                                    #"--journal--\n?" 2)
         state (parse-props props)]
     (when-not (#{"loaded" "not-found"} (state "LoadState"))
       (throw (ex-info (str "cannot read " unit) {})))
     (assoc state :lines (if (str/blank? journal) [] (str/split-lines journal))))))

(defn- running? [state] (contains? transitional (state "ActiveState")))

(defn- started? [state] (not= "0" (state "InactiveExitTimestampMonotonic" "0")))

(defn- run-of [state] (second (re-find #" run (\S+) by " (str (state "Description")))))

(defn- idle-s
  "Returns how long a run stays silent before its unit counts as abandoned."
  []
  (+ 60 (quot remote/reconnect-ms 1000)))

(defn- abandoned? [state] (and (not (running? state)) (>= (parse-long (state "LeaseAge" "0")) (idle-s))))

(defn- unit-record [state]
  {:name unit :invocationId (state "InvocationID") :result (state "Result")
   :exitStatus (some-> (state "ExecMainStatus") parse-long)})

(defn- clear-unit!
  "Stops and resets the activation unit if it belongs to run `id`, checked on
  the machine in the same step. With `abandoned`, only if that run went
  silent. Returns whether it did."
  [conn id abandoned]
  (str/includes? (:out (remote/run conn (str lock (if-run (str "\"$(systemctl show -p Description --value " unit ")\"") id
                                                          (str (when abandoned (str "[ " lease-age " -ge " (idle-s) " ] || exit 0; "))
                                                               "systemctl stop " unit "; systemctl reset-failed " unit
                                                               " 2>/dev/null; rm -f " lease "; echo cleared")))))
                 "cleared"))

(defn- succeeded? [state] (= ["active" "success" "0"] (map state ["ActiveState" "Result" "ExecMainStatus"])))

(defn- watch!
  "Follows run `id`'s activation unit until it ends and returns its final
  state. `acked?` tells that systemd answered the submission; `seen!` gets
  the unit's state when the run first sees it."
  [conn id acked? {:keys [say interrupts]} seen!]
  (let [stop?   #(>= @interrupts 2)
        machine (:machine conn)]
    (loop [shown 0 deadline (+ (remote/now-ms) remote/reconnect-ms) seen? false]
      (let [state (try (unit-state conn {:owner id :deadline deadline :give-up? stop?})
                       (catch clojure.lang.ExceptionInfo _ nil))
            mine? (and state (= id (run-of state)))]
        (when (and mine? (not seen?)) (seen! state))
        (when mine? (doseq [line (drop shown (:lines state))] (say "log" line)))
        (cond
          (stop?) (fail "unknown" (str "stopped watching; " unit " may still run on " machine))
          (nil? state) (if (< (remote/now-ms) deadline)
                         (do (Thread/sleep 2000) (recur shown deadline seen?))
                         (fail "unknown" (str "lost " machine "; " unit " may still run there")))
          (and (not mine?) (not acked?) (not seen?) (run-of state))
          (fail "failed-before-activation" (str machine " is busy: " (state "Description")) {:exit 75})
          (not mine?) (fail "unknown" (str unit " of this run is gone from " machine))
          (or (running? state) (not (started? state)))
          (do (Thread/sleep 2000) (recur (count (:lines state)) (+ (remote/now-ms) remote/reconnect-ms) true))
          :else (let [budget {:owner id :deadline (min deadline (+ (remote/now-ms) 10000)) :give-up? stop?}
                      final  (try (remote/run conn "journalctl --sync" budget)
                                  (unit-state conn budget)
                                  (catch clojure.lang.ExceptionInfo _ state))
                      final  (if (= id (run-of final)) final state)]
                  (doseq [line (drop (count (:lines state)) (:lines final))] (say "log" line))
                  final))))))

(defn- seconds [start] (format "%.1f s" (/ (- (remote/now-ms) start) 1000.0)))

(defn- rollback-pin
  "Pins a guest rollback to exact runners. A runner the last rollback left
  keeps its pin, so a repeat does not roll forward."
  [target {{:keys [current old] from :rollback-from} :runner}]
  (cond (and from (= from old)) {:from old :to current}
        old                     {:from current :to old}
        :else (fail "failed-before-activation" (str (:name target) " has no old runner to roll back to"))))

(defn- changes [conn from to]
  (when (and from to (not= from to))
    (let [{:keys [exit out]} (remote/run conn (str "nix store diff-closures " (q from) " " (q to)))]
      (if (zero? exit)
        (vec (filter #(str/includes? % "→") (str/split-lines out)))
        ["unavailable"]))))

(defn- system-facts [snap]
  (cond-> (select-keys snap [:current :profile])
    (:runner snap) (assoc :runner (select-keys (:runner snap) [:current :old]))))

(defn- facts-now
  "Returns the system facts of `target`'s machine, or nil when they cannot be read."
  [conn target]
  (try (system-facts (snapshot conn target nil)) (catch Exception _ nil)))

(defn actor-of
  "Returns the kind of deployer a `by` label names."
  [label]
  (cond (= label "casey") "casey" (str/starts-with? label "land-queue") "land-queue" :else "agent"))

(defn new-record
  "Returns the run record of a deploy of `target` with `action` that starts now."
  [target action {:keys [id rev by approval path reason]}]
  {:id id :target (:name target) :machine (:machine target) :kind (:kind target) :action action
   :revision rev :by by :approval approval :path path :reason reason
   :startedAt (str (java.time.Instant/now)) :finishedAt nil :reached "prepare" :outcome nil
   :systems nil :checks nil :changes [] :unit nil :collected nil :error nil})

(defn- activate!
  "Starts this run's activation unit, follows it and returns its final state."
  [conn target action steps extra {:keys [say watching] :as io} update!]
  (let [rec   (update! assoc :reached "activate")
        start (remote/now-ms)
        {:keys [exit err]} (remote/run conn (str lock "systemd-run --unit=" unit
                                                 " --property=Type=oneshot --property=RemainAfterExit=yes"
                                                 " --property=StandardOutput=journal --property=StandardError=journal"
                                                 " --setenv=PATH --no-block --description="
                                                 (q (str "deploy " action " " (:name target) " run " (:id rec)
                                                         " by " (get-in rec [:by :label]) " via " (:path rec)))
                                                 " -- /bin/sh -c " (q (str/replace (unit-script target action steps extra) "$" "$$"))
                                                 " && touch " lease)
                                       {:once? true})]
    (when-not (#{0 124 255} exit)
      (fail "failed-before-activation" (str "could not start " unit ": " (str/trim err))
            {:exit (if (str/includes? err "already") 75 1)}))
    (reset! watching (:machine conn))
    (let [state (try (watch! conn (:id rec) (zero? exit) io #(update! assoc :unit (unit-record %)))
                     (finally (reset! watching nil)))]
      (update! assoc :unit (unit-record state))
      (say "activate" (seconds start))
      state)))

(defn- settled-snapshot
  "Snapshots until units that ran before settle and a running guest answers,
  up to 90 s. A unit seen failed or with a bad unit file in any snapshot
  keeps that state."
  [conn target out before]
  (let [deadline (+ (remote/now-ms) 90000)]
    (loop [broken {}]
      (let [snap   (snapshot conn target out)
            broken (merge (into {} (filter (fn [[_ s]] (or (= "failed" (:active s)) (#{"bad-setting" "error"} (:load s))))
                                           (:units snap)))
                          broken)]
        (if (and (< (remote/now-ms) deadline)
                 (or (some #(transitional (get-in snap [:units % :active]))
                           (for [[u s] (:units before) :when (= "running" (:sub s))] u))
                     (and (guest? target) (= "active" (:vm snap)) (nil? (:current snap)))))
          (do (Thread/sleep 3000) (recur broken))
          (update snap :units merge broken))))))

(defn- shown-units [conn units]
  (when (seq units)
    (into {} (for [block (str/split (remote/exec! conn (str "systemctl show -p Id,LoadState,ActiveState,SubState -- "
                                                            (str/join " " (map q units))))
                                    #"\n\n")
                   :let [p (parse-props block)]]
               [(p "Id") {:load (p "LoadState") :active (p "ActiveState") :sub (p "SubState")}]))))

(defn- verify! [conn target action before extra lines {:keys [say]} update!]
  (update! assoc :reached "verify")
  (let [host?    (not (guest? target))
        out      (get-in target [:system :out])
        after    (settled-snapshot conn target (when (#{"switch" "boot"} action) out) before)
        stopped  (if host? (left-stopped lines) #{})
        units    (merge (:units after) (shown-units conn (remove (:units after) stopped)))
        sockets  (when (seq stopped)
                   (json/parse-string (remote/exec! conn "systemctl list-sockets --all --output=json") true))
        checks   (assoc (unit-checks (:units before) units stopped sockets)
                        :rebootPending (and host? (#{"switch" "boot"} action) (:reboot? after)))
        diff     (if (= action "rollback")
                   (changes conn (get-in before [:runner :toplevel]) (get-in after [:runner :toplevel]))
                   (when-not (= action "dry-activate") (changes conn (:current before) out)))
        failures (concat (verify-failures target action before after (:pin extra))
                         (for [[k what] [[:newFailedUnits "new failed units"] [:stoppedUnits "stopped units"]
                                         [:badLoadStates "bad unit files"]]
                               :when (seq (checks k))]
                           (str what ": " (str/join ", " (checks k)))))]
    (update! assoc :checks (update checks :rebootPending boolean) :changes (vec diff)
             :systems {:before (system-facts before) :after (system-facts after)})
    (doseq [f failures] (say "verify" f))
    (when-not (seq failures)
      (say "verify" (str (str/join ", " (for [[path _] (get-in expectations [(if host? :host :guest) action])]
                                          (path-names path)))
                         " as expected"))
      (say "verify" "no new failed, stopped or broken units"))
    (doseq [c diff] (say "changes" c))
    (when (:rebootPending checks) (say "reboot" "needed for the new kernel"))
    (when (seq failures) (fail "failed" (first failures)))))

(defn- refuse-busy!
  "Refuses when `machine`'s activation unit is loaded: busy while its run
  lives, left over once that run went silent."
  [conn machine]
  (let [state (unit-state conn)]
    (when (= "loaded" (state "LoadState"))
      (let [left? (abandoned? state)]
        (fail "failed-before-activation"
              (str machine (if left? " has a leftover activation: " " is busy: ") (state "Description"))
              {:exit 75 :next (when left? (str "deploy --direct collect " machine))})))))

(defn run-target!
  "Deploys `target` with `action` from built paths, starting from run record
  `record`. Returns `{:record :exit}`."
  [target action record {:keys [say save interrupts] :as io}]
  (let [rec     (atom record)
        update! (fn [f & args] (let [r (apply swap! rec f args)] (save r) r))
        conn    (remote/connect (:machine target) (:ssh target))
        ended   (atom false)
        start   (remote/now-ms)]
    (save record)
    (try
      (let [steps  (plan target action)
            _      (refuse-busy! conn (:machine target))
            pin    (when (= action "rollback")
                     (let [{{:keys [current]} :runner :as early} (snapshot conn target nil)
                           {:keys [from to] :as pin} (rollback-pin target early)]
                       (say "from" from)
                       (say "to" (cond-> to (= to current) (str " (already current)")))
                       pin))
            copy   (remote/now-ms)
            _      (remote/copy! conn (map :out (remove #{(get-in target [:guest :install])} (artifacts target steps))))
            extra  (cond-> {:pin pin}
                     (some #{:install} steps)
                     (assoc :install-script (remote/install-script! conn (get-in target [:guest :install :out]))))
            _      (say "copy" (if (:local? conn) (str "skipped; " (:machine conn) " is this machine") (seconds copy)))
            _      (when (pos? @interrupts) (fail "failed-before-activation" "interrupted"))
            before (snapshot conn target nil)
            _      (update! assoc :systems {:before (system-facts before)})
            state  (activate! conn target action steps extra io update!)]
        (reset! ended true)
        (when-not (succeeded? state)
          (update! assoc-in [:systems :after] (facts-now conn target))
          (fail "failed" (format "%s ended %s (%s, exit %s)" unit (state "ActiveState") (state "Result") (state "ExecMainStatus"))))
        (verify! conn target action before extra (:lines state) io update!)
        (say "result" (str "succeeded in " (seconds start)))
        {:record (update! assoc :outcome "succeeded" :reached "done" :finishedAt (str (java.time.Instant/now))) :exit 0})
      (catch Exception e
        (let [{:keys [outcome exit next]} (ex-data e)
              outcome (or outcome (if (= "prepare" (:reached @rec)) "failed-before-activation" "failed"))]
          (say "error" (or (ex-message e) (str e)))
          (when next (say "next" next))
          (say "result" outcome)
          {:record (update! assoc :outcome outcome :error (or (ex-message e) (str e)) :finishedAt (str (java.time.Instant/now)))
           :exit   (or exit 1)}))
      (finally
        (when @ended (clear-unit! conn (:id @rec) false))
        (remote/close! conn)))))

(defn collect!
  "Finishes the record of the activation unit a dead run left on the machine
  of host target `host`. `target-for` returns the target a Description names,
  and `record-for` the run's saved record or nil. Returns `{:record :exit}`,
  with a nil record when nothing is left."
  [host target-for record-for {:keys [say save]}]
  (let [machine (:machine host)
        conn    (remote/connect machine (:ssh host))]
    (try
      (let [state (unit-state conn)
            [_ action target-name id label path] (re-find #"^deploy (\S+) (\S+) run (\S+) by (.+) via (\S+)$"
                                                          (str (state "Description")))]
        (cond
          (not= "loaded" (state "LoadState")) (do (say "collect" (str "no leftover activation on " machine)) {:exit 0})
          (not (abandoned? state)) (do (say "busy" machine) (say "holder" (state "Description")) {:exit 75})
          (nil? id) (do (say "refused" (str "not a deploy activation: " (state "Description"))) {:exit 1})
          :else
          (let [target (target-for target-name)
                ok?    (succeeded? state)
                now    (str (java.time.Instant/now))
                record (-> (or (record-for id)
                               (assoc (new-record target action {:id id :by {:actor (actor-of label) :label label} :path path})
                                      :startedAt nil :reached "activate"))
                           (assoc :unit      (unit-record state)
                                  :outcome   (if ok? "unknown" "failed")
                                  :error     (if ok? "activation finished; the run ended before its checks"
                                                 (format "%s ended %s (%s)" unit (state "ActiveState") (state "Result")))
                                  :collected {:by "deploy --direct collect" :at now})
                           (update :finishedAt #(or % now))
                           (assoc-in [:systems :after] (facts-now conn target)))]
            (doseq [line (take-last 20 (:lines state))] (say "log" line))
            (save record)
            (when-not (clear-unit! conn id true) (say "collect" (str "run " id " answered again; its unit stays")))
            (say "run" id)
            (say "result" (:outcome record))
            {:record record :exit 0})))
      (finally (remote/close! conn)))))

(defn diff!
  "Copies `target`'s system to its machine and reports the version changes
  against the system it runs. Throws when it cannot compare them."
  [target say]
  (let [conn (remote/connect (:machine target) (:ssh target))
        out  (get-in target [:system :out])]
    (try
      (remote/copy! conn [out])
      (let [running (or (:current (snapshot conn target nil))
                        (fail "failed" (str "cannot read the running system of " (:name target))))]
        (say "running" running)
        (doseq [line (or (seq (filter #(str/includes? % "→")
                                      (str/split-lines (remote/exec! conn (str "nix store diff-closures " (q running) " " (q out))))))
                         ["none"])]
          (say "changes" line)))
      (finally (remote/close! conn)))))
