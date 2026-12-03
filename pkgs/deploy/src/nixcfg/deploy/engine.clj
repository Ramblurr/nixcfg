(ns nixcfg.deploy.engine
  "Deploys one evaluated target from built paths: prepare, activate in the machine's
  `nixcfg-activate.service`, verify. Reports through `io` `:say` and `:save`."
  (:require
   [cheshire.core :as json]
   [clojure.set :as set]
   [clojure.string :as str]
   [nixcfg.deploy.remote :as remote]))

(def unit "nixcfg-activate.service")

(def plans
  "Steps of the activation unit, by target activation and action."
  {"nixos"           {"switch" [:profile :switch-to-configuration] "boot" [:profile :switch-to-configuration]
                      "test"   [:switch-to-configuration]          "dry-activate" [:switch-to-configuration]
                      "rollback" [:profile :switch-to-configuration] "reboot" [:reboot]}
   "program"         (assoc (zipmap ["switch" "boot" "test" "dry-activate" "rollback"] (repeat [:program])) "reboot" [:reboot])
   "microvm-hot"     {"switch" [:hot-switch :install] "boot" [:hot-switch :install] "test" [:hot-switch]
                      "dry-activate" [:hot-switch] "install" [:install :start] "rollback" [:rollback] "reboot" [:reboot]}
   "microvm-restart" {"switch" [:install :restart] "boot" [:install] "install" [:install :start] "rollback" [:rollback]
                      "reboot" [:reboot]}})

(def refusals
  {"microvm-restart/test"         "it has no hot switch; it runs a new system only after a restart"
   "microvm-restart/dry-activate" "its store is a read-only image and its system has no switch-to-configuration"
   "rollback"                     "a host rolls back to a system from its Swamp deploy history; run deploy rollback without --direct"
   "install"                      "it is a host; install applies only to guests"})

(def expectations
  "What verify requires after each action, as `[path want]`. `want` is `:out`, `:before`,
  `:to` (the pinned rollback runner), a literal, or a path into the snapshot after."
  {:host  {"switch"       [[[:current] :out] [[:profile] :out]]
           "boot"         [[[:current] :before] [[:profile] :out]]
           "test"         [[[:current] :out]]
           "dry-activate" [[[:current] :before] [[:profile] :before]]
           "rollback"     [[[:current] :out] [[:profile] :out]]
           "reboot"       [[[:current] [:profile]] [[:profile] :before]]}
   :guest {"switch"       [[[:current] :out] [[:runner :toplevel] :out]]
           "boot"         [[[:runner :toplevel] :out]]
           "test"         [[[:current] :out]]
           "dry-activate" [[[:current] :before] [[:runner :current] :before]]
           "install"      [[[:runner :toplevel] :out] [[:vm] "active"]]
           "rollback"     [[[:runner :current] :to] [[:current] [:runner :toplevel]] [[:vm] "active"]]
           "reboot"       [[[:current] [:runner :toplevel]] [[:vm] "active"]]}})

(def path-names
  {[:current] "running system" [:profile] "boot profile" [:runner :toplevel] "runner system"
   [:runner :current] "current runner" [:vm] "guest service"})

(def q remote/quote-arg)

(defn guest? [target] (= "guest" (:kind target)))

(defn- fail [outcome msg & [data]]
  (throw (ex-info msg (merge {:outcome outcome :exit 1} data))))

(defn plan
  "Returns the activation steps for `action` on `target`, or throws why not. A host rolls back only to
  the system its `:rollback` names."
  [{:keys [name activation] :as target} action]
  (or (when-not (and (= "rollback" action) (not (guest? target)) (nil? (:rollback target)))
        (get-in plans [activation action]))
      (fail "failed-before-activation" (str name " cannot " action ": " (or (refusals (str activation "/" action)) (refusals action))))))

(defn artifacts
  "Returns the `{:out :drv}` paths the activation `steps` of `target` need built. A host rollback
  needs none: its system is one the machine ran."
  [target steps]
  (let [paths {:profile [:system] :switch-to-configuration [:system] :program [:system]
               :hot-switch [:guest :switch] :install [:guest :install]}]
    (when-not (:rollback target)
      (distinct (keep #(some->> (paths %) (get-in target)) steps)))))

(defn- state-dir [{:keys [guest name]}] (str (:stateDir guest) "/" name))

(defn- guest-service [target] (str "microvm@" (:name target) ".service"))

(defn- in-guest
  "Returns shell for the VM host that runs `script` with sh in guest `target` over VSOCK, whatever
  root's login shell is there: zsh, for one, fails on a glob that matches nothing."
  [target script]
  (str "ssh -n -o BatchMode=yes -o ConnectTimeout=5 " (q (str "root@" (get-in target [:guest :vsock]))) " "
       (q (str "sh -c " (q script)))))

(defn- guest-cmd
  "Returns shell for the VM host that runs `cmd` in guest `target` over VSOCK only if the guest there
  has the target's name as its host name. Another guest answering at that address runs nothing."
  [target cmd]
  (in-guest target (str "[ \"$(cat /proc/sys/kernel/hostname)\" = " (q (:name target)) " ] && " cmd)))

(defn- guest-read-cmd
  "Returns shell for the VM host that runs `cmd` in guest `target` when it answers as itself, prints
  `<prefix>answers-as:<host name>` when another guest answers at its address, and nothing when none does."
  [target cmd prefix]
  (str (in-guest target (str "h=$(cat /proc/sys/kernel/hostname); if [ \"$h\" = " (q (:name target)) " ]; "
                             "then " cmd "; else echo \"" prefix "answers-as:$h\"; fi"))
       " 2>/dev/null"))

(defn- guest-system-cmd
  "Returns shell for the VM host that prints the system guest `target` runs, `answers-as:<host name>`
  when another guest answers at its address, or nothing when none does."
  [target]
  (guest-read-cmd target "readlink -e /run/current-system" ""))

(defn- rollback-script
  "Moves the runner links from `from` to `to` once `to` can boot a system. First saves the pin on the
  VM host, so that a retry resumes this move. Restarts the guest unless its service is active, booted
  `to`, and the guest runs the system `to` boots."
  [target {:keys [from to]}]
  (let [service (guest-service target)]
    (str "cd " (q (state-dir target)) "\n"
         "sys=$(grep -o -m1 'init=/[^ ]*/init' " (q (str to "/bin/microvm-run")) " | sed 's,^init=,,; s,/init$,,')\n"
         "[ -n \"$sys\" ] && [ -e \"$sys\" ] || { echo " (q (str "the old runner " to " has no system to boot")) " >&2; exit 1; }\n"
         "case \"$(readlink current) $(readlink old)\" in\n"
         "  " (str/join "|" (map q [(str from " " to) (str to " " to) (str to " " from)])) ") ;;\n"
         "  *) echo 'the runners changed since the plan' >&2; exit 1;;\n"
         "esac\n"
         "printf '%s\\n' " (q (str from " " to)) " > rollback-pin.new\n"
         "mv -Tf rollback-pin.new rollback-pin\n"
         "swap() { ln -sfnT \"$1\" \"$2.new\"; mv -Tf \"$2.new\" \"$2\"; }\n"
         "swap " (q to) " current\n"
         "swap " (q from) " old\n"
         "swap \"$sys\" toplevel\n"
         "[ \"$(systemctl is-active " service ")\" = active ] && [ \"$(readlink booted)\" = " (q to) " ]"
         " && [ \"$(" (guest-system-cmd target) ")\" = \"$sys\" ] || systemctl restart " service)))

(defn- hot-switch-script
  "Returns shell that hot-switches guest `target` with `action`. A switch that fails, and that moved the
  guest from another system to the target's (a before-read that is a store path, never an identity
  refusal or nothing), sets $switched to its exit status and goes on, so that
  the next steps install the runner that boots that system, as a host's boot profile is set before it
  activates. A switch that fails while the guest already ran the target's system exits."
  [target action]
  (let [out    (q (get-in target [:system :out]))
        switch (str (q (str (get-in target [:guest :switch :out]) "/bin/microvm-switch"))
                    " " (q (str "root@" (get-in target [:guest :vsock]))) " " action)]
    (str (guest-cmd target "true") " || { echo "
         (q (str (get-in target [:guest :vsock]) " does not answer as " (:name target)))
         " >&2; exit 1; }\n"
         (if (= "switch" action)
           (str "before=$(" (guest-system-cmd target) ") || true\n"
                "switched=0\n" switch " || switched=$?\n"
                "[ \"$switched\" = 0 ] || { [ \"${before#/nix/store/}\" != \"$before\" ] && [ \"$before\" != " out " ]"
                " && [ \"$(" (guest-system-cmd target) ")\" = " out " ]; } || exit \"$switched\"")
           switch))))

(def ^:private install-failed
  "The line the activation unit prints when the runner install fails, before its exit status."
  "installing the runner failed: exit ")

(defn unit-script
  "Returns the shell script the activation unit runs for `steps`. A host rollback switches. A guest
  switch that failed after it activated the target's system exits with its status after all steps,
  also when the runner install then fails, which it reports as [[install-failed]]."
  [target action steps {:keys [pin install-script]}]
  (let [out    (get-in target [:system :out])
        action (if (= "rollback" action) "switch" action)]
    (str/join "\n" (concat
                    ["set -e"]
                    (for [step steps]
                      (case step
                        :profile                 (str "nix-env -p /nix/var/nix/profiles/system --set " (q out))
                        :switch-to-configuration (str (q (str out "/bin/switch-to-configuration")) " " action)
                        :program                 (str (q (str out "/" (:program target))) " " action " " (q out))
                        :hot-switch              (hot-switch-script target action)
                        :install                 (str "bash -e <<'NIXCFG_INSTALL' || { s=$?; echo \"" install-failed "$s\" >&2; "
                                                      "[ \"${switched:-0}\" = 0 ] || s=$switched; exit \"$s\"; }\n"
                                                      install-script "\nNIXCFG_INSTALL\n"
                                                      "rm -f " (q (str (state-dir target) "/rollback-pin")))
                        :start                   (str "systemctl start " (guest-service target))
                        :restart                 (str "[ \"$(" (guest-system-cmd target) ")\" = " (q out)
                                                      " ] || systemctl restart " (guest-service target))
                        :reboot                  (str "systemctl restart " (guest-service target))
                        :rollback                (rollback-script target pin)))
                    (when (and (some #{:hot-switch} steps) (= "switch" action))
                      ["exit \"$switched\""])))))

(defn- parse-props [text]
  (into {} (for [line (str/split-lines text)
                 :let [[k v] (str/split line #"=" 2)]
                 :when (seq k)]
             [k (or v "")])))

(defn- parse-units [text]
  (let [rows (try (json/parse-string text true) (catch Exception _ nil))]
    (when-not (and (seq rows) (sequential? rows) (every? (every-pred :unit :load :active) rows))
      (throw (ex-info "systemctl list-units gave no units" {})))
    (into {} (for [{:keys [unit load active sub]} rows] [unit {:load load :active active :sub sub}]))))

(defn- parse-guest-units
  "Returns the units of a guest's `systemctl list-units` `text`, given the state `vm` of its service:
  `{}` for the `[]` a guest prints whose service is known stopped, nil when they cannot be read. A
  guest that runs has units, so its `[]` is no reading."
  [vm text]
  (if (= "active" vm)
    (try (parse-units text) (catch Exception _ nil))
    (when (= "[]" text) {})))

(def ^:private boot-id-file "/proc/sys/kernel/random/boot_id")

(defn- boot-id
  "Returns shell that prints the machine's boot id as `boot=<id>`."
  []
  (str "printf 'boot=%s\\n' \"$(cat " boot-id-file ")\"\n"))

(defn- boot-id-in [out] (some #(not-empty (second (re-matches #"boot=(.*)" %))) (str/split-lines out)))

(def ^:private managers-cmd
  "Shell that prints `ok`, then ` user@<uid>.service=<ActiveState>/<Job>` for the user manager of each
  lingering user, both read in one query. `Job` is the id of its queued or running job, or empty. Prints
  nothing when a query fails or has no ActiveState, so that the list counts as unread."
  (str "{ o=ok; for f in /var/lib/systemd/linger/*; do [ -e \"$f\" ] || continue; "
       "u=$(id -u -- \"${f##*/}\" 2>/dev/null) || continue; "
       "s=$(systemctl show -p ActiveState -p Job \"user@$u.service\") || exit 1; "
       "a=$(printf '%s\\n' \"$s\" | sed -n 's/^ActiveState=//p'); "
       "j=$(printf '%s\\n' \"$s\" | sed -n 's/^Job=//p'); "
       "[ -n \"$a\" ] || exit 1; "
       "o=\"$o user@$u.service=$a/$j\"; done; printf %s \"$o\"; }"))

(defn- parse-managers
  "Returns the `{unit {:active :job}}` of the user managers [[managers-cmd]] printed as `text`, or nil
  when it did not run."
  [text]
  (when (str/starts-with? (str text) "ok")
    (into {} (for [kv (rest (str/split text #" "))
                   :let [[u s] (str/split kv #"=" 2)
                         [active job] (str/split (str s) #"/" 2)]]
               [u {:active active :job (not-empty job)}]))))

(defn snapshot
  "Reads the systems and units of `target`'s machine, and as `:managers` the user managers of lingering
  users where the target's system runs. For a guest, also reads its own units as `:guest-units`, its
  boot id as `:guest-boot` and its `systemctl is-system-running` as `:guest-state`. A guest's running
  system, managers, boot and units come from one read, only when it answers as itself; a guest whose
  service is inactive or failed runs none. `:managers` and `:guest-units` are nil when they cannot be
  read, also when the guest's unit list exits nonzero. With `out`, also reads whether booting `out`
  needs a reboot. Throws when the machine's units cannot be read."
  [conn target out]
  (let [paths (if (guest? target)
                (into {[:runner :pin]   (str "cat " (q (str (state-dir target) "/rollback-pin")) " 2>/dev/null")
                       [:runner :boots] (str "grep -o -m1 'init=/[^ ]*/init' " (q (str (state-dir target) "/current/bin/microvm-run"))
                                             " 2>/dev/null | sed 's,^init=,,; s,/init$,,'")}
                      (for [l ["current" "old" "toplevel"]]
                        [[:runner (keyword l)] (str "readlink " (q (str (state-dir target) "/" l)))]))
                {[:current] "readlink -e /run/current-system" [:profile] "readlink -e /nix/var/nix/profiles/system"})
        paths (assoc paths [:boot-id] (str "cat " boot-id-file))
        props (parse-props
               (remote/exec! conn
                             (str (str/join (for [[path cmd] paths]
                                              (str "printf '" (str/join "." (map name path)) "=%s\\n' \"$(" cmd ")\"\n")))
                                  (when (guest? target)
                                    (str "vm=$(systemctl is-active " (guest-service target) "); printf 'vm=%s\\n' \"$vm\"\n"
                                         "if [ \"$vm\" = active ]; then "
                                         (guest-read-cmd target (str "printf 'current=%s\\n' \"$(readlink -e /run/current-system)\"; "
                                                                     "printf 'managers=%s\\n' \"$(" managers-cmd ")\"; "
                                                                     "printf 'guest-boot=%s\\n' \"$(cat " boot-id-file ")\"; "
                                                                     "printf 'guest-state=%s\\n' \"$(systemctl is-system-running)\"; "
                                                                     "u=$(systemctl list-units --all --output=json) && printf 'guest-units=%s\\n' \"$u\"")
                                                         "current=")
                                         "; elif [ \"$vm\" = inactive ] || [ \"$vm\" = failed ]; then echo managers=ok; echo 'guest-units=[]'; fi\n"))
                                  (when-not (guest? target)
                                    (str "printf 'managers=%s\\n' \"$(" managers-cmd ")\"\n"))
                                  (when out
                                    (str "for f in kernel initrd kernel-params; do cmp -s /run/booted-system/$f "
                                         (q out) "/$f || echo reboot=$f; done\n"))
                                  "units=$(systemctl list-units --all --output=json) || exit 1\n"
                                  "printf 'units=%s\\n' \"$units\"")))]
    (reduce (fn [snap path] (assoc-in snap path (not-empty (props (str/join "." (map name path))))))
            {:current (when-not (str/starts-with? (str (props "current")) "answers-as:") (not-empty (props "current")))
             :answers-as (some->> (props "current") (re-matches #"answers-as:(.*)") second)
             :vm (not-empty (props "vm"))
             :managers (parse-managers (props "managers"))
             :guest-units (when (guest? target) (parse-guest-units (props "vm") (props "guest-units")))
             :guest-boot (not-empty (props "guest-boot"))
             :guest-state (not-empty (props "guest-state"))
             :reboot? (contains? props "reboot") :units (parse-units (props "units"))}
            (keys paths))))

(defn left-stopped
  "Returns the units switch-to-configuration output `lines` report stopping and not starting again."
  [lines]
  (let [said #(set (for [line lines, :let [units (second (re-find % line))] :when units, u (str/split units #",\s*")] u))]
    (set/difference (said #"^\s*stopping the following units: (.+)$") (said #"^\s*(?:re)?starting the following units: (.+)$"))))

(def ^:private ignored #"^(session-[^.]+\.scope|nixcfg-activate\.service|run-[^.]+\.(service|scope))$")

(defn- socket-starts?
  "Returns whether a socket of `sockets` (`systemctl list-sockets` rows) is active in `units`
  and activates unit `u`. An Accept=yes socket `foo.socket` starts `foo@<connection>.service`."
  [sockets units u]
  (some (fn [{:keys [unit activates]}]
          (and (= "active" (get-in units [unit :active]))
               (if activates
                 (contains? (set (flatten [activates])) u)
                 (and (str/starts-with? u (str/replace unit #"\.socket$" "@")) (str/ends-with? u ".service")))))
        sockets))

(defn unit-checks
  "Compares unit states `before` and `after` a change, flagging failures and bad unit files in `after`
  and `earlier` samples. A unit of `left-stopped` that an active socket can start, or that `after`
  marks `:done?` (a oneshot that ran to success after it stopped), is not flagged."
  [before after left-stopped sockets & [earlier]]
  (let [watch  #(remove (fn [[u]] (re-find ignored u)) %)
        seen   (mapcat watch (cons after earlier))
        failed (fn [units] (set (for [[u s] units :when (= "failed" (:active s))] u)))]
    {:newFailedUnits (sort (set/difference (failed seen) (failed before)))
     :stoppedUnits   (sort (for [[u s] (watch after)
                                 :when (and (left-stopped u) (= "inactive" (:active s))
                                            (not (#{"not-found" "masked"} (:load s)))
                                            (not (:done? s))
                                            (not (socket-starts? sockets after u)))]
                             u))
     :badLoadStates  (sort (set (for [[u s] seen
                                      :when (and (#{"bad-setting" "error"} (:load s))
                                                 (not= (:load s) (get-in before [u :load])))]
                                  u)))}))

(defn stopped-managers
  "Returns the user managers that are active in `before` and inactive or failed in `after`, both
  `{unit {:active}}` as [[snapshot]] reads them. A manager not in `after` is not flagged."
  [before after]
  (sort (for [[u s] before
              :when (and (= "active" (:active s)) (#{"inactive" "failed"} (get-in after [u :active])))]
          u)))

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

(def ^:private lock-file "/run/nixcfg-activate.lock")

(def ^:private lock (str "{ exec 9>>" lock-file " && flock -w 10 9; } || { echo lock-failed; exit 1; }\n"))

(def ^:private fence-dir "/nix/var/nixcfg-deploy/")

(def ^:private fence-file
  "The runs refused a submission on the machine, one id per line. Written and read under the activation
  lock. It is on disk on every host, so that a fence outlives a reboot of the machine."
  (str fence-dir "fence"))

(def ^:private reboot-file
  "The host reboot that holds the machine until it has verified the new boot, as `<run id> <until>`,
  `<until>` in seconds since the epoch on the machine. Written and read under the activation lock, on
  disk so that it outlives the reboot. A reboot that never removes it lets go at `<until>`."
  (str fence-dir "reboot"))

(def ^:private reboot-held
  "Shell that, under the activation lock, says `held-by=<run id>` and exits while a host reboot holds
  the machine."
  (str "if [ -e " reboot-file " ] && read -r held_by held_until < " reboot-file
       " && [ \"$(date +%s)\" -lt \"$held_until\" ]; then echo \"held-by=$held_by\"; exit 0; fi\n"))

(defn- held-by [out] (second (re-find #"(?m)^held-by=(\S+)$" (str out))))

(defn- fence-check
  "Returns shell that, under the activation lock, sets $fence to whether run `id` is fenced: `yes`, `no`,
  or `unreadable` when the fence file exists and cannot be read."
  [id]
  (str "if [ -e " fence-file " ] || [ -L " fence-file " ]; then grep -qxF " (q id) " " fence-file " 2>/dev/null; "
       "case $? in 0) fence=yes;; 1) fence=no;; *) fence=unreadable;; esac; else fence=no; fi\n"))

(defn- fenced-script
  "Returns shell that, under the activation lock, says `fenced` and exits if run `id` is fenced, and says
  `fence-unreadable` and exits if it cannot tell."
  [id]
  (str (fence-check id)
       "case $fence in yes) echo fenced; exit 0;; unreadable) echo fence-unreadable; exit 0;; esac\n"))

(defn- unit-state
  "Reads the activation unit's properties. Throws when one it needs is missing."
  [conn & {:as opts}]
  (let [required ["LoadState" "ActiveState" "Result" "ExecMainStatus" "Description"]
        state    (parse-props (remote/exec! conn (str "systemctl show -p " (str/join "," required) ",InvocationID " unit) opts))]
    (when-not (and (#{"loaded" "not-found"} (state "LoadState")) (every? (comp seq state) required)
                   (parse-long (state "ExecMainStatus")))
      (throw (ex-info (str "cannot read " unit) {})))
    state))

(defn- journal
  "Returns the output lines of unit invocation `inv`, or nil when they cannot be read."
  [conn inv opts]
  (let [{:keys [exit out]} (remote/run conn (str "journalctl --no-pager --quiet --output=cat _SYSTEMD_INVOCATION_ID=" (q inv))
                                       (assoc opts :once? true))]
    (when (and (seq inv) (zero? exit)) (remove str/blank? (str/split-lines out)))))

(defn- running? [state] (contains? transitional (state "ActiveState")))

(defn- description
  "Returns the Description of run record `rec`'s activation unit, which names what it deploys:
  `deploy <action> <target> rev <sha> run <id> by <label> via <path>`, with `-` for a run of no known
  revision, a host rollback to a system no stored run produced."
  [rec]
  (str "deploy " (:action rec) " " (:target rec) " rev " (or (get-in rec [:revision :sha]) "-") " run " (:id rec)
       " by " (get-in rec [:by :label]) " via " (:path rec)))

(def ^:private description-grammar
  "The fields of a Description [[description]] writes, as a regex both Java and POSIX ERE read alike.
  The run id is the fourth group."
  "^deploy ([^ ]+) ([^ ]+) rev ([^ ]+) run ([^ ]+) by (.+) via ([^ ]+)$")

(defn- described
  "Returns the run an activation unit's `state` describes, as `{:action :target-name :sha :id :label :path}`,
  or nil when its Description is not one [[description]] writes."
  [state]
  (some-> (some->> (re-find (re-pattern description-grammar) (str (state "Description")))
                   rest
                   (zipmap [:action :target-name :sha :id :label :path]))
          (update :sha #(when-not (= "-" %) %))))

(defn- run-of [state] (:id (described state)))

(defn- unit-record [state]
  {:name unit :invocationId (state "InvocationID") :result (state "Result")
   :exitStatus (some-> (state "ExecMainStatus") parse-long)})

(defn- ended? [state] (#{"active" "failed"} (state "ActiveState")))

(defn- on-unit-of
  "Returns shell that reads the activation unit once and runs the shell of `cases` for what it is to
  run `id`: `:absent` (no unit loaded), `:foreign` (another run's), `:running`, or `:ended` (with its
  ActiveState in $state). Any other unit, or a failed read, exits 1 having run none. Takes the
  activation lock first unless `locked?`."
  [id locked? {:keys [absent foreign running ended]}]
  (let [prop #(str "$(printf '%s\\n' \"$props\" | sed -n 's/^" % "=//p')")]
    (str (when-not locked? lock)
         "props=$(systemctl show -p LoadState,ActiveState,Description " unit ") || exit 1\n"
         "case \"" (prop "LoadState") "\" in not-found) " absent "; exit;; loaded) ;; *) exit 1;; esac\n"
         "run=$(printf '%s\\n' \"$props\" | sed -n 's/^Description=//p' | sed -nE " (q (str "s/" description-grammar "/\\4/p")) ")\n"
         "case \"$run\" in " (q id) ") ;; '') exit 1;; *) " foreign "; exit;; esac\n"
         "state=" (prop "ActiveState") "\n"
         "case \"$state\" in active|failed) ;; *) " running "; exit;; esac\n"
         ended)))

(defn- clear-unit!
  "Stops and resets the activation unit if it is run `id`'s and has ended, in one step on the machine.
  Answers only from a unit state it read: `:cleared`, `:kept` if it reads as still loaded, `:running`
  if it has not ended, `:absent` if no unit is loaded, `:foreign` if another run's is. Returns nil when
  it cannot tell, also after a stop whose result it cannot read. `locked?`: the caller holds the
  activation lock."
  [conn id & [locked?]]
  (let [out (:out (remote/run conn (on-unit-of id locked?
                                               {:absent "echo absent" :foreign "echo foreign" :running "echo running"
                                                :ended  (str "systemctl stop " unit "; systemctl reset-failed " unit " 2>/dev/null\n"
                                                             "load=$(systemctl show -p LoadState --value " unit ") || exit 1\n"
                                                             "case \"$load\" in not-found) echo cleared;; loaded) echo kept;; *) exit 1;; esac")})))]
    ({"cleared" :cleared "kept" :kept "running" :running "absent" :absent "foreign" :foreign} (str/trim out))))

(defn- succeeded? [state] (= ["active" "success" "0"] (map state ["ActiveState" "Result" "ExecMainStatus"])))

(defn- watch!
  "Follows run `id`'s activation unit to its end and returns its final state with its output `:lines`,
  nil when its journal could not be read whole; `seen!` gets its first state. Gives up when the
  machine is silent, or the unit has not started, for `remote/reconnect-ms`."
  [conn id {:keys [say interrupts]} seen!]
  (let [stop?    #(>= @interrupts 2)
        machine  (:machine conn)
        start-by (+ (remote/now-ms) remote/reconnect-ms)
        bounded  (fn [deadline] {:deadline (min deadline (+ (remote/now-ms) 5000)) :give-up? stop?})
        log      (fn [lines state deadline]
                   (when-let [all (journal conn (state "InvocationID") (bounded deadline))]
                     (doseq [line (drop (count lines) all)] (say "log" line))
                     all))]
    (loop [lines [] deadline start-by seen? false]
      (let [state (try (unit-state conn {:deadline deadline :give-up? stop?})
                       (catch clojure.lang.ExceptionInfo _ nil))
            mine? (and state (= id (run-of state)))]
        (when (and mine? (not seen?)) (seen! state))
        (cond
          (stop?) (fail "unknown" (str "stopped watching; " unit " may still run on " machine))
          (nil? state) (if (< (remote/now-ms) deadline)
                         (do (Thread/sleep 2000) (recur lines deadline seen?))
                         (fail "unknown" (str "lost " machine "; " unit " may still run there")))
          (not mine?) (fail "unknown" (str unit " of this run is gone from " machine))
          (running? state) (let [lines (or (log lines state deadline) lines)]
                             (Thread/sleep 2000)
                             (recur lines (+ (remote/now-ms) remote/reconnect-ms) true))
          (ended? state)
          (let [synced? (zero? (:exit (remote/run conn "journalctl --sync" (assoc (bounded deadline) :once? true))))
                all     (log lines state deadline)]
            (assoc state :lines (when synced? all)))
          (< (remote/now-ms) start-by) (do (Thread/sleep 2000) (recur lines (+ (remote/now-ms) remote/reconnect-ms) true))
          :else (fail "unknown" (str unit " is loaded on " machine " but has not started")))))))

(defn- seconds [start] (format "%.1f s" (/ (- (remote/now-ms) start) 1000.0)))

(defn- rollback-pin
  "Pins a guest rollback to exact runners and says them. The pin saved on the VM host holds while the
  runner links are as it left them before, during or after its move, so a retry resumes that move
  and a repeat never rolls forward."
  [target {{:keys [current old pin]} :runner} say]
  (let [[from to] (some-> pin (str/split #" "))
        {:keys [to] :as pin} (cond (and to (#{[from to] [to to] [to from]} [current old])) {:from from :to to}
                                   old {:from current :to old}
                                   :else (fail "failed-before-activation" (str (:name target) " has no old runner to roll back to")))]
    (say "from" (:from pin))
    (say "to" (cond-> to (= to current) (str " (already current)")))
    pin))

(defn- changes
  "Returns the closure diff's version lines from `from` to `to`, without the colour nix gives sizes even
  in a pipe. A failed diff throws if `strict?`."
  [conn from to strict?]
  (when (and from to (not= from to))
    (let [{:keys [exit out err]} (remote/run conn (str "nix store diff-closures " (q from) " " (q to)))]
      (cond (zero? exit) (vec (for [line (str/split-lines out) :when (str/includes? line "→")]
                                (str/replace line #"\u001b\[[0-9;]*m" "")))
            strict?      (fail "failed" (str "nix store diff-closures failed: " (last (str/split-lines (str/trim err)))))
            :else        ["unavailable"]))))

(defn- system-facts [snap]
  (cond-> (select-keys snap [:current :profile])
    (:runner snap) (assoc :runner (select-keys (:runner snap) [:current :old]))))

(defn- boot-facts
  "Returns the facts of snapshot `snap` of `target` with the machine's boot id, and for a guest its own,
  so that a reboot since then can be told."
  [target snap]
  (cond-> (assoc (system-facts snap) :bootId (:boot-id snap))
    (guest? target) (assoc :guestBootId (:guest-boot snap))))

(defn- snapshot-now [conn target] (try (snapshot conn target nil) (catch Exception _ nil)))

(defn- facts-now [conn target] (some-> (snapshot-now conn target) system-facts))

(defn- persisted
  "Returns whether snapshot `snap` of `target`'s machine shows its system set to run, as an activation
  of it leaves it, or nil when it cannot tell. A host: its running system or boot profile is the
  target's. A guest: its runner links the target's system, its current runner boots it, the guest runs
  it, or a rollback is pinned. A guest that runs but does not answer as itself leaves its running
  system unknown."
  [target snap]
  (when snap
    (let [out   (get-in target [:system :out])
          seen  (if (guest? target)
                  [(:current snap) (get-in snap [:runner :toplevel]) (get-in snap [:runner :boots])]
                  [(:current snap) (:profile snap)])
          shown (or (some #{out} seen) (and (guest? target) (get-in snap [:runner :pin])))]
      (cond shown true
            (some nil? (if (guest? target) (when (= "active" (:vm snap)) [(:current snap)]) seen)) nil
            :else false))))

(defn by-label
  "Returns `label` as a deployer label, trimmed. A deploy records labels in this form and refuses one
  that is empty in it. A label read back, whatever an older deploy wrote, stays as it is and names its
  actor in this form."
  [label]
  (str/trim label))

(defn actor-of
  "Returns the kind of deployer a `by` label names."
  [label]
  (let [label (by-label label)]
    (cond (= label "casey") "casey" (str/starts-with? label "land-queue") "land-queue" :else "agent")))

(defn new-record
  "Returns the run record of a deploy of `target` with `action` that starts now, with the target's
  `:rollback` when it has one."
  [target action {:keys [id rev by approval path reason]}]
  (cond-> {:id id :target (:name target) :machine (:machine target) :kind (:kind target) :action action
           :revision rev :by by :approval approval :path path :reason reason
           :startedAt (str (java.time.Instant/now)) :finishedAt nil :reached "prepare" :outcome nil
           :systems nil :checks nil :changes [] :unit nil :collected nil :error nil}
    (:rollback target) (assoc :rollback (:rollback target))))

(def ^:private run-record-fields
  "What each field of a run record holds, as the Swamp model's run record schema has it."
  (let [text?   #(and (string? %) (not (str/blank? %)))
        nil-or  #(some-fn nil? %)
        fields  (fn [preds] (fn [m] (and (map? m) (every? (fn [[k ok?]] (ok? (get m k))) preds))))
        systems (fields {:current (nil-or string?) :profile (nil-or string?) :bootId (nil-or string?)})]
    {:id         text?
     :target     #(and (string? %) (re-matches #"[a-z0-9][a-z0-9-]*" %))
     :machine    #(and (string? %) (re-matches #"[a-z0-9][a-z0-9-]*" %))
     :kind       (nil-or #{"host" "guest"})
     :action     #{"switch" "boot" "test" "dry-activate" "install" "rollback" "reboot"}
     :revision   (nil-or (fields {:sha #(and (string? %) (re-matches #"[0-9a-f]{40}" %))}))
     :by         (fields {:actor #{"casey" "agent" "land-queue"} :label #(and (string? %) (seq %))})
     :approval   (nil-or (fields {:by #{"casey"} :via text?}))
     :path       #{"swamp" "direct"}
     :reason     (nil-or string?)
     :startedAt  (nil-or string?)
     :finishedAt (nil-or string?)
     :reached    #{"prepare" "lock" "activate" "verify" "done"}
     :outcome    (nil-or #{"succeeded" "failed-before-activation" "failed" "unknown"})
     :systems    (nil-or (fields {:before (nil-or systems) :after (nil-or systems)}))
     :checks     (nil-or map?)
     :changes    #(and (sequential? %) (every? string? %))
     :unit       (nil-or (fields {:name string? :invocationId (nil-or string?) :result (nil-or string?)
                                  :exitStatus (nil-or integer?)}))
     :collected  (nil-or (fields {:by string? :at string?}))
     :error      (nil-or string?)}))

(defn run-record?
  "Returns whether `r` is a run record in a state the engine writes it in: every field [[new-record]]
  writes, of the type the Swamp model's run record schema gives it, and either unfinished, with no
  finish time and no outcome, or finished, with both."
  [r]
  (and (map? r)
       (every? (fn [[k ok?]] (and (contains? r k) (ok? (r k)))) run-record-fields)
       (= (nil? (:finishedAt r)) (nil? (:outcome r)))))

(defn- activate!
  "Starts this run's activation unit, follows it and returns its final state. Sets `activation` to
  `:submitted` once the machine has answered this call, just before the command that asks systemd to
  start the unit may run there. Until then a lost connection is tried again within the reconnect
  window, and a Ctrl-C stops the run before it submits."
  [conn target action steps extra {:keys [say watching interrupts] :as io} update! activation]
  (let [rec   (update! assoc :reached "activate")
        start (remote/now-ms)
        {:keys [out err exit dispatched?]}
        (remote/run conn (str lock (fenced-script (:id rec)) reboot-held "systemd-run --unit=" unit
                              " --property=Type=oneshot --property=RemainAfterExit=yes"
                              " --property=StandardOutput=journal --property=StandardError=journal"
                              " --setenv=PATH --no-block --description=" (q (description rec))
                              " -- /bin/sh -c " (q (str/replace (unit-script target action steps extra) "$" "$$"))
                              "\necho submitted=$?")
                    {:give-up? #(pos? @interrupts) :dispatch! #(reset! activation :submitted)})]
    (when-not dispatched?
      (fail "failed-before-activation" (if (pos? @interrupts)
                                         "interrupted"
                                         (str "cannot reach " (:machine conn) ": "
                                              (or (last (str/split-lines (str/trim (str err)))) (str "exit " exit))))))
    (cond (str/includes? out "lock-failed")
          (fail "failed-before-activation" (str "cannot take the activation lock on " (:machine conn)))
          (= "fenced" (str/trim out))
          (fail "failed-before-activation" (str "run " (:id rec) " is fenced on " (:machine conn) "; it may not start an activation")
                {:disposition "fenced"})
          (= "fence-unreadable" (str/trim out))
          (fail "failed-before-activation" (str "cannot read the fence on " (:machine conn)))
          (held-by out)
          (fail "failed-before-activation" (str (:machine conn) " is busy: run " (held-by out) " reboots it") {:exit 75})
          (and (re-find #"submitted=[1-9]" out) (str/includes? err "already"))
          (fail "failed-before-activation" (str (:machine conn) " is busy: " (str/trim err)) {:exit 75}))
    (reset! watching (:machine conn))
    (let [state (try (watch! conn (:id rec) io #(update! assoc :unit (unit-record %)))
                     (finally (reset! watching nil)))]
      (update! assoc :unit (unit-record state))
      (say "activate" (seconds start))
      state)))

(def settle-ms
  "How long verify waits for units and user managers to settle and for the user managers to be read."
  90000)

(def boot-ms
  "How long verify waits for a guest that runs a new boot to finish starting."
  120000)

(def ^:private not-ready
  "The `systemctl is-system-running` answers of a boot that has not finished starting, or that cannot
  tell; nil is an empty or unread answer."
  #{nil "unknown" "initializing" "starting"})

(def ^:private booted
  "The `systemctl is-system-running` answers of a boot that has finished starting and runs on: a reboot
  succeeds only on a new boot that answers one of them."
  #{"running" "degraded"})

(defn- guest-boot
  "Returns how the boot the guest runs in snapshot `snap` relates to `before`: `:new` when its service
  did not run before or the boot ids differ, `:same`, `:none` when its service does not run, or nil
  when a boot id of a running guest cannot be read."
  [before snap]
  (cond (not= "active" (:vm snap))   :none
        (nil? (:guest-boot snap))    nil
        (not= "active" (:vm before)) :new
        (nil? (:guest-boot before))  nil
        :else                        (if (= (:guest-boot before) (:guest-boot snap)) :same :new)))

(defn- judges-guest?
  "Returns whether verify judges the guest's own units after `action`. A `boot` activates nothing in
  the guest, so the old boot's health is not its result."
  [target action]
  (and (guest? target) (not= "boot" action)))

(defn- settling?
  "Returns whether snapshot `snap` must be taken again: a unit that ran `before`, on the machine or in
  a guest it judges, is in transition, a user manager it judges that was active `before` is in
  transition or has a job, those user managers or the guest's units cannot be read, or a running guest
  does not answer."
  [target judge-guest? before snap]
  (let [managers? (or (not (guest? target)) judge-guest?)]
    (or (some (fn [k] (some #(transitional (get-in snap [k % :active]))
                            (for [[u s] (k before) :when (= "running" (:sub s))] u)))
              (if judge-guest? [:units :guest-units] [:units]))
        (and managers?
             (some #(let [{:keys [active job]} (get-in snap [:managers %])] (or job (transitional active)))
                   (for [[u s] (:managers before) :when (= "active" (:active s))] u)))
        (and (nil? (:answers-as snap))
             (or (and managers? (nil? (:managers snap)))
                 (and judge-guest? (nil? (:guest-units snap)))
                 (and (guest? target) (= "active" (:vm snap)) (nil? (:current snap))))))))

(defn- ready?
  "Returns whether verify can judge the guest in snapshot `snap`: it runs the boot it ran `before`, or a
  new boot that has finished starting. A running guest whose boot before cannot be read is not ready;
  one that does not answer now is left to [[settling?]]."
  [before snap]
  (case (guest-boot before snap)
    :new (not (contains? not-ready (:guest-state snap)))
    nil  (nil? (:guest-boot snap))
    true))

(def ^:private show-units
  (str "systemctl show -p Id,LoadState,ActiveState,SubState,Type,Result,ExecMainExitTimestampMonotonic,"
       "ActiveExitTimestampMonotonic,UnitFileState,WantedBy,RequiredBy -- "))

(defn- parse-shown
  "Returns the states [[show-units]] printed as `text`, `{unit {:load :active :sub :done? :file-state
  :wanted-by}}`. `:done?` is true for a oneshot whose main process exited with success after the unit
  last left the active state: it ran again after a stop. `:wanted-by` has the units that want or
  require it."
  [text]
  (into {} (for [block (str/split text #"\n\n")
                 :let  [p     (parse-props block)
                        words #(remove str/blank? (str/split (str (p %)) #"\s+"))
                        ms    #(or (parse-long (str (p %))) 0)]
                 :when (p "Id")]
             [(p "Id") {:load       (p "LoadState") :active (p "ActiveState") :sub (p "SubState")
                        :done?      (and (= "oneshot" (p "Type")) (= "success" (p "Result"))
                                         (> (ms "ExecMainExitTimestampMonotonic") (ms "ActiveExitTimestampMonotonic")))
                        :file-state (p "UnitFileState")
                        :wanted-by  (concat (words "WantedBy") (words "RequiredBy"))}])))

(defn- shown-units [conn units]
  (when (seq units)
    (parse-shown (remote/exec! conn (str show-units (str/join " " (map q units)))))))

(defn- guest-unit-details
  "Reads in guest `target`, identity checked, the states of `units` and its sockets, as
  `{:units :sockets}`, or nil when it cannot."
  [conn target units]
  (let [{:keys [exit out]} (remote/run conn (str (guest-cmd target (str "{ s=$(systemctl list-sockets --all --output=json) || exit 1; "
                                                                         "printf 'sockets=%s\\n' \"$s\"; "
                                                                         show-units (str/join " " (map q units)) "; }"))
                                                 " || exit 1"))
        [head shown] (str/split (str out) #"\n" 2)
        sockets (try (some-> (second (re-matches #"sockets=(.*)" (str head))) (json/parse-string true))
                     (catch Exception _ nil))]
    (when (and (zero? exit) (sequential? sockets))
      {:units (parse-shown (str shown)) :sockets sockets})))

(defn- reads-guest-details?
  "Returns whether verify reads the [[guest-unit-details]] of the units a guest's switch `stopped`:
  some stopped, and the guest's units in snapshot `snap` can be compared with `before`."
  [judge-guest? stopped before snap]
  (and judge-guest? (seq stopped) (:guest-units before) (:guest-units snap)
       (not= :new (guest-boot before snap))))

(def ^:private sample-keys [:units :guest-units :guest-boot :guest-state :vm])

(defn- settled-snapshot
  "Snapshots until nothing is [[settling?]], up to [[settle-ms]], and a guest it judges is [[ready?]],
  up to [[boot-ms]]. Then reads the [[guest-unit-details]] of the units its switch `stopped`, again
  within [[settle-ms]] while they cannot be read. Returns the last snapshot with the [[sample-keys]]
  of the others as `:earlier`."
  [conn target judge-guest? stopped out before]
  (let [start     (remote/now-ms)
        settle-by (+ start settle-ms)
        boot-by   (+ start boot-ms)]
    (loop [earlier []]
      (let [snap  (snapshot conn target out)
            wait? (or (and (< (remote/now-ms) settle-by) (settling? target judge-guest? before snap))
                      (and judge-guest? (< (remote/now-ms) boot-by) (not (ready? before snap))))
            snap  (cond-> snap
                    (and (not wait?) (reads-guest-details? judge-guest? stopped before snap))
                    (assoc :guest-details (guest-unit-details conn target stopped)))]
        (if (or wait? (and (< (remote/now-ms) settle-by) (contains? snap :guest-details) (nil? (:guest-details snap))))
          (do (Thread/sleep 3000) (recur (conj earlier (select-keys snap sample-keys))))
          (assoc snap :earlier earlier))))))

(defn- still-wanted?
  "Returns whether the new system wants unit state `s` of [[parse-shown]]: enabled, or wanted or
  required by a unit active in `units`."
  [units s]
  (boolean (or (#{"enabled" "enabled-runtime"} (:file-state s))
               (some #(= "active" (get-in units [% :active])) (:wanted-by s)))))

(defn- merge-findings
  "Merges guest check results `a` and `b` of [[guest-unit-checks]]."
  [a b]
  (merge-with #(if (map? %1) (merge-with (comp sort distinct concat) %1 %2) (vec (distinct (concat %1 %2)))) a b))

(defn- guest-unit-checks
  "Returns the checks of guest `target`'s own units after `action` from `before` to `after`, named
  `<guest>/<unit>`, as `{:checks :incomplete :notes}`: `:incomplete` names the checks it could not make
  and `:notes` says why. A new boot is judged on its own: its failed units and bad unit files, once it
  has finished starting. In the same boot, the units are compared with `before`, and a unit of `stopped`,
  those its switch stopped, is a stopped unit only while the new system still wants it. When the last
  unit list cannot be read, the findings of the last sample that could are kept."
  [target action stopped before after]
  (let [g       (:name target)
        named   (fn [checks] (update-vals checks #(map (fn [u] (str g "/" u)) %)))
        units   (:guest-units after)
        boot    (guest-boot before after)
        unknown (fn [why] {:incomplete ["guestUnits"] :notes [(str "guest units unknown: " why)]})]
    (cond
      (= "boot" action)
      {:notes [(str "guest units not checked: boot starts nothing in " g)]}
      (nil? units)
      (let [earlier (:earlier after)
            i       (last (keep-indexed #(when (:guest-units %2) %1) earlier))]
        (cond-> (unknown (str "cannot read them on " g))
          i (merge-findings (guest-unit-checks target action #{} before (assoc (nth earlier i) :earlier (subvec earlier 0 i))))))
      (= :new boot)
      (cond-> {:checks (named (unit-checks {} units #{} [] (keep #(when (= (:guest-boot after) (:guest-boot %)) (:guest-units %))
                                                                 (:earlier after))))}
        (contains? not-ready (:guest-state after))
        (merge-findings (unknown (if (#{"initializing" "starting"} (:guest-state after))
                                   (str g " is still starting")
                                   (str "cannot tell whether " g " has finished starting")))))
      (nil? (:guest-units before))
      (unknown (str "cannot read them on " g))
      :else
      (let [details (:guest-details after)
            shown   (:units details)
            left    (set (filter #(still-wanted? (merge shown units) (get shown %)) stopped))
            checks  (named (unit-checks (:guest-units before) (merge-with merge shown units) left (:sockets details)
                                        (map :guest-units (:earlier after))))]
        (cond-> {:checks checks}
          (nil? boot)                      (merge-findings (unknown (str "cannot tell which boot " g " runs")))
          (and (seq stopped) (nil? details)) (merge-findings {:checks     {:stoppedUnits []}
                                                              :incomplete ["guestStoppedUnits"]
                                                              :notes      [(str "stopped units unknown: cannot read their state in " g)]}))))))

(defn- verify!
  "Checks the machine after the activation against `before`, and for a guest also the guest's own units,
  named `<guest>/<unit>`, as [[guest-unit-checks]] does. The units the target's system stopped come
  from the activation's output `lines`: on a host its own, in a guest the guest's switch. Without them
  that check is incomplete, which never fails the run. A guest's switch stops none of the VM host's
  units. A user manager of a lingering user that the change stopped is a stopped unit, in a guest named
  `<guest>/user@<uid>.service`; when the managers cannot be read, the `userManagers` check is
  incomplete. A guest `boot` judges none of the guest's units and managers. A host `reboot` judges the
  new boot's units on their own, as a guest's new boot is. A guest `reboot` fails unless both its boot ids
  were read and the guest runs a new boot that is [[booted]]."
  [conn target action before extra lines {:keys [say]} update!]
  (update! assoc :reached "verify")
  (let [host?        (not (guest? target))
        reboot?      (= "reboot" action)
        judge-guest? (judges-guest? target action)
        out          (get-in target [:system :out])
        stopped      (when lines (left-stopped lines))
        after        (settled-snapshot conn target judge-guest? (when-not host? stopped)
                                       (when (#{"switch" "boot" "rollback"} action) out) before)
        on-host      (if host? stopped #{})
        units        (merge-with merge (shown-units conn (remove #(= "active" (get-in after [:units % :active])) on-host))
                                 (:units after))
        guest        (when-not host? (guest-unit-checks target action (or stopped #{}) before after))
        managers     (cond (not (or host? judge-guest?)) []
                           (and (:managers before) (:managers after))
                           (cond->> (stopped-managers (:managers before) (:managers after))
                             (not host?) (map #(str (:name target) "/" %))))
        sockets      (when (seq on-host)
                       (json/parse-string (remote/exec! conn "systemctl list-sockets --all --output=json") true))
        unread?      (and (nil? stopped) (or host? judge-guest?))
        checks       (cond-> (assoc (merge-with #(sort (distinct (concat %1 %2)))
                                                (unit-checks (if (and host? reboot?) {} (:units before)) units (or on-host #{}) sockets
                                                             (map :units (:earlier after)))
                                                (:checks guest))
                                    :rebootPending (boolean (and host? (#{"switch" "boot" "rollback"} action) (:reboot? after)))
                                    :incomplete (vec (concat (when unread? ["stoppedUnits"]) (:incomplete guest))))
                       unread?         (assoc :stoppedUnits nil)
                       (nil? managers) (update :incomplete conj "userManagers")
                       (seq managers)  (update :stoppedUnits #(sort (distinct (concat % managers)))))
        diff         (cond (and (= action "rollback") (not host?))
                           (changes conn (get-in before [:runner :toplevel]) (get-in after [:runner :toplevel]) false)
                           reboot?
                           (changes conn (:current before) (:current after) false)
                           (not= action "dry-activate")
                           (changes conn (:current before) out false))
        failures     (concat (when-let [h (:answers-as after)]
                               [(str (get-in target [:guest :vsock]) " answers as " h ", not as " (:name target))])
                             (when (and reboot? (not host?))
                               (cond (not (and (:guest-boot before) (:guest-boot after)))
                                     [(str "cannot tell that " (:name target) " runs a new boot: its boot id "
                                           (if (:guest-boot before) "after" "before") " the restart is unknown")]
                                     (= :same (guest-boot before after))
                                     [(str (:name target) " runs the boot it ran before")]
                                     (not (booted (:guest-state after)))
                                     [(str (:name target) " runs a new boot that had not finished starting: "
                                           (or (:guest-state after) "unknown"))]))
                             (verify-failures target action before after (:pin extra))
                             (for [[k what] {:newFailedUnits "new failed units" :stoppedUnits "stopped units" :badLoadStates "bad unit files"}
                                   :when (seq (checks k))]
                               (str what ": " (str/join ", " (checks k)))))]
    (update! assoc :checks checks :changes (vec diff)
             :systems {:before (boot-facts target before)
                       :after  (if reboot? (boot-facts target after) (system-facts after))})
    (doseq [f failures] (say "verify" f))
    (when (empty? failures)
      (say "verify" (str (str/join ", " (map (comp path-names first) (get-in expectations [(if host? :host :guest) action])))
                         " as expected"))
      (when (and (or host? judge-guest?) (not-any? #{"guestUnits"} (:incomplete checks)))
        (say "verify" (if (empty? (:incomplete checks)) "no new failed, stopped or broken units" "no new failed or broken units"))))
    (when unread? (say "verify" "stopped units unknown: journal unavailable"))
    (doseq [n (:notes guest)] (say "verify" n))
    (when-not managers (say "verify" (str "user managers unknown: cannot read them on " (if host? (:machine target) (:name target)))))
    (doseq [c diff] (say "changes" c))
    (when (:rebootPending checks) (say "reboot" "needed for the new kernel"))
    (when (seq failures) (fail "failed" (first failures)))))

(defn- refuse-busy!
  "Refuses a machine whose activation unit is loaded: another run holds it."
  [conn]
  (let [state   (unit-state conn)
        machine (:machine conn)]
    (when (= "loaded" (state "LoadState"))
      (fail "failed-before-activation" (str machine " is busy: " (state "Description"))
            {:exit 75 :next (when-not (running? state) (str "deploy --direct collect " machine " once that deploy has ended"))}))))

(def reboot-ms
  "How long a host reboot waits for its machine to answer on a new boot that has finished starting."
  600000)

(defn- boot-state
  "Returns the machine's boot id and `systemctl is-system-running` answer as `[boot state]`, or nil
  when it does not answer before `deadline`."
  [conn deadline]
  (let [{:keys [exit out]} (remote/run conn (str (boot-id) "printf 'state=%s\\n' \"$(systemctl is-system-running)\"\n")
                                       {:once? true :deadline deadline})]
    (when (zero? exit)
      (let [props (parse-props out)] [(not-empty (props "boot")) (not-empty (props "state"))]))))

(defn- submit-reboot!
  "Asks systemd on the machine to reboot, under the activation lock, unless run `id` is fenced, an
  activation unit is loaded or another reboot holds it. First writes the [[reboot-file]] for run `id`,
  to hold the machine through the reboot and its verify. Sets `activation` to `:submitted` just before
  the reboot may be asked for. Throws when it was not."
  [conn id {:keys [interrupts]} activation]
  (let [machine (:machine conn)
        hold-s  (+ (quot (+ reboot-ms settle-ms) 1000) 300)
        {:keys [out err exit dispatched?]}
        (remote/run conn (str lock (fenced-script id) reboot-held
                              "[ \"$(systemctl show -p LoadState --value " unit ")\" = not-found ] || { echo busy; exit 0; }\n"
                              "mkdir -p " fence-dir " && printf '%s %s\\n' " (q id) " \"$(($(date +%s) + " hold-s "))\" > " reboot-file
                              " && sync " reboot-file " || { echo hold-failed; exit 0; }\n"
                              "systemctl reboot --no-block; r=$?; [ $r = 0 ] || rm -f " reboot-file "\necho rebooting=$r")
                    {:give-up? #(pos? @interrupts) :dispatch! #(reset! activation :submitted)})
        said (str/trim (str out))
        why  #(or (last (str/split-lines (str/trim (str err)))) (str "exit " exit))]
    (cond (not dispatched?)
          (fail "failed-before-activation" (if (pos? @interrupts) "interrupted" (str "cannot reach " machine ": " (why))))
          (str/includes? said "lock-failed")
          (fail "failed-before-activation" (str "cannot take the activation lock on " machine))
          (= "fenced" said)
          (fail "failed-before-activation" (str "run " id " is fenced on " machine "; it may not reboot it") {:disposition "fenced"})
          (= "fence-unreadable" said)
          (fail "failed-before-activation" (str "cannot read the fence on " machine))
          (= "busy" said)
          (fail "failed-before-activation" (str machine " is busy: an activation is loaded") {:exit 75})
          (held-by said)
          (fail "failed-before-activation" (str machine " is busy: run " (held-by said) " reboots it") {:exit 75})
          (= "hold-failed" said)
          (fail "failed-before-activation" (str "cannot write " reboot-file " on " machine))
          (re-find #"rebooting=[1-9]" said)
          (fail "failed-before-activation" (str "systemctl reboot failed on " machine ": " (why))))))

(defn- await-boot!
  "Waits up to [[reboot-ms]] from `start` for the machine to answer on a boot other than `old` that is
  [[booted]], and calls `seen!` with the new boot's id when it first answers on one. Returns the last
  `systemctl is-system-running` answer of the new boot. Throws when no new boot answered."
  [conn old start {:keys [interrupts watching]} seen!]
  (let [machine  (:machine conn)
        deadline (+ start reboot-ms)]
    (reset! watching machine)
    (try
      (loop [last-seen nil]
        (let [[boot state] (boot-state conn (min deadline (+ (remote/now-ms) 10000)))
              new?         (and boot (not= old boot))
              seen         (if new? [state] last-seen)]
          (when (and new? (nil? last-seen)) (seen! boot))
          (cond
            (>= @interrupts 2) (fail "unknown" (str "stopped watching; " machine " may be rebooting"))
            (and new? (booted state)) state
            (and seen (>= (remote/now-ms) deadline)) (first seen)
            (>= (remote/now-ms) deadline)
            (fail "unknown" (str machine " did not come back on a new boot within " (quot reboot-ms 1000) " s"))
            :else (do (Thread/sleep 2000) (recur seen)))))
      (finally (reset! watching nil)))))

(defn- let-go!
  "Removes the [[reboot-file]] of run `id`, under the activation lock. One that cannot be removed lets
  go on its own."
  [conn id]
  (remote/run conn (str lock "if [ -e " reboot-file " ] && read -r held_by held_until < " reboot-file
                        " && [ \"$held_by\" = " (q id) " ]; then rm -f " reboot-file "; fi")
              {:once? true}))

(defn- reboot-host!
  "Reboots host `target`'s machine and verifies its new boot, once it is [[booted]]. Records the new
  boot's id as soon as the machine answers on it, and holds the machine until the verify ends. Refuses
  the machine this runs on."
  [conn target {:keys [say] :as io} update! activation]
  (let [machine (:machine conn)]
    (when (:local? conn)
      (fail "failed-before-activation" (str machine " cannot reboot itself: deploy runs there; reboot it by hand")))
    (refuse-busy! conn)
    (let [before (snapshot conn target nil)
          rec    (update! assoc :systems {:before (boot-facts target before)} :reached "activate")
          start  (remote/now-ms)]
      (submit-reboot! conn (:id rec) io activation)
      (say "activate" (str "rebooting " machine))
      (let [state (await-boot! conn (:boot-id before) start io
                               (fn [boot]
                                 (reset! activation :ended)
                                 (update! assoc-in [:systems :after] {:bootId boot})
                                 (say "activate" (str "back on a new boot in " (seconds start)))))]
        (try
          (when-not (booted state)
            (fail "failed" (str machine " runs a new boot that had not finished starting within " (quot reboot-ms 1000) " s"
                                ": " (or state "unknown"))))
          (verify! conn target "reboot" before {} [] io update!)
          (finally (let-go! conn (:id rec))))))))

(defn- refuse-missing-system!
  "Refuses a host rollback to a system its machine no longer has."
  [conn target]
  (let [out (get-in target [:system :out])]
    (when (= "no" (remote/exec! conn (str "if [ -e " (q (str out "/bin/switch-to-configuration")) " ]; then echo yes; else echo no; fi")))
      (fail "failed-before-activation" (str out " is not on " (:machine conn) " to roll back to")))))

(defn- deploy-target!
  "Prepares, activates and verifies `target` with `action`. Records progress through `update!` and
  moves `activation` on as the unit is submitted and ends. A host rollback to the system the host
  already runs and boots activates nothing. Throws why the deploy failed."
  [conn target action {:keys [say interrupts] :as io} update! activation]
  (let [machine (:machine conn)
        steps   (plan target action)
        _       (refuse-busy! conn)
        _       (when (:rollback target) (refuse-missing-system! conn target))
        pin     (when (and (= action "rollback") (guest? target)) (rollback-pin target (snapshot conn target nil) say))
        copy    (remote/now-ms)
        _       (remote/copy! conn (map :out (remove #{(get-in target [:guest :install])} (artifacts target steps))))
        extra   (cond-> {:pin pin}
                  (some #{:install} steps)
                  (assoc :install-script (remote/install-script! conn (get-in target [:guest :install :out]))))
        _       (say "copy" (if (:local? conn) (str "skipped; " machine " is this machine") (seconds copy)))
        _       (when (pos? @interrupts) (fail "failed-before-activation" "interrupted"))
        before  (snapshot conn target nil)
        _       (update! assoc :systems {:before (boot-facts target before)})]
    (if (and (:rollback target) (= [(get-in target [:system :out])] (distinct ((juxt :current :profile) before))))
      (do (update! assoc-in [:systems :after] (system-facts before))
          (say "activate" (str "skipped; " machine " already runs and boots " (get-in target [:system :out]))))
      (let [state (activate! conn target action steps extra io update! activation)]
        (reset! activation :ended)
        (when-not (succeeded? state)
          (update! assoc-in [:systems :after] (facts-now conn target))
          (fail "failed" (str (format "%s ended %s (%s, exit %s)" unit (state "ActiveState") (state "Result") (state "ExecMainStatus"))
                              (some #(when (str/starts-with? % install-failed) (str "; " %)) (:lines state)))))
        (verify! conn target action before extra (:lines state) io update!)))))

(def ^:private unexplained-outcome
  "The outcome of a run that failed without naming one, by how far its activation got: `:none`
  (nothing was submitted), `:submitted` (the unit may run, its end unseen) or `:ended`."
  {:none "failed-before-activation" :submitted "unknown" :ended "failed"})

(defn run-target!
  "Deploys `target` with `action` from built paths and run `record`, or reboots a host with
  [[reboot-host!]]. Returns `{:record :exit :saved?}`,
  with `:disposition` `fenced` when the machine refused the run a submission.
  A progress save that fails is reported and the run goes on; the final save decides `:saved?`.
  Clears the activation unit only if `io` has `:clear?`, the unit ended and `save` took the final record."
  [target action record {:keys [say save clear?] :as io}]
  (let [rec        (atom record)
        update!    (fn [f & args]
                     (let [r (apply swap! rec f args)]
                       (try (save r) (catch Exception e (say "warning" (str "cannot save progress: " e))))
                       r))
        conn       (remote/connect (:machine target) (:ssh target))
        machine    (:machine conn)
        activation (atom :none)
        start      (remote/now-ms)]
    (save record)
    (try
      (let [ended  (try
                     (if (and (= "reboot" action) (not (guest? target)))
                       (reboot-host! conn target io update! activation)
                       (deploy-target! conn target action io update! activation))
                     (swap! rec assoc :outcome "succeeded" :reached "done")
                     {:exit 0}
                     (catch Exception e
                       (let [{:keys [outcome exit next disposition]} (ex-data e)
                             error (or (ex-message e) (str e))]
                         (say "error" error)
                         (when next (say "next" next))
                         (swap! rec assoc :error error :outcome (or outcome (unexplained-outcome @activation)))
                         {:exit (or exit 1) :disposition disposition})))
            exit   (:exit ended)
            saved? (try (save (swap! rec assoc :finishedAt (str (java.time.Instant/now)))) true
                        (catch Exception e (say "error" (str "cannot save the run record: " e)) false))]
        (say "result" (str (:outcome @rec) (when (zero? exit) (str " in " (seconds start)))))
        (cond (and (not saved?) (not= :none @activation))
              (say "next" (str "deploy --direct collect " machine " once " unit " has ended"))
              (and saved? (= :ended @activation) clear? (not (#{:cleared :absent} (clear-unit! conn (:id @rec)))))
              (say "cleanup" (str unit " is still loaded on " machine)))
        {:record @rec :exit (if saved? exit 1) :saved? saved? :disposition (:disposition ended)})
      (finally (remote/close! conn)))))

(defn clear!
  "Clears run `id`'s ended activation unit on `machine`, reached through SSH alias `alias`.
  Returns the result of [[clear-unit!]]."
  [machine alias id]
  (let [conn (remote/connect machine alias)]
    (try (clear-unit! conn id) (finally (remote/close! conn)))))

(defn fence!
  "Refuses run `id` any later submission on `machine`, reached through SSH alias `alias`, unless a
  unit of the run exists. Returns `{:result :boot-id}`: the machine's current boot id, and `:fenced`,
  or for the run's unit `:running` or `:ended-active` or `:ended-failed`; nil when it cannot tell."
  [machine alias id]
  (let [conn  (remote/connect machine alias)
        write (str (fence-check id)
                   "case $fence in no) mkdir -p " fence-dir " && printf '%s\\n' " (q id) " >> " fence-file
                   " && sync " fence-file " || exit 1;; yes) ;; *) exit 1;; esac; echo fenced")]
    (try
      (let [out (:out (remote/run conn (str lock (boot-id)
                                            (on-unit-of id true {:absent write :foreign write :running "echo running"
                                                                 :ended "echo \"ended-$state\""}))))]
        {:result  ({"fenced" :fenced "running" :running "ended-active" :ended-active "ended-failed" :ended-failed}
                   (last (str/split-lines (str/trim out))))
         :boot-id (boot-id-in out)})
      (finally (remote/close! conn)))))

(defn- finished-unseen
  "Returns `rec` as collect finishes it with `outcome` and `error`, collected `by` that command. Its
  systems after are those `target` runs now, or unknown without `target`."
  [conn rec target outcome error by]
  (let [now (str (java.time.Instant/now))]
    (-> rec
        (assoc :outcome outcome :error error :collected {:by by :at now})
        (update :finishedAt #(or % now))
        (assoc-in [:systems :after] (some->> target (facts-now conn))))))

(defn- target-on
  "Returns target `target-name` as commit `sha` has it, when it is on the machine of `conn`.
  Otherwise says the run's systems after are unknown and returns nil."
  [conn target-for target-name sha say]
  (let [machine (:machine conn)
        found   (when sha (try (target-for target-name {:sha sha}) (catch Exception _ nil)))]
    (cond (= machine (:machine found)) found
          sha  (do (say "after" (str "unknown; " target-name " of this run is not on " machine)) nil)
          :else (do (say "after" "unknown; the run names no revision") nil))))

(defn- clear-collected!
  "Clears run `id`'s ended activation unit for collect, which holds the activation lock.
  Returns the exit code."
  [conn id say]
  (let [machine (:machine conn)]
    (case (clear-unit! conn id true)
      (:cleared :absent) 0
      :running (do (say "busy" (str machine " started " unit " again")) 75)
      (:kept :foreign) (do (say "collect" (str unit " is still loaded on " machine)) 1)
      (do (say "collect" (str "cannot tell whether " unit " is still loaded on " machine)) 1))))

(defn- invocation
  "Returns the invocation id of the activation unit `state`, or nil when it has none to tell it by."
  [state]
  (not-empty (state "InvocationID")))

(defn- verdict-stands?
  "Returns whether the saved record `saved` of the run of the ended activation unit `state` keeps its
  verdict: it recorded this unit's [[invocation]] with the result the unit has now, and a verdict that
  result allows, `failed` for a failed unit, `succeeded` or `failed` (of its checks) for a successful one."
  [state {:keys [outcome] :as saved}]
  (and (invocation state)
       (= (unit-record state) (:unit saved))
       (if (succeeded? state) (contains? #{"succeeded" "failed"} outcome) (= "failed" outcome))))

(defn- progress-of
  "Returns what saved record `saved` holds of the run of the ended activation unit `state`: all of it
  when it is unfinished progress of this invocation, else what it knew before activating, as a verdict
  or evidence from another unit, or one the unit contradicts, says nothing of this one."
  [state saved]
  (if (and (nil? (:outcome saved))
           (let [recorded (get-in saved [:unit :invocationId])]
             (or (nil? recorded) (= recorded (invocation state)))))
    saved
    (assoc saved :reached "activate" :finishedAt nil :checks nil :changes []
           :systems (select-keys (:systems saved) [:before]))))

(defn- unit-run-record
  "Returns the record of the run `described` by the ended activation unit `state`, with its target as
  the revision the unit names: a saved record whose verdict stands ([[verdict-stands?]]) as it is, with
  `:kept? true`, else the saved record's [[progress-of]] the run or a new one, finished from the unit.
  A saved record of another deploy than the unit names is not the run's."
  [conn state described {:keys [target-for record-for]} {:keys [say record-only?]}]
  (let [{:keys [id action target-name machine sha label path]} described
        saved (let [r (record-for id)]
                (if (= [target-name machine action] ((juxt :target :machine :action) r))
                  r
                  (do (when r (say "warning" (str "ignoring the saved record of run " id ": it names another deploy than " unit)))
                      nil)))]
    (say "run" id)
    (if (verdict-stands? state saved)
      (do (say "result" (str (:outcome saved) ", as recorded"))
          (assoc saved :kept? true))
      (let [_      (when (:outcome saved)
                     (say "warning" (format "the saved record of run %s says %s; %s ended %s (%s) as invocation %s"
                                            id (:outcome saved) unit (state "ActiveState") (state "Result") (state "InvocationID"))))
            target (target-on conn target-for target-name sha say)
            ok?    (succeeded? state)
            record (finished-unseen conn
                                    (assoc (or (some->> saved (progress-of state))
                                               (assoc (new-record (or target {:name target-name :machine machine}) action
                                                                  {:id id :rev (when sha {:sha sha}) :path path
                                                                   :by {:actor (actor-of label) :label label}})
                                                      :startedAt nil :reached "activate"))
                                           :unit (unit-record state))
                                    target
                                    (if ok? "unknown" "failed")
                                    (if ok? "activation finished; the run ended before its checks"
                                        (format "%s ended %s (%s)" unit (state "ActiveState") (state "Result")))
                                    (if record-only? "deploy collect --record-only" "deploy --direct collect"))]
        (doseq [line (take-last 20 (journal conn (state "InvocationID") {:deadline (+ (remote/now-ms) 10000)}))]
          (say "log" line))
        (say "result" (:outcome record))
        record))))

(defn- collect-unseen!
  "Finishes the saved runs on the machine that no activation unit is left for, as after a reboot
  mid-activation: each ends unknown, with the systems its target runs now. Returns `{:records :exit}`."
  [conn runs target-for {:keys [say save]}]
  (let [machine (:machine conn)]
    (say "collect" (str "no leftover activation on " machine))
    {:exit    0
     :records (mapv (fn [{:keys [id target revision error] :as saved}]
                      (say "run" id)
                      (let [record (finished-unseen conn saved (target-on conn target-for target (:sha revision) say) "unknown"
                                                    (or error (str "no activation of the run is loaded on " machine))
                                                    "deploy --direct collect")]
                        (save record)
                        (say "result" "unknown")
                        record))
                    runs)}))

(defn collect!
  "Finishes the records of runs a dead deploy left on `host`'s machine, under its activation lock:
  the run of a leftover activation unit, or without one, the `unfinished` runs. `store` has
  `target-for` (a target by name at a revision), `record-for` (a saved record by run id) and
  `unfinished` (the saved records of the machine's runs without a verdict, not yet collected).
  With `record-only?` in `io` it saves nothing and leaves the unit loaded, and with no unit answers
  for run `run-id`. Given the run's `target-name` and revision `sha`, that answer has what the target
  runs now (a guest as read from itself, identity checked), the target's system as `target-system` and
  whether the machine shows it as `persisted`. Without them, or a target not on this machine, all three
  are unknown: what the machine runs is not what a guest of it runs. That answer also has the
  machine's current `boot-id`.
  Returns `{:disposition :run-id :record}`, and unless record only, the `records` it saved and the
  `exit` code."
  [host {:keys [unfinished] :as store} {:keys [say save record-only? run-id target-name sha] :as io}]
  (let [machine (:machine host)
        conn    (remote/connect machine (:ssh host))
        release (atom nil)]
    (say "warning" "do not collect while the deploy that started this activation may still run")
    (try
      (if-not (reset! release (remote/lock! conn lock-file))
        (do (say "busy" (str machine " is starting or clearing an activation")) {:disposition "busy" :exit 75})
        (let [state (unit-state conn)
              run   (described state)]
          (cond
            (and (not= "loaded" (state "LoadState")) record-only?)
            (let [boot   (boot-id-in (:out (remote/run conn (boot-id))))
                  target (when (and target-name sha) (target-on conn (:target-for store) target-name sha say))
                  snap   (some->> target (snapshot-now conn))]
              (say "collect" (str "no leftover activation on " machine))
              {:disposition   "no-unit" :run-id run-id
               :record        {:id run-id :machine machine :systems {:after (some-> snap system-facts)}}
               :boot-id       boot
               :target-system (get-in target [:system :out])
               :persisted     (persisted target snap)})
            (not= "loaded" (state "LoadState"))
            (assoc (collect-unseen! conn (unfinished) (:target-for store) io) :disposition "no-unit")
            (not (ended? state))
            (do (say "busy" (str machine " has not finished " (state "Description"))) {:disposition "busy" :run-id (:id run) :exit 75})
            (nil? run)
            (do (say "refused" (str "not a deploy activation: " (state "Description"))) {:disposition "failed" :exit 1})
            :else
            (let [{:keys [kept?] :as record} (unit-run-record conn state (assoc run :machine machine) store io)
                  record (dissoc record :kept?)]
              (when-not (or kept? record-only?) (save record))
              (cond-> {:disposition (:outcome record) :run-id (:id run) :record record}
                (not record-only?) (assoc :records (if kept? [] [record]) :exit (clear-collected! conn (:id run) say)))))))
      (finally
        (when-let [r @release] (r))
        (remote/close! conn)))))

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
        (doseq [line (or (seq (changes conn running out true)) ["none"])] (say "changes" line)))
      (finally (remote/close! conn)))))
