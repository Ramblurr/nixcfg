(ns nixcfg.deploy.fake-world
  "A fake fleet for driving the `deploy` command: a git checkout, fake nix,
  ssh, sudo and systemd commands, and machine state under one directory."
  (:require
   [babashka.classpath :as cp]
   [babashka.fs :as fs]
   [babashka.process :as p]
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(def local-host "t-quine")

(def guard-bin
  "The directory of guards: each stands in for a command a test must never run for real, logs the call
  to `$DEPLOY_TEST_GUARD` and exits 255. It is in the source tree, so it outlives every world."
  (str (fs/parent (fs/path (.getPath (io/resource "guard-bin/guard"))))))

(def guard-log
  "Where the guards log a call that reached them, for this test run."
  (str (fs/create-temp-file {:prefix "deploy-guard." :suffix ".log"})))

(defn guard-hits
  "Returns the calls that reached a guard in this test run."
  []
  (remove str/blank? (str/split-lines (slurp guard-log))))

(def ^:private real-bin
  "A directory of links to the commands on this process's PATH, without any a guard stands in for:
  a world reaches the real ones only through it, so no real SSH, Nix or Swamp is on a world's PATH."
  (delay
    (let [dir     (fs/create-temp-dir {:prefix "deploy-real-bin."})
          guarded (set (map (comp str fs/file-name) (fs/list-dir guard-bin)))]
      (.addShutdownHook (Runtime/getRuntime) (Thread. #(fs/delete-tree dir)))
      (doseq [d     (distinct (str/split (System/getenv "PATH") #":"))
              :when (and (seq d) (fs/directory? d))
              f     (fs/list-dir d)
              :let  [n (str (fs/file-name f))]
              :when (and (not (guarded n)) (fs/executable? f) (not (fs/exists? (fs/path dir n) {:nofollow-links true})))]
        (fs/create-sym-link (fs/path dir n) f))
      (str dir))))

(defn world-path
  "Returns the PATH of world `w`: its fakes, then the guards, then [[real-bin]]."
  [w]
  (str w "/bin:" guard-bin ":" @real-bin))

(def ^:private rewrite
  "Maps a machine's paths into its directory `$W/m/$m`, undoing the map of the machine a script came through."
  (let [paths {"/run/" "run/" "/nix/var/nix/profiles/" "profiles/" "/nix/var/nixcfg-deploy/" "deploy/"
               "/proc/sys/kernel/random/boot_id" "boot_id" "/proc/sys/kernel/hostname" "hostname"
               "/var/lib/systemd/linger/" "linger/"}]
    (str "sed \""
         (str/join (for [[real mapped] paths] (str "s#$W/m/[^/]*/" mapped "#" real "#g; ")))
         (str/join (for [[real mapped] paths] (str "s#" real "#$W/m/$m/" mapped "#g; ")))
         "\"")))

(def ^:private scripts
  {"bin/uname"  (str "echo " local-host)
   "bin/ssh"    (str "cp= cm=no batch=no op= persist= opts=\n"
                     "while :; do case \"$1\" in\n"
                     "  -o) opts=\"$opts,$2\"; case \"$2\" in ControlPath=*) cp=${2#*=};; ControlMaster=*) cm=${2#*=};; BatchMode=*) batch=${2#*=};;\n"
                     "        ControlPersist=*) persist=${2#*=};; esac; shift 2;;\n"
                     "  -O) op=$2; shift 2;; -n) shift;; *) break;; esac; done\n"
                     "host=${1#root@}; shift; [ \"$1\" != -- ] || shift\n"
                     "master=$(printf '%s' \"$cp\" | sed \"s/%C/$host/\")\n"
                     "tty=no; (: < /dev/tty) 2>/dev/null && tty=yes\n"
                     "case $(readlink /proc/$$/fd/0) in /dev/null) in=null;; pipe:*) in=pipe;; /dev/pts/*|/dev/tty*) in=tty;; *) in=other;; esac\n"
                     "echo \"$host op=${op:--} tty=$tty in=$in askpass=${SSH_ASKPASS_REQUIRE:-unset} opts=${opts#,}\" >> $W/ssh-argv\n"
                     ;; With `hang-exit`, the next `-O exit` hangs, and writes when it started and ended, by a
                     ;; TERM, to `exit-hung` and `exit-ended`.
                     "case $op in '') ;; exit) if [ -e $W/hang-exit ]; then rm -f $W/hang-exit; date +%s%3N > $W/exit-hung\n"
                     "      trap 'date +%s%3N > $W/exit-ended; exit 143' TERM; sleep 600 & wait $!; fi\n"
                     "    [ -e \"$master\" ] || exit 255; rm -f \"$master\"; exit 0;;\n"
                     "  *) echo \"fake ssh: unexpected -O $op\" >&2; exit 255;; esac\n"
                     "via=new; [ -z \"$cp\" ] || [ ! -e \"$master\" ] || [ \"$cm\" = yes ] || via=master\n"
                     ;; With ProxyCommand=false SSH can only go through a control connection: without one, it connects nowhere.
                     "[ $via = master ] || case ,${opts#,}, in *,ProxyCommand=false,*) echo 'kex_exchange_identification: Connection closed by remote host' >&2; exit 255;; esac\n"
                     "echo \"$host batch=$batch master=$cm tty=$tty via=$via dir=${cp%/*}\" >> $W/ssh-calls\n"
                     "if [ $via = new ]; then\n"
                     "  if [ -e $W/auth-$host ]; then\n"
                     "    [ \"$batch\" != yes ] || { echo \"root@$host: Permission denied (publickey).\" >&2; exit 255; }\n"
                     "    echo \"Confirm user presence for key of $host\" >&2\n"
                     "    read -r touch < /dev/tty || exit 255\n"
                     "  fi\n"
                     ;; A master ends `ControlPersist` after its last session, as OpenSSH's does, in a session of its own.
                     ;; A session ending leaves `.s-$host`, which the master takes as a session, so it sees each one.
                     "  case $cm/$cp in yes/?*|auto/?*) : > \"$master\"\n"
                     "    s=${persist%s}; case $s in ''|no) s=0;; yes) s=999999;; esac\n"
                     "    setsid sh -c 'i=0; while [ -e \"$1\" ]; do if ls \"$2\".* >/dev/null 2>&1 || rm \"$2\" 2>/dev/null; then i=0; else i=$((i + 1)); fi\n"
                     "      [ $i -le $(($3 * 10)) ] || { rm -f \"$1\"; exit 0; }; sleep 0.1; done' sh \"$master\" \"${cp%/*}/.s-$host\" \"$s\""
                     " </dev/null >/dev/null 2>&1 &\n    ;;\n"
                     "  esac\n"
                     "fi\n"
                     "[ -z \"$cp\" ] || { mark=${cp%/*}/.s-$host.$$; : > \"$mark\"; trap 'rm -f \"$mark\"; : 2>/dev/null > \"${mark%.*}\"' EXIT; trap 'exit 143' TERM; }\n"
                     "echo \"ssh $host $*\" >> $W/log\n"
                     "[ ! -e $W/hang-$host ] || { trap '' TERM; sleep 600; exit 255; }\n"
                     "n=$(cat $W/down-$host 2>/dev/null || echo 0)\n"
                     "case \"$*\" in *\"$(cat $W/down-$host-when 2>/dev/null)\"*) ;; *) n=0;; esac\n"
                     "if [ \"$n\" -gt 0 ]; then echo $((n - 1)) > $W/down-$host; exit 255; fi\n"
                     "case $host in *-lan) m=${host%-lan};; *) m=$host;; esac\n"
                     "[ ! -e $W/m/$m/call-hook ] || sh $W/m/$m/call-hook \"$*\"\n"
                     "export MACHINE=$m PATH=$W/remote-bin:$PATH\n"
                     "script=$(printf '%s' \"$*\" | " rewrite ")\n"
                     "case $script in\n"
                     "*systemd-run*) mode=$(cat $W/submit-$host 2>/dev/null); rm -f $W/submit-$host;;\n"
                     "*reset-failed*) mode=$(cat $W/clear-$host 2>/dev/null); rm -f $W/clear-$host;;\n"
                     "esac\n"
                     ;; `lose` runs the script and loses all of its reply after the gate's; `steal` passes the gate, then
                     ;; another run takes the unit and the reply is lost; `refuse` loses the connection before the gate.
                     "case $mode in\n"
                     "lose) sh -c \"$script\" 2>/dev/null | grep --line-buffered -x nixcfg-deploy-ready; exit 255;;\n"
                     "refuse) rm -f \"$master\"; exit 255;;\n"
                     "save-fails) sh -c \"$script\"; s=$?; chmod a-w $W/state/nixcfg-deploy/direct; exit $s;;\n"
                     "steal) echo nixcfg-deploy-ready; read -r go; d=$W/m/$m/unit; mkdir -p $d; echo inv-other > $d/inv; echo done > $d/state; echo 0 > $d/status\n"
                     "  printf 'deploy switch %s run other by t3 thread-8 via swamp' $m > $d/desc; exit 255;;\n"
                     "esac\n"
                     "sh -c \"$script\"")
   "bin/sudo"   (str "echo \"sudo $*\" >> $W/log\n"
                     "m=" local-host "\n"
                     "export MACHINE=$m PATH=$W/remote-bin:$PATH\n"
                     "[ \"$1\" = -n ] || { echo 'sudo: a password is required' >&2; exit 1; }\n"
                     "exec bash --noprofile --norc -c \"$(printf '%s' \"$4\" | " rewrite ")\"")
   "bin/nix"    (str "echo \"nix $*\" >> $W/log\n"
                     "case \"$1\" in\n"
                     "eval)\n"
                     "  [ ! -e $W/no-targets ] || { echo \"error: flake 'x' does not provide attribute 'deployTargets'\" >&2; exit 1; }\n"
                     "  d=$W/targets; r=${2#*rev=}; r=${r%%#*}; [ ! -d $W/targets-$r ] || d=$W/targets-$r\n"
                     "  case \"$2\" in *#deployTargets) cat $d/names.json;; *) cat $d/${2##*.}.json;; esac;;\n"
                     "build)\n"
                     "  [ ! -e $W/build-fails ] || exit 1\n"
                     "  if [ -e $W/hold-build ]; then rm $W/hold-build; touch $W/build-held; while [ ! -e $W/release-build ] && [ -d $W ]; do sleep 0.1; done; fi\n"
                     "  for a; do case $a in *^out) echo \"${a%.drv^out}\";; esac; done;;\n"
                     "copy) [ ! -e $W/copy-fails ] || { echo 'error: copy failed' >&2; exit 1; }\n"
                     "  for a; do case $a in ssh://*) ssh $NIX_SSHOPTS \"${a#ssh://}\" true || exit 1;; esac; done\n"
                     "  [ ! -e $W/copy-events ] || sh $W/copy-events >&2 || exit $?\n"
                     "  if [ -e $W/hold-copy ]; then rm $W/hold-copy; touch $W/copy-held; while [ ! -e $W/release-copy ] && [ -d $W ]; do sleep 0.1; done; fi;;\n"
                     "store) [ ! -e $W/diff-fails ] || { echo 'error: path is not valid' >&2; exit 1; }; echo 'hello: 1.0 → 1.1';;\n"
                     "esac")
   "bin/bash"   (str "case \"$*\" in *'exec setsid \"$@\"'*) if [ -e $W/hold-wrapper ]; then rm $W/hold-wrapper; touch $W/wrapper-held\n"
                     "  while [ ! -e $W/release-wrapper ]; do sleep 0.1; done; fi;; esac\n"
                     "IFS=:; for d in $PATH; do [ \"$d\" = $W/bin ] || [ ! -x \"$d/bash\" ] || { b=$d/bash; break; }; done; unset IFS\n"
                     "exec \"$b\" \"$@\"")
   ;; As `systemd-run --user --scope` does, runs the command after `--` in this process; names it in `$W/scopes`.
   "bin/systemd-run" (str "while [ \"$1\" != -- ]; do shift; done; shift\n"
                          "echo \"$1\" >> $W/scopes\n"
                          "exec \"$@\"")
   ;; The user manager answers, unless the test made `no-manager` or `manager-hangs`.
   "bin/systemctl" (str "[ \"$*\" = '--user show --property=Version' ] || exec " guard-bin "/systemctl \"$@\"\n"
                        "[ ! -e $W/manager-hangs ] || exec sleep 600\n"
                        "[ ! -e $W/no-manager ] || { echo 'Failed to connect to user scope bus via local transport: No such file or directory' >&2; exit 1; }\n"
                        "echo Version=258")
   "remote-bin/mv"
   (str "[ \"$(cat $W/interrupt-at 2>/dev/null)\" != \"$(basename \"$3\")\" ] || { rm $W/interrupt-at; exit 1; }\n"
        "PATH=${PATH#*remote-bin:} exec mv \"$@\"")
   "remote-bin/nix-env"
   "ln -sfn \"$4\" \"$2\""
   "remote-bin/systemd-run"
   (str "d=$W/m/$MACHINE/unit\n"
        "[ ! -e $d/state ] || { echo 'Unit nixcfg-activate.service was already loaded' >&2; exit 1; }\n"
        "mkdir -p $d\n"
        "while [ \"$1\" != -- ]; do case \"$1\" in --description=*) printf '%s' \"${1#--description=}\" > $d/desc;; esac; shift; done\n"
        "shift\n"
        "script=$(printf '%s' \"$3\" | sed 's/[$][$]/\\x01/g')\n"
        "case $script in *'$'*) echo 'systemd would expand a $ in the command' >&2; exit 1;; esac\n"
        "set -- \"$1\" \"$2\" \"$(printf '%s' \"$script\" | sed 's/\\x01/$/g')\"\n"
        "echo inv-$$ > $d/inv\n"
        "[ ! -e $W/m/$MACHINE/queue ] || { echo queued > $d/state; exit 0; }\n"
        "echo activating > $d/state.new; mv -f $d/state.new $d/state\n"
        "setsid sh -c '\"$@\" > \"$0/log\" 2>&1; echo $? > \"$0/status\"; echo done > \"$0/state.new\"; mv -f \"$0/state.new\" \"$0/state\"'"
        " $d \"$@\" >/dev/null 2>&1 </dev/null 9>&- &\n"
        "echo $! > $d/pid\n")
   "remote-bin/journalctl"
   (str "[ ! -e $W/m/$MACHINE/journal-hangs ] || exec sleep 600\n"
        "[ \"$1\" = --sync ] || cat $W/m/$MACHINE/unit/log 2>/dev/null; true")
   "remote-bin/systemctl"
   (str "d=$W/m/$MACHINE/unit\n"
        "props() {\n"
        "  if [ ! -e $d/state ]; then printf 'LoadState=not-found\\nActiveState=inactive\\nResult=success\\nExecMainStatus=0\\nDescription=nixcfg-activate.service\\n'; return; fi\n"
        "  printf 'Description=%s\\nLoadState=loaded\\n' \"$(cat $d/desc)\"\n"
        "  [ ! -e $d/inv ] || printf 'InvocationID=%s\\n' \"$(cat $d/inv)\"\n"
        "  [ ! -e $W/m/$MACHINE/show-partial ] || return 0\n"
        "  case \"$(cat $d/state)/$(cat $d/status 2>/dev/null)\" in\n"
        "    activating/*) printf 'ActiveState=activating\\nResult=success\\nExecMainStatus=0\\n';;\n"
        "    queued/*) printf 'ActiveState=inactive\\nResult=success\\nExecMainStatus=0\\n';;\n"
        "    done/0) printf 'ActiveState=active\\nResult=success\\nExecMainStatus=0\\n';;\n"
        "    *) printf 'ActiveState=failed\\nResult=exit-code\\nExecMainStatus=%s\\n' \"$(cat $d/status)\";;\n"
        "  esac\n"
        "}\n"
        "case \"$1 $2 $3 $4 $5 $6\" in 'show -p ActiveState -p Job user@'*)\n"
        "  [ ! -e $W/m/$MACHINE/managers-fail ] || exit 1\n"
        "  f=$W/m/$MACHINE/managers/$6; if [ -e $f ]; then grep -E '^(ActiveState|Job)=' $f; else printf 'ActiveState=inactive\\nJob=\\n'; fi; exit 0;; esac\n"
        "case \"$1 $2 $3\" in\n"
        "'show -p Id,'*) f=$W/m/$MACHINE/shown-fails; n=$(cat $f 2>/dev/null || echo 0)\n"
        "  if [ \"$n\" -gt 0 ]; then echo $((n - 1)) > $f; exit 1; fi\n"
        "  shift 4; for u; do if [ -e $W/m/$MACHINE/shown/$u ]; then cat $W/m/$MACHINE/shown/$u; else\n"
        "  printf 'Id=%s\\nLoadState=not-found\\nActiveState=inactive\\nSubState=dead\\n\\n' \"$u\"; fi; done;;\n"
        "'show -p '*)\n"
        "  [ ! -e $W/m/$MACHINE/show-fails ] || exit 1\n"
        "  [ ! -e $W/m/$MACHINE/show-empty ] || exit 0\n"
        "  [ ! -e $W/m/$MACHINE/show-hangs ] || exec sleep 600\n"
        "  if [ \"$3\" = LoadState,ActiveState,Description ] && [ -e $W/m/$MACHINE/successor ]; then\n"
        "    rm $W/m/$MACHINE/successor; rm -rf $d; mkdir -p $d; echo inv-r2 > $d/inv; echo activating > $d/state\n"
        "    printf 'deploy switch %s rev 0 run r2 by casey via direct' $MACHINE > $d/desc\n"
        "  fi\n"
        "  props | while IFS='=' read -r k v; do case \",$3,\" in *\",$k,\"*)\n"
        "    if [ \"$4\" = --value ]; then printf '%s\\n' \"$v\"; else printf '%s=%s\\n' \"$k\" \"$v\"; fi;; esac; done;;\n"
        "'list-units '*)\n"
        "  [ ! -e $W/m/$MACHINE/units-fail ] || exit 1\n"
        "  [ ! -e $W/m/$MACHINE/units-hook ] || sh $W/m/$MACHINE/units-hook\n"
        "  if [ -e $W/hold-units ]; then rm $W/hold-units; touch $W/units-held; while [ ! -e $W/release-units ] && [ -d $W ]; do sleep 0.1; done; fi\n"
        "  q=$(ls $W/m/$MACHINE/units.*.json 2>/dev/null | head -n1)\n"
        "  if [ -n \"$q\" ]; then cat \"$q\"; rm \"$q\"; else cat $W/m/$MACHINE/units.json; fi\n"
        "  [ ! -e $W/m/$MACHINE/units-exit-1 ] || exit 1;;\n"
        "'list-sockets '*) cat $W/m/$MACHINE/sockets.json 2>/dev/null || echo '[]';;\n"
        "'is-system-running '*) f=$W/m/$MACHINE/system-states\n"
        "  if [ -s $f ]; then head -n1 $f; sed -i 1d $f; else echo running; fi;;\n"
        "'stop '*) [ ! -e $W/m/$MACHINE/stop-fails ] || exit 1\n"
        "  for f in fails empty; do [ ! -e $W/m/$MACHINE/show-$f-after-stop ] || touch $W/m/$MACHINE/show-$f; done\n"
        "  [ ! -e $d/pid ] || kill -TERM -- -$(cat $d/pid) 2>/dev/null; rm -rf $d;;\n"
        "'reset-failed '*) [ \"$(cat $d/state 2>/dev/null)/$(cat $d/status 2>/dev/null)\" = done/0 ] || [ ! -e $d/status ] || rm -rf $d;;\n"
        "'is-active '*) if [ -e $W/m/$MACHINE/vm-down ]; then echo inactive; else echo active; fi;;\n"
        "'restart '*|'start '*) [ \"$(cat $W/interrupt-at 2>/dev/null)\" != restart ] || { rm $W/interrupt-at; exit 1; }\n"
        "  n=${2#microvm@}; n=${n%.service}; cd $W/microvms/$n;"
        " ln -sfn \"$(readlink current)\" booted; ln -sfn \"$(readlink toplevel)\" $W/m/vm-$n/run/current-system;"
        " echo \"boot-vm-$n-$$\" > $W/m/vm-$n/boot_id; [ ! -e $W/m/vm-$n/on-boot ] || sh $W/m/vm-$n/on-boot;"
        " echo \"$1 $n\" >> $W/vm-starts;;\n"
        ;; A reboot goes down for two SSH calls, then boots the boot profile with a new boot id and no transient
        ;; units, and runs `on-boot`. With `reboot-fails` systemd refuses it; with `stays-down` it never comes back.
        "'reboot '*) [ ! -e $W/m/$MACHINE/reboot-fails ] || { echo 'Call to Reboot failed: Access denied' >&2; exit 1; }\n"
        "  m=$MACHINE; ( sleep 0.3; d=$W/m/$m\n"
        "    if [ -e $d/stays-down ]; then echo 1000000 > $W/down-$m; exit 0; fi\n"
        "    echo 2 > $W/down-$m; echo \"boot-$m-$(date +%s%N)\" > $d/boot_id; sys=$(readlink $d/profiles/system)\n"
        "    rm -rf $d/run $d/unit; mkdir -p $d/run; ln -sfn \"$sys\" $d/run/current-system; ln -sfn \"$sys\" $d/run/booted-system\n"
        "    [ ! -e $d/on-boot ] || sh $d/on-boot ) </dev/null >/dev/null 2>&1 &\n"
        "  ;;\n"
        "esac")})

(def ^:private classpath
  "This test run's classpath, absolute, for the fake `swamp`."
  (str/join ":" (map #(str (fs/absolutize %)) (cp/split-classpath (cp/get-classpath)))))

(defn- write-script! [file body]
  (fs/create-dirs (fs/parent file))
  (spit (str file) (str "#!/bin/sh\n" body "\n"))
  (fs/set-posix-file-permissions file "rwxr-xr-x"))

(defn- sh! [dir & args]
  (apply p/shell {:dir (str dir) :out :string :err :string} args))

(defn units-json
  "Returns `systemctl list-units --output=json` text for unit states, given
  as `{unit [load active sub]}`."
  [units]
  (json/generate-string (for [[u [load active sub]] units] {:unit u :load load :active active :sub sub})))

(def healthy {"sshd.service" ["loaded" "active" "running"]})

(defn system!
  "Creates a fake NixOS system named `name` and returns its path. `opts`:
  `:exit` of its switch, `:lines` it prints, `:units` it leaves behind,
  `:samples` of units that `systemctl list-units` shows first, one per call,
  `:sh` shell lines it runs, and `:hold?` to wait for the file `release`
  before it finishes."
  [w name & {:keys [exit lines units samples sh hold?]}]
  (let [dir (fs/path w "sys" name)]
    (write-script! (fs/path dir "bin" "switch-to-configuration")
                   (str "echo \"$MACHINE $1 " name "\" >> $W/activations\n"
                        (when hold? "touch $W/started; while [ ! -e $W/release ] && [ -d $W ]; do sleep 0.1; done\n")
                        (str/join (for [l lines] (str "echo '" l "'\n")))
                        (when units (str "cat " dir "/units.json > $W/m/$MACHINE/units.json\n"))
                        (str/join (for [i (range (count samples))]
                                    (str "cp " dir "/units." i ".json $W/m/$MACHINE/\n")))
                        (when sh (str sh "\n"))
                        "case $1 in switch|test) ln -sfn " dir " $W/m/$MACHINE/run/current-system;; esac\n"
                        "exit " (or exit 0)))
    (when units (spit (str (fs/path dir "units.json")) (units-json units)))
    (doseq [[i sample] (map-indexed vector samples)]
      (spit (str (fs/path dir (str "units." i ".json"))) (units-json sample)))
    (doseq [f ["kernel" "initrd" "kernel-params"]] (spit (str (fs/path dir f)) "k"))
    (str dir)))

(defn machine!
  "Creates machine `m` running `system`, with `units` or [[healthy]] ones, booted as `boot-<m>`.
  Its host name is `hostname`, by default `m`."
  [w m system & {:keys [units hostname] :or {units healthy}}]
  (let [dir (fs/path w "m" m)]
    (fs/create-dirs dir)
    (spit (str (fs/path dir "boot_id")) (str "boot-" m "\n"))
    (spit (str (fs/path dir "hostname")) (str (or hostname m) "\n"))
    (fs/create-dirs (fs/path dir "run"))
    (fs/create-dirs (fs/path dir "profiles"))
    (doseq [link ["run/current-system" "run/booted-system" "profiles/system"]]
      (fs/create-sym-link (fs/path dir link) system))
    (spit (str (fs/path dir "units.json")) (units-json units))))

(defn shown!
  "Makes `systemctl show` on machine `m` answer for each unit of `states`, `{unit {property value}}`:
  a loaded, inactive unit with those properties."
  [w m states]
  (let [dir (fs/path w "m" m "shown")]
    (fs/create-dirs dir)
    (doseq [[u props] states]
      (spit (str (fs/path dir u))
            (str (str/join (for [[k v] (merge {"Id" u "LoadState" "loaded" "ActiveState" "inactive" "SubState" "dead"} props)]
                             (str k "=" v "\n")))
                 "\n")))))

(defn reboot!
  "Reboots machine `m`: a new boot id, an empty /run with the boot profile running, and no transient units."
  [w m]
  (let [dir (fs/path w "m" m)
        sys (str (fs/read-link (fs/path dir "profiles" "system")))]
    (spit (str (fs/path dir "boot_id")) (str "boot-" m "-" (System/nanoTime) "\n"))
    (fs/delete-tree (fs/path dir "run"))
    (fs/delete-tree (fs/path dir "unit"))
    (fs/create-dirs (fs/path dir "run"))
    (doseq [link ["run/current-system" "run/booted-system"]]
      (fs/create-sym-link (fs/path dir link) sys))))

(defn host-target [name system & {:as more}]
  (merge {:schema 1 :name name :kind "host" :machine name :ssh name :approval "agent"
          :activation "nixos" :program nil :guest nil
          :system {:out system :drv (str system ".drv")}}
         more))

(defn targets!
  "Writes the evaluated `targets` the fake nix returns, at commit `sha` if given."
  [w targets & [sha]]
  (let [dir (fs/path w (str "targets" (when sha (str "-" sha))))]
    (fs/create-dirs dir)
    (spit (str (fs/path dir "names.json")) (json/generate-string (map :name targets)))
    (doseq [t targets] (spit (str (fs/path dir (str (:name t) ".json"))) (json/generate-string t)))))

(defn unit!
  "Leaves an activation unit on machine `m`: `:running`, `:queued`, or `:done` with `status`."
  [w m description state status]
  (let [d (fs/path w "m" m "unit")]
    (fs/create-dirs d)
    (spit (str (fs/path d "desc")) description)
    (spit (str (fs/path d "inv")) "inv-old")
    (spit (str (fs/path d "log")) "activating the configuration...\n")
    (spit (str (fs/path d "state")) (case state :running "activating" :queued "queued" "done"))
    (when status (spit (str (fs/path d "status")) (str status)))))

(def ^:private worlds
  "The worlds created and not yet ended, each with the process groups of the commands started in it."
  (atom {}))

(defn create
  "Creates a fake world and returns its directory. The checkout `repo` has a
  `main` with two commits and a branch `side` with one more, and is a Swamp
  repository: `.swamp.yaml` and the fleet-deploy definitions directory are in every commit, as in
  nixcfg-private."
  []
  (let [w    (str (fs/create-temp-dir {:prefix "deploy-world."}))
        _    (.addShutdownHook (Runtime/getRuntime) (Thread. #(fs/delete-tree w)))
        repo (fs/path w "repo")
        git  (fn [& args] (apply sh! repo "git" "-c" "user.name=t" "-c" "user.email=t@t" args))]
    (doseq [[file body] scripts] (write-script! (fs/path w file) body))
    (write-script! (fs/path w "bin" "swamp")
                   (str "exec bb --config /dev/null --classpath '" classpath "' -m nixcfg.deploy.fake-swamp \"$@\""))
    (fs/create-dirs repo)
    (spit (str (fs/path w "log")) "")
    (git "init" "-q" "-b" "main")
    (spit (str (fs/path repo ".swamp.yaml")) "")
    (fs/create-dirs (fs/path repo "models/@ramblurr/fleet-deploy"))
    (spit (str (fs/path repo "models/@ramblurr/fleet-deploy/OPERATIONS.md")) "")
    (git "add" ".swamp.yaml" "models")
    (git "commit" "-q" "-m" "one")
    (git "commit" "-q" "--allow-empty" "-m" "two")
    (git "checkout" "-q" "-b" "side")
    (git "commit" "-q" "--allow-empty" "-m" "three")
    (git "checkout" "-q" "main")
    (swap! worlds assoc w #{})
    w))

(defn git-rev [w ref] (str/trim (:out (sh! (fs/path w "repo") "git" "rev-parse" ref))))

(defn log-lines [w] (remove str/blank? (str/split-lines (slurp (str (fs/path w "log"))))))

(defn- quoted [s] (str "'" (str/replace (str s) "'" "'\\''") "'"))

(def ^:private inherited
  "The only settings a world takes from this process. Anything else could put a command ahead of the
  world's PATH: a startup file (`BASH_ENV`, `ENV`), a `$SHELL`, an exported Bash function (`BASH_FUNC_*`)."
  #{"TMPDIR" "TZ" "LANG" "LC_ALL" "TERM"})

(defn- child-env
  "Returns the environment of a command started in world `w`: the [[inherited]] settings of this
  process, the world's PATH, home and state, then `env`. `W` marks every process of the world."
  [w env]
  (merge (select-keys (into {} (System/getenv)) inherited)
         {"W"                 w
          "PATH"              (world-path w)
          "SHELL"             "/bin/sh"
          "HOME"              (str w "/home")
          "XDG_CONFIG_HOME"   (str w "/config")
          "XDG_CACHE_HOME"    (str w "/cache")
          "DEPLOY_TEST_GUARD" guard-log
          "XDG_STATE_HOME"    (str w "/state")
          "XDG_RUNTIME_DIR"   (str w "/runtime")
          "T3CODE_THREAD_ID"  ""
          "DEPLOY_BY"         ""}
         env))

(defn start
  "Starts the `deploy` command in the world's checkout, or `dir`, without waiting for it, in a
  process group of its own. With `window-ms`, `settle-ms`, `boot-ms`, `reboot-ms`, `read-ms`,
  `auth-ms`, `persist-ms` or `ping-ms`, runs it from source with that SSH reconnect window, verify
  settle time, boot wait, wait for a machine to come back from a reboot, time it waits for the run
  records status and history read, wait for SSH to authenticate, idle time of a control connection
  or time between the pings that keep one in use. With `prelude`, runs it from source after that
  code. With `tty?`, runs it on a terminal of its own, as a person at a terminal would; `stdin?` keeps
  its input open, as `:in` of what it returns, for typing at that terminal. With `out-file` and
  `err-file`, its output goes to those files as it comes, not to `:out` and `:err` of its result; with
  `tty?`, all it prints goes to `out-file`."
  [w args & {:keys [env window-ms settle-ms boot-ms reboot-ms read-ms auth-ms persist-ms ping-ms prelude tty? dir stdin? out-file err-file]}]
  (let [argv (concat (if (or window-ms settle-ms boot-ms reboot-ms read-ms auth-ms persist-ms ping-ms prelude)
                       ["bb" "--config" "/dev/null" "--classpath" classpath "-e"
                        (str "(require 'nixcfg.deploy.main)"
                             (when window-ms (str "(alter-var-root #'nixcfg.deploy.remote/reconnect-ms (constantly " window-ms "))"))
                             (when auth-ms (str "(some-> (resolve 'nixcfg.deploy.remote/auth-ms) (alter-var-root (constantly " auth-ms ")))"))
                             (when settle-ms (str "(alter-var-root #'nixcfg.deploy.engine/settle-ms (constantly " settle-ms "))"))
                             (when boot-ms (str "(some-> (resolve 'nixcfg.deploy.engine/boot-ms) (alter-var-root (constantly " boot-ms ")))"))
                             (when reboot-ms (str "(alter-var-root #'nixcfg.deploy.engine/reboot-ms (constantly " reboot-ms "))"))
                             (when read-ms
                               (str "(alter-var-root #'nixcfg.deploy.main/status-read-ms (constantly " read-ms "))"
                                    "(alter-var-root #'nixcfg.deploy.main/history-read-ms (constantly " read-ms "))"))
                             (when persist-ms (str "(alter-var-root #'nixcfg.deploy.remote/persist-ms (constantly " persist-ms "))"))
                             (when ping-ms (str "(some-> (resolve 'nixcfg.deploy.remote/ping-ms) (alter-var-root (constantly " ping-ms ")))"))
                             prelude
                             "(apply nixcfg.deploy.main/-main *command-line-args*)")]
                       [(System/getenv "DEPLOY")])
                     args)
        proc (apply p/process (cond-> {:dir (or dir (str (fs/path w "repo")))
                                       :env (child-env w env)
                                       :out :string
                                       :err :string}
                                (not stdin?) (assoc :in "")
                                out-file     (assoc :out :write :out-file (fs/file out-file))
                                err-file     (assoc :err :write :err-file (fs/file err-file)))
                    "setsid"
                    (if tty?
                      ["script" "-qefc" (str "exec " (str/join " " (map quoted argv))) "/dev/null"]
                      argv))]
    (swap! worlds update w (fnil conj #{}) (str (.pid (:proc proc))))
    proc))

(defn- proc-file [pid file]
  (try (String. (java.nio.file.Files/readAllBytes (fs/path "/proc" pid file))) (catch Exception _ nil)))

(defn- live-group
  "Returns the process group of `pid`, or nil when it is gone or a zombie, which runs nothing more."
  [pid]
  (when-let [stat (proc-file pid "stat")]
    (let [[state _ group] (str/split (subs stat (+ 2 (str/last-index-of stat ")"))) #" ")]
      (when-not (= "Z" state) group))))

(defn alive?
  "Returns whether process `pid` can still run: a stopped one can, a zombie cannot."
  [pid]
  (some? (live-group pid)))

(defn swamp-groups
  "Returns the process group, pid, standard input and controlling terminal (`0` for none) of each Swamp
  method run the world's fake Swamp started, as `[definition method pgid pid stdin tty]`, oldest first."
  [w]
  (let [f (fs/path w "swamp-groups")]
    (if (fs/exists? f) (mapv #(str/split % #" ") (str/split-lines (slurp (str f)))) [])))

(defn scopes
  "Returns the command each `systemd-run` of the world ran in a scope, in order."
  [w]
  (let [f (fs/path w "scopes")]
    (if (fs/exists? f) (str/split-lines (slurp (str f))) [])))

(defn needs-touch!
  "Makes SSH to alias `alias` ask at the terminal for a key touch, a line read from `/dev/tty`, unless a
  control connection to it is open. In batch mode it fails at once instead."
  [w alias]
  (spit (str (fs/path w (str "auth-" alias))) ""))

(defn ssh-calls
  "Returns each SSH the world's fake ssh ran, oldest first, as `{:host :batch :master :tty :via :dir}`:
  whether it ran in batch mode, its ControlMaster setting, whether it had a controlling terminal, `new`
  when it authenticated a connection of its own or `master` when it went through a control connection,
  and the directory of its control connections."
  [w]
  (let [f (fs/path w "ssh-calls")]
    (if (fs/exists? f)
      (vec (for [l (str/split-lines (slurp (str f)))
                 :let [[host & kvs] (str/split l #" ")]]
             (into {:host host} (for [kv kvs :let [[k v] (str/split kv #"=" 2)]] [(keyword k) v]))))
      [])))

(defn ssh-argv
  "Returns every SSH the world's fake ssh ran, control commands too, oldest first, as `{:host :op :tty
  :in :askpass :opts}`: its control command or `-`, whether it had a controlling terminal, its input
  (`null`, `pipe`, `tty`), `SSH_ASKPASS_REQUIRE`, and its `-o` options as a set."
  [w]
  (let [f (fs/path w "ssh-argv")]
    (if (fs/exists? f)
      (vec (for [l (str/split-lines (slurp (str f)))
                 :let [[host & kvs] (str/split l #" ")
                       m (into {:host host} (for [kv kvs :let [[k v] (str/split kv #"=" 2)]] [(keyword k) v]))]]
             (update m :opts #(set (remove str/blank? (str/split (str %) #","))))))
      [])))

(defn masters
  "Returns the hosts that have a control connection open in control directory `dir`, as the fake ssh
  keeps them."
  [dir]
  (sort (for [f (fs/glob dir "cm-*")] (subs (str (fs/file-name f)) 3))))

(defn swamp-signals
  "Returns the signals each Swamp process of the world's fake Swamp has had, as `[pid signal]`, oldest
  first."
  [w]
  (let [f (fs/path w "swamp-signals")]
    (if (fs/exists? f) (mapv #(str/split % #" ") (str/split-lines (slurp (str f)))) [])))

(defn- world-pids
  "Returns the live processes of world `w`: those in a process group a command of it started, and any
  other that carries its `W`, as one that made a session of its own does, an activation unit's."
  [w]
  (let [groups (get @worlds w #{})
        marker (str "W=" w)]
    (for [d     (fs/list-dir "/proc")
          :let  [pid (str (fs/file-name d))
                 group (when (re-matches #"\d+" pid) (live-group pid))]
          :when (and group
                     (or (groups group)
                         (some #{marker} (some-> (proc-file pid "environ") (str/split #"\u0000")))))]
      pid)))

(defn live-commands
  "Returns the command line of each live process of world `w`, its arguments joined by spaces."
  [w]
  (keep #(some-> (proc-file % "cmdline") (str/replace "\u0000" " ") str/trim) (world-pids w)))

(defn- gone-within?
  "Returns whether world `w` has had no live process for 200 ms in a row within `ms`, so that one
  started again just after another ended still counts."
  [w ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop [quiet-since nil]
      (let [now   (System/currentTimeMillis)
            quiet (when (empty? (world-pids w)) (or quiet-since now))]
        (cond (and quiet (<= 200 (- now quiet))) true
              (< now deadline)                   (do (Thread/sleep 50) (recur quiet))
              :else                              false)))))

(defn end!
  "Ends world `w`: waits up to 5 s for its processes to end, then stops what is left, its process
  groups and every other process of it, first with TERM, then KILL. Throws when a process of it is
  still alive after that, since a guard log read then may miss a call it makes later. A guard log read
  after this returns has every call a process of the world made."
  [w]
  (let [gone? (or (gone-within? w 5000)
                  (some (fn [signal]
                          (when-let [pids (seq (world-pids w))]
                            (apply p/shell {:continue true :out :string :err :string} "kill" "-s" signal "--"
                                   (concat pids (map #(str "-" %) (get @worlds w))))
                            (gone-within? w 2000)))
                        ["TERM" "KILL"]))
        left  (when-not gone? (world-pids w))]
    (swap! worlds dissoc w)
    (when (seq left)
      (throw (ex-info (str "processes of world " w " outlived its end: " (str/join " " left)) {:pids left})))))

(defn end-all!
  "Ends every world not yet ended. Throws, once all are tried, when a process of one outlived its end."
  []
  (let [errors (doall (keep #(try (end! %) nil (catch clojure.lang.ExceptionInfo e (ex-message e))) (keys @worlds)))]
    (when (seq errors) (throw (ex-info (str/join "\n" errors) {})))))

(defn deploy
  "Runs the `deploy` command in the world's checkout. Returns `{:exit :out :err :lines}`."
  [w args & opts]
  (let [{:keys [exit out err]} @(apply start w args opts)]
    {:exit exit :out out :err err :lines (str/split-lines (str/replace out "\r" ""))}))

(defn records
  "Returns the direct run records the world's deploys saved, oldest first."
  [w]
  (let [dir (fs/path w "state" "nixcfg-deploy" "direct")]
    (if (fs/exists? dir)
      (vec (for [f (sort (map str (fs/glob dir "*.json")))] (json/parse-string (slurp f) true)))
      [])))

(defn definitions!
  "Gives each of `machines` a deploy definition in the fake Swamp."
  [w & machines]
  (doseq [m machines] (fs/create-dirs (fs/path w "swamp" (str "deploy-" m)))))

(defn swamp-file [w m file] (fs/path w "swamp" (str "deploy-" m) file))

(defn swamp-put!
  "Writes `content` as `file` of machine `m`'s definition in the fake Swamp: `inflight.json`,
  `hold.json`, `runs.json`, or `answer`, a disposition its next deploy answers."
  [w m file content]
  (spit (str (swamp-file w m file)) (if (string? content) content (json/generate-string content))))

(defn swamp-get [w m file]
  (let [f (swamp-file w m file)] (when (fs/exists? f) (json/parse-string (slurp (str f)) true))))

(defn swamp-runs
  "Returns the runs the fake Swamp stored for machine `m`, oldest first."
  [w m]
  (vec (swamp-get w m "runs.json")))
