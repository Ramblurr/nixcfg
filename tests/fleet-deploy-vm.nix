{ pkgs }:
let
  inherit (pkgs) lib;
  sshKeys = import "${pkgs.path}/nixos/tests/ssh-keys.nix" pkgs;

  system =
    name: body:
    pkgs.runCommand "fake-system-${name}" { } ''
      mkdir -p "$out/bin"
      ln -s /run/booted-system/sw "$out/sw"
      for f in kernel initrd kernel-params; do ln -s "/run/booted-system/$f" "$out/$f"; done
      cat > "$out/bin/switch-to-configuration" <<'EOF'
      #!${pkgs.runtimeShell}
      set -e
      PATH=/run/booted-system/sw/bin
      self=$(dirname "$(dirname "$(readlink -f "$0")")")
      echo "activating $1 ${name}"
      ${body}
      case "$1" in switch|test) ln -sfn "$self" /run/current-system ;; esac
      EOF
      chmod +x "$out/bin/switch-to-configuration"
    '';

  dropSsh = ''
    systemctl stop sshd.service
    pkill -KILL -x sshd-session || true
    sleep 3
    systemctl start sshd.service
  '';

  systems = {
    dropped = system "dropped" dropSsh;
    droppedFails = system "dropped-fails" "${dropSsh}\necho 'activation failed' >&2; exit 42";
    held = system "held" "while [ ! -e /run/release ]; do sleep 0.2; done";
    plain = system "plain" "";
    local = system "local" "echo \"$INVOCATION_ID\" > /run/local-invocation";
    badSetting = system "bad-setting" ''
      mkdir -p /run/systemd/system/victim.service.d
      printf '[Service]\nExecStart=\n' > /run/systemd/system/victim.service.d/broken.conf
      systemctl daemon-reload
    '';
    stops = system "stops" ''
      echo "stopping the following units: victim.service"
      systemctl stop victim.service
    '';
    activationFails = system "activation-fails" ''
      ln -sfn "$self" /run/current-system
      systemd-run --wait --collect --unit=doomed false || exit 4
    '';
    stopsManager = system "stops-manager" "systemctl stop user@1000.service";
    heldManager = system "held-manager" ''
      mkdir -p /run/systemd/system/user@1000.service.d
      printf '[Unit]\nWants=gate.service\nAfter=gate.service\n' > /run/systemd/system/user@1000.service.d/gate.conf
      systemctl daemon-reload
      systemctl stop user@1000.service
      systemctl start --no-block user@1000.service
    '';
    refusesSwitch = system "refuses-switch" ''
      [ "$1" != switch ] || { echo "cannot take the switch lock" >&2; exit 1; }
    '';
    stopsGuestManager = system "stops-guest-manager" "systemctl stop user@1001.service";
    failsGuestUnit = system "fails-guest-unit" "systemctl start guest-doomed.service || true";
    timerFails = system "timer-fails" ''
      systemctl start guest-backup.timer
      until systemctl is-failed -q guest-backup.service; do sleep 0.2; done
    '';
  };

  guestTarget =
    name: system:
    {
      installs ? true,
    }:
    let
      runner = "/root/runners/${name}";
      switch = pkgs.writeShellScriptBin "microvm-switch" ''
        exec ssh -n "$1" ${system}/bin/switch-to-configuration "$2"
      '';
      install = pkgs.writeShellScriptBin "microvm-install-on-host" ''
        ssh "$1" -- bash -e <<'EOF'
        ${lib.optionalString (!installs) "echo 'no room for ${runner}' >&2; exit 1"}
        mkdir -p ${runner}/bin
        echo 'exec qemu -append "init=${system}/init"' > ${runner}/bin/microvm-run
        cd /var/lib/microvms/g
        rm -f old
        mv current old
        ln -sfnT ${runner} current
        ln -sfnT ${system} toplevel
        EOF
      '';
      built = drv: {
        out = "${drv}";
        drv = "${drv}.drv";
      };
    in
    {
      schema = 1;
      name = "g";
      kind = "guest";
      machine = "target";
      ssh = "target";
      approval = "agent";
      activation = "microvm-hot";
      program = null;
      system = built system;
      guest = {
        vsock = "g";
        stateDir = "/var/lib/microvms";
        switch = built switch;
        install = built install;
      };
    };

  guestTargets = {
    activationFails = guestTarget "activation-fails" systems.activationFails { };
    refusesSwitch = guestTarget "refuses-switch" systems.refusesSwitch { };
    installFails = guestTarget "install-fails" systems.activationFails { installs = false; };
    stopsGuestManager = guestTarget "stops-guest-manager" systems.stopsGuestManager { };
    failsGuestUnit = guestTarget "fails-guest-unit" systems.failsGuestUnit { };
    timerFails = guestTarget "timer-fails" systems.timerFails { };
  };

  nixosTarget = nodes: guestTarget "nixos" nodes.g.system.build.toplevel { };

  target = name: system: {
    schema = 1;
    inherit name;
    kind = "host";
    machine = name;
    ssh = name;
    approval = "agent";
    activation = "nixos";
    program = null;
    guest = null;
    system = {
      out = "${system}";
      drv = "${system}.drv";
    };
  };

  fakeNix = pkgs.writeShellScriptBin "nix" ''
    case "$1" in
      eval)
        case "$2" in
          *#deployTargets) cat /root/targets/names.json ;;
          *) cat "/root/targets/''${2##*.}.json" ;;
        esac ;;
      build) for a; do case $a in *^out) echo "''${a%.drv^out}" ;; esac; done ;;
      *) exec /run/current-system/sw/bin/nix "$@" ;;
    esac
  '';

  fakeSwamp = pkgs.writeShellScriptBin "swamp" ''
    exec ${pkgs.babashka}/bin/bb --config /dev/null --classpath ${../pkgs/deploy/test} -m nixcfg.deploy.fake-swamp "$@"
  '';

  sshProbe = pkgs.writeShellScriptBin "ssh" ''
    line="$*"
    printf '%s\n' "''${line//$'\n'/ }" >> /tmp/ssh.log
    exec ${pkgs.openssh}/bin/ssh "$@"
  '';

  extraDependencies =
    builtins.attrValues systems
    ++ lib.concatMap (g: [
      g.guest.switch.out
      g.guest.install.out
    ]) (builtins.attrValues guestTargets);
in
pkgs.testers.runNixOSTest {
  name = "fleet-deploy";
  defaults =
    { config, nodes, ... }:
    lib.mkIf (config.networking.hostName != "g") {
      system.extraDependencies = [
        (nixosTarget nodes).guest.switch.out
        (nixosTarget nodes).guest.install.out
      ];
      environment.etc."nixos-guest-target.json".text = builtins.toJSON (nixosTarget nodes);
    };
  nodes = {
    deployer =
      { nodes, ... }:
      let
        oneshot = nodes.target.specialisation.oneshot.configuration.system.build.toplevel;
      in
      {
        virtualisation.cores = 2;
        environment.systemPackages = [
          pkgs.fleet-deploy
          pkgs.git
          pkgs.jq
        ];
        nix.settings.experimental-features = [ "nix-command" ];
        system.extraDependencies = extraDependencies ++ [ oneshot ];
        environment.etc."oneshot-target.json".text = builtins.toJSON (target "target" oneshot);
        programs.ssh.extraConfig = ''
          Host target
            IdentityFile /root/.ssh/id_ed25519
            StrictHostKeyChecking no
            UserKnownHostsFile /dev/null
        '';
      };
    target = {
      virtualisation.cores = 4;
      services.openssh.enable = true;
      users.users.root.openssh.authorizedKeys.keys = [ sshKeys.snakeOilEd25519PublicKey ];
      nix.settings.experimental-features = [ "nix-command" ];
      system.extraDependencies = extraDependencies;
      programs.ssh.extraConfig = ''
        Host localhost g
          IdentityFile /root/.ssh/id_ed25519
          StrictHostKeyChecking no
          UserKnownHostsFile /dev/null
      '';
      users.users.lingerer = {
        isNormalUser = true;
        uid = 1000;
        linger = true;
      };
      systemd.services.victim = {
        wantedBy = [ "multi-user.target" ];
        serviceConfig.ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
      };
      boot.loader.grub.enable = false;
      systemd.services.retained = {
        wantedBy = [ "multi-user.target" ];
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          ExecStart = "${pkgs.coreutils}/bin/true";
        };
      };
      specialisation.oneshot.configuration.systemd.services.retained.serviceConfig.RemainAfterExit =
        lib.mkForce false;
      systemd.services.gate.serviceConfig = {
        Type = "oneshot";
        ExecStart = "${pkgs.bash}/bin/bash -c 'while [ ! -e /run/gate-open ]; do ${pkgs.coreutils}/bin/sleep 0.2; done'";
      };
      systemd.services."microvm@" = {
        serviceConfig = {
          WorkingDirectory = "/var/lib/microvms/%i";
          ExecStartPre = [
            (pkgs.writeShellScript "set-booted" ''ln -sfn "$(readlink current)" booted'')
            (pkgs.writeShellScript "reboot-guest" ''
              [ -e /run/reboot-guest ] || exit 0
              rm /run/reboot-guest
              ssh() { ${pkgs.openssh}/bin/ssh -n -o ConnectTimeout=2 -o ServerAliveInterval=1 -o ServerAliveCountMax=3 root@g "$@"; }
              old=$(ssh cat /proc/sys/kernel/random/boot_id)
              ssh systemctl --no-block reboot || true
              until new=$(ssh cat /proc/sys/kernel/random/boot_id) && [ "$new" != "$old" ]; do
                ${pkgs.coreutils}/bin/sleep 1
              done
            '')
          ];
          TimeoutStartSec = 300;
          ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
        };
      };
    };
    g = {
      services.openssh.enable = true;
      users.users.root.openssh.authorizedKeys.keys = [ sshKeys.snakeOilEd25519PublicKey ];
      system.extraDependencies = extraDependencies;
      boot.loader.grub.enable = false;
      users.users.guestling = {
        isNormalUser = true;
        uid = 1001;
        linger = true;
      };
      systemd.services.guest-doomed.serviceConfig = {
        Type = "oneshot";
        ExecStart = "${pkgs.coreutils}/bin/false";
      };
      systemd.services.guest-backup.serviceConfig = {
        Type = "oneshot";
        ExecStart = "${pkgs.coreutils}/bin/false";
      };
      systemd.timers.guest-backup.timerConfig.OnActiveSec = "1s";
      systemd.services."worker@".serviceConfig.ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
      systemd.services."worker@hourly" = {
        overrideStrategy = "asDropin";
        wantedBy = [ "multi-user.target" ];
      };
      systemd.services.boot-doomed = {
        wantedBy = [ "multi-user.target" ];
        unitConfig.ConditionPathExists = "/var/lib/doom-boot";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = pkgs.writeShellScript "boot-doomed" "${pkgs.coreutils}/bin/sleep 5; exit 1";
        };
      };
      specialisation.daily.configuration.systemd.services."worker@daily" = {
        overrideStrategy = "asDropin";
        wantedBy = [ "multi-user.target" ];
      };
      virtualisation.cores = 2;
    };
  };

  testScript = ''
    import json
    import re
    import shlex

    targets = json.loads('${builtins.toJSON (lib.mapAttrs (_: target "target") systems)}')
    guest_targets = json.loads('${builtins.toJSON guestTargets}')

    g.start(allow_reboot=True)
    target.start(allow_reboot=True)
    start_all()
    target.wait_for_unit("sshd.service")
    target.wait_for_unit("victim.service")
    deployer.wait_for_unit("multi-user.target")
    for node in [deployer, target]:
        node.succeed("install -D -m 0600 ${sshKeys.snakeOilEd25519PrivateKey} /root/.ssh/id_ed25519")
    target.succeed("nix-env -p /nix/var/nix/profiles/system --set $(readlink -f /run/current-system)")
    deployer.succeed(
        "mkdir -p /root/work /root/targets",
        "cd /root/work && git init -q -b main && touch .swamp.yaml && mkdir -p models/@ramblurr/fleet-deploy && touch models/@ramblurr/fleet-deploy/OPERATIONS.md && git add .swamp.yaml models && git -c user.name=t -c user.email=t@t commit -q -m 'work: one commit'",
    )
    deployer.wait_until_succeeds("ssh target true", timeout=60)
    g.wait_for_unit("sshd.service")

    def use_target(name, body):
        deployer.succeed(f"echo '{json.dumps([name])}' > /root/targets/names.json")
        deployer.succeed(f"cat > /root/targets/{name}.json <<'EOF'\n{json.dumps(body)}\nEOF")

    def deploy(args, background=False):
        command = f"cd /root/work && T3CODE_THREAD_ID=vm PATH=${fakeNix}/bin:${sshProbe}/bin:$PATH deploy {args} --direct --reason 'vm test'"
        if background:
            deployer.succeed(f"({command} > /tmp/background.log 2>&1; echo $? > /tmp/background.exit) > /dev/null 2>&1 < /dev/null &")
            return None
        status, output = deployer.execute(f"{command} 2>&1", timeout=300)
        print(output)
        return status, output

    def records():
        out = deployer.succeed("cat /root/.local/state/nixcfg-deploy/direct/*.json | jq -s -c 'sort_by(.startedAt)'")
        return json.loads(out)

    def assert_no_unit(node):
        node.fail("systemctl is-active nixcfg-activate.service")
        assert "not-found" in node.succeed("systemctl show -p LoadState nixcfg-activate.service")

    def accepted():
        return int(target.succeed("journalctl --no-pager -o cat | grep -c 'Accepted publickey for root' || true").strip())

    asks_nothing = [
        "BatchMode=yes",
        "PubkeyAcceptedAlgorithms=-sk-*",
        "HostbasedAcceptedAlgorithms=-sk-*",
        "KbdInteractiveAuthentication=no",
        "PasswordAuthentication=no",
        "ControlPersist=60s",
    ]

    def ping(call):
        return "ControlMaster=no" in call and "ProxyCommand=false" in call

    def after_the_first(calls):
        opened = [c for c in calls if "ControlMaster=yes" in c]
        assert len(opened) == 1 and "BatchMode=yes" not in opened[0], calls
        later = [c for c in calls if c not in opened]
        assert later and all(all(o in c for o in asks_nothing) and ("ControlMaster=auto" in c or ping(c)) for c in later), calls
        return later

    with subtest("a deploy authenticates once, and every later SSH goes through that connection in batch mode"):
        use_target("target", targets["plain"])
        deployer.succeed("rm -f /tmp/ssh.log")
        before = accepted()
        status, output = deploy("switch target")
        assert status == 0, output
        assert accepted() == before + 1, f"{accepted() - before} connections authenticated"
        later = after_the_first(deployer.succeed("cat /tmp/ssh.log").splitlines())
        assert any("nix-store --serve" in c for c in later), later
        assert any("-O exit" in c for c in later), later
        deployer.fail("ls /dev/shm/nixcfg-deploy.*")
        assert_no_unit(target)

    def reconnects(before):
        assert accepted() == before + 2, f"{accepted() - before} connections authenticated"
        after_the_first(deployer.succeed("cat /tmp/ssh.log").splitlines())
        deployer.fail("ls /dev/shm/nixcfg-deploy.*")

    with subtest("activation survives an SSH drop and succeeds, through a connection opened again in batch mode"):
        use_target("target", targets["dropped"])
        deployer.succeed("rm -f /tmp/ssh.log")
        before = accepted()
        status, output = deploy("switch target")
        assert status == 0, output
        assert "activating switch dropped" in output
        assert records()[-1]["outcome"] == "succeeded"
        reconnects(before)
        assert_no_unit(target)

    with subtest("activation failure after an SSH drop fails the run"):
        target.wait_for_unit("sshd.service")
        use_target("target", targets["droppedFails"])
        deployer.succeed("rm -f /tmp/ssh.log")
        before = accepted()
        status, output = deploy("switch target")
        assert status == 1, output
        assert "activation failed" in output
        record = records()[-1]
        assert (record["outcome"], record["unit"]["result"]) == ("failed", "exit-code"), record
        reconnects(before)
        assert_no_unit(target)

    with subtest("a Ctrl-C at the terminal leaves the connection the deploy opened"):
        use_target("target", targets["held"])
        deployer.succeed(
            "rm -f /tmp/group",
            "setsid --fork sh -c 'echo $$ > /tmp/group; cd /root/work && T3CODE_THREAD_ID=vm"
            " PATH=${fakeNix}/bin:${sshProbe}/bin:$PATH exec deploy test target --direct --reason vm"
            " > /tmp/held-deploy.log 2>&1' < /dev/null",
        )
        deployer.wait_until_succeeds("test -s /tmp/group")
        target.wait_until_succeeds("systemctl show -p ActiveState --value nixcfg-activate.service | grep -qx activating", timeout=120)
        group = deployer.succeed("cat /tmp/group").strip()
        mux = deployer.succeed("pgrep -f 'nixcfg-deploy[.].*mux'").split()
        assert mux, "the connection has its own process"
        for pid in mux:
            assert deployer.succeed(f"ps -o pgid= -p {pid}").strip() != group, "it is not in the command's process group"
        deployer.succeed(f"kill -INT -- -{group}")
        deployer.wait_until_succeeds("grep -q 'activation keeps running on target' /tmp/held-deploy.log", timeout=30)
        target.succeed("touch /run/release")
        deployer.wait_until_succeeds("! pgrep -f 'nixcfg[.]deploy[.]main'", timeout=120)
        output = deployer.succeed("cat /tmp/held-deploy.log")
        assert "result    succeeded" in output, output
        assert records()[-1]["outcome"] == "succeeded", records()[-1]
        deployer.fail("pgrep -f 'nixcfg-deploy[.].*mux'")
        target.succeed("rm /run/release")

    with subtest("a deploy through Swamp outlives the stop of the service that ran it, on the connection it authenticated"):
        use_target("target", targets["held"])
        world = "/root/swamp-world"
        user = "XDG_RUNTIME_DIR=/run/user/0"
        deployer.succeed(f"rm -rf {world} && mkdir -p {world}/swamp/deploy-target", "systemctl start user@0.service")
        before = accepted()
        deployer.succeed(
            f"{user} systemd-run --user --unit=caller -p KillMode=control-group --working-directory=/root/work"
            f" --setenv=W={world} --setenv=HOME=/root --setenv=XDG_STATE_HOME={world}/state --setenv=T3CODE_THREAD_ID=vm"
            " --setenv=PATH=${fakeNix}/bin:${sshProbe}/bin:${fakeSwamp}/bin:/run/current-system/sw/bin"
            " sh -c 'exec deploy switch target > /tmp/caller.log 2>&1'"
        )
        target.wait_until_succeeds("systemctl show -p ActiveState --value nixcfg-activate.service | grep -qx activating", timeout=120)
        swamp = deployer.succeed("cat /proc/$(pgrep -o -f 'nixcfg[.]deploy[.]fake-swamp')/cgroup").strip()
        mux = deployer.succeed("cat /proc/$(pgrep -o -f 'nixcfg-deploy[.].*mux')/cgroup").strip()
        assert re.search(r"/app[.]slice/nixcfg-deploy-target-[0-9a-f-]{36}[.]scope$", swamp), swamp
        assert re.search(r"/app[.]slice/nixcfg-deploy-target-ssh-[0-9a-f-]{36}[.]scope$", mux), mux
        caller = deployer.succeed(f"{user} systemctl --user show -p MainPID --value caller").strip()
        deployer.succeed(f"{user} systemctl --user stop caller", f"! kill -0 {caller}")
        target.succeed("touch /run/release")
        deployer.wait_until_succeeds(f"! {user} systemctl --user list-units --all --plain --no-legend 'nixcfg-deploy-*' | grep -q .", timeout=45)
        runs = json.loads(deployer.succeed(f"cat {world}/swamp/deploy-target/runs.json"))
        assert [(r["action"], r["outcome"]) for r in runs] == [("switch", "succeeded")], (runs, deployer.succeed("cat /tmp/caller.log"))
        assert accepted() == before + 1, f"{accepted() - before} connections authenticated"
        deployer.fail("ls /dev/shm/nixcfg-deploy.*")
        for left in ["lock", "hold.json", "inflight.json"]:
            deployer.fail(f"test -e {world}/swamp/deploy-target/{left}")
        assert_no_unit(target)
        target.succeed("rm /run/release")
        deployer.succeed("systemctl stop user@0.service")

    with subtest("while it runs, deploy uses its connection now and then, only through it; without it, that connects nowhere"):
        use_target("target", targets["held"])
        deployer.succeed("rm -f /tmp/ssh.log /tmp/background.exit")
        before = accepted()
        deploy("test target", background=True)
        target.wait_until_succeeds("systemctl show -p ActiveState --value nixcfg-activate.service | grep -qx activating", timeout=120)
        deployer.wait_until_succeeds("grep -q 'ControlMaster=no' /tmp/ssh.log", timeout=60)
        target.succeed("touch /run/release")
        deployer.wait_until_succeeds("test -e /tmp/background.exit", timeout=120)
        assert deployer.succeed("cat /tmp/background.exit").strip() == "0", deployer.succeed("cat /tmp/background.log")
        deployer.succeed("rm /tmp/background.exit")
        target.succeed("rm /run/release")
        pings = [c for c in after_the_first(deployer.succeed("cat /tmp/ssh.log").splitlines()) if ping(c)]
        assert pings, "it pinged the connection"
        assert accepted() == before + 1, f"{accepted() - before} connections authenticated"
        deployer.fail("ls /dev/shm/nixcfg-deploy.*")
        status, output = deployer.execute(f"timeout 10 ssh {' '.join(shlex.quote(a) for a in pings[0].split(' '))} 2>&1")
        assert status == 255, (status, output)
        assert accepted() == before + 1, "a ping without its connection authenticates nothing"

    with subtest("a second activation is refused while the first runs"):
        target.wait_for_unit("sshd.service")
        use_target("target", targets["held"])
        deploy("test target", background=True)
        target.wait_until_succeeds("systemctl show -p ActiveState --value nixcfg-activate.service | grep -qx activating", timeout=120)
        status, output = deploy("test target")
        assert status == 75, output
        assert "target is busy: deploy test target rev " in output
        target.succeed("touch /run/release")
        deployer.wait_until_succeeds("test -e /tmp/background.exit", timeout=120)
        assert deployer.succeed("cat /tmp/background.exit").strip() == "0", deployer.succeed("cat /tmp/background.log")
        target.succeed("rm /run/release")

    with subtest("an activation whose watcher died is collected"):
        deploy("test target", background=True)
        target.wait_until_succeeds("systemctl show -p ActiveState --value nixcfg-activate.service | grep -qx activating", timeout=120)
        deployer.succeed("pkill -KILL -f 'nixcfg[.]deploy[.]main'")
        target.succeed("touch /run/release")
        target.wait_until_succeeds("systemctl show -p SubState nixcfg-activate.service | grep -q exited", timeout=60)
        killed = records()[-1]
        status, output = deploy("test target")
        assert status == 75 and "deploy --direct collect target" in output, output
        status, output = deploy("collect target")
        assert status == 0, output
        record = next(r for r in records() if r["id"] == killed["id"])
        assert record["outcome"] == "unknown" and record["collected"] is not None, record
        assert_no_unit(target)
        target.succeed("rm /run/release")

    with subtest("a reboot is refused while another run activates, and on a held machine"):
        boot = target.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        use_target("target", targets["held"])
        deployer.succeed("rm -f /tmp/background.exit")
        deploy("test target", background=True)
        target.wait_until_succeeds("systemctl show -p ActiveState --value nixcfg-activate.service | grep -qx activating", timeout=120)
        status, output = deploy("reboot target")
        assert status == 75 and "target is busy: deploy test target rev " in output, output
        target.succeed("touch /run/release")
        deployer.wait_until_succeeds("test -e /tmp/background.exit", timeout=120)
        target.succeed("rm /run/release")
        world = "/root/swamp-world"
        deployer.succeed(
            f"rm -rf {world} && mkdir -p {world}/swamp/deploy-target",
            f"echo '{json.dumps({'hold': {'reason': 'unknown', 'run': 'r0', 'since': '2026-12-03T10:00:00Z', 'note': 'lost target'}})}'"
            f" > {world}/swamp/deploy-target/hold.json",
        )
        status, output = deployer.execute(
            f"cd /root/work && W={world} XDG_STATE_HOME={world}/state T3CODE_THREAD_ID=vm"
            " PATH=${fakeNix}/bin:${sshProbe}/bin:${fakeSwamp}/bin:$PATH deploy reboot target 2>&1"
        )
        assert status == 75 and "held      target" in output and "deploy release target" in output, output
        assert target.succeed("cat /proc/sys/kernel/random/boot_id").strip() == boot, "nothing rebooted"

    with subtest("a host reboot boots the machine again, checks its new boot and records it"):
        target.succeed("nix-env -p /nix/var/nix/profiles/system --set $(readlink -f /run/booted-system)")
        use_target("target", targets["held"])
        boot = target.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        status, output = deploy("reboot target")
        target.connected = False
        target.wait_for_unit("sshd.service")
        assert status == 0, output
        assert "no new failed, stopped or broken units" in output, output
        record = records()[-1]
        assert (record["action"], record["outcome"], record["revision"]) == ("reboot", "succeeded", None), record
        new = target.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        assert new != boot, "the target rebooted"
        assert (record["systems"]["before"]["bootId"], record["systems"]["after"]["bootId"]) == (boot, new), record
        assert_no_unit(target)
        deployer.wait_until_succeeds("ssh target true", timeout=60)

    with subtest("a fenced run cannot start an activation, even after a reboot"):
        def answer(output):
            return json.loads(output.strip().splitlines()[-1])
        engine = ("cd /root && PATH=${fakeNix}/bin:$PATH deploy engine --target-json /root/targets/target.json"
                  " --action test --by vm --revision '{\"sha\":\"abc\"}' --run-id")
        boot = target.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        status, output = deployer.execute("deploy engine-fence --machine target --run-id vm-fenced")
        assert (status, answer(output)["disposition"], answer(output)["bootId"]) == (0, "fenced", boot), output
        assert target.succeed("cat /nix/var/nixcfg-deploy/fence").split() == ["vm-fenced"]
        target.shutdown()
        target.start(allow_reboot=True)
        target.wait_for_unit("sshd.service")
        target.wait_for_unit("victim.service")
        deployer.wait_until_succeeds("ssh target true", timeout=60)
        assert target.succeed("cat /proc/sys/kernel/random/boot_id").strip() != boot, "the target rebooted"
        status, output = deployer.execute(f"{engine} vm-fenced")
        assert (status, answer(output)["disposition"]) == (1, "fenced"), output
        assert_no_unit(target)
        boot = target.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        deployer.succeed(f"({engine} vm-held > /tmp/held.log 2>&1; echo $? > /tmp/held.exit) > /dev/null 2>&1 < /dev/null &")
        target.wait_until_succeeds("systemctl show -p ActiveState --value nixcfg-activate.service | grep -qx activating", timeout=120)
        status, output = deployer.execute("deploy engine-fence --machine target --run-id vm-held")
        assert (status, answer(output)["disposition"]) == (75, "busy"), output
        assert "vm-held" not in target.succeed("cat /nix/var/nixcfg-deploy/fence").split()
        target.succeed("touch /run/release")
        deployer.wait_until_succeeds("test -e /tmp/held.exit", timeout=120)
        held = answer(deployer.succeed("cat /tmp/held.log"))
        assert (held["disposition"], held["record"]["systems"]["before"]["bootId"]) == ("succeeded", boot), held
        assert answer(deployer.succeed("deploy engine-clear --machine target --run-id vm-held"))["disposition"] == "cleared"
        assert_no_unit(target)
        target.succeed("rm /run/release")

    with subtest("local activation runs in the activation unit"):
        use_target("deployer", json.loads('${builtins.toJSON (target "deployer" systems.local)}'))
        status, output = deploy("test deployer")
        assert status == 0, output
        assert "skipped; deployer is this machine" in output
        assert deployer.succeed("cat /run/local-invocation").strip() != ""
        assert_no_unit(deployer)

    with subtest("a unit file turned bad fails the run"):
        use_target("target", targets["badSetting"])
        status, output = deploy("test target")
        assert status == 1, output
        assert "bad unit files: victim.service" in output
        target.succeed("rm -r /run/systemd/system/victim.service.d && systemctl daemon-reload")

    with subtest("a unit the switch stopped fails the run"):
        use_target("target", targets["stops"])
        status, output = deploy("test target")
        assert status == 1, output
        assert "stopped units: victim.service" in output
        target.succeed("systemctl start victim.service")

    with subtest("a lingering user's manager the switch stopped fails the run"):
        target.wait_for_unit("user@1000.service")
        use_target("target", targets["stopsManager"])
        status, output = deploy("test target")
        assert status == 1, output
        assert "stopped units: user@1000.service" in output, output
        assert records()[-1]["checks"]["stoppedUnits"] == ["user@1000.service"], records()[-1]
        target.succeed("systemctl start user@1000.service")

    with subtest("a lingering user's manager whose start waits on a queued job is not a stopped manager"):
        target.wait_for_unit("user@1000.service")
        deployer.succeed("rm -f /tmp/ssh.log")
        use_target("target", targets["heldManager"])
        deploy("test target", background=True)
        target.wait_until_succeeds(
            "test -n \"$(systemctl show -p Job --value user@1000.service)\" && test \"$(systemctl show -p ActiveState --value user@1000.service)\" = inactive",
            timeout=120,
        )
        reads = int(deployer.succeed("grep -c systemd/linger /tmp/ssh.log").strip())
        deployer.wait_until_succeeds(
            f"! pgrep -f 'nixcfg[.]deploy[.]main' || [ $(grep -c systemd/linger /tmp/ssh.log) -ge {reads + 2} ]", timeout=120)
        target.succeed("touch /run/gate-open")
        deployer.wait_until_succeeds("! pgrep -f 'nixcfg[.]deploy[.]main'", timeout=180)
        output = deployer.succeed("cat /tmp/background.log")
        print(output)
        assert "result    succeeded" in output, output
        assert "no new failed, stopped or broken units" in output, output
        assert records()[-1]["checks"]["stoppedUnits"] == [], records()[-1]
        target.succeed(
            "systemctl is-active user@1000.service",
            "rm -r /run/systemd/system/user@1000.service.d /run/gate-open",
            "systemctl daemon-reload",
        )

    with subtest("a guest rollback restarts onto the pinned runner, a repeat does nothing, and another guest's answer counts for nothing"):
        running = target.succeed("readlink -e /run/current-system").strip()
        target.succeed(
            "mkdir -p /var/lib/microvms/g /root/runner-a/bin /root/runner-b/bin",
            f"echo 'exec qemu -m 512 -append \"init={running}/init\"' > /root/runner-a/bin/microvm-run",
            f"echo 'exec qemu -m 1024 -append \"init={running}/init\"' > /root/runner-b/bin/microvm-run",
            "cd /var/lib/microvms/g && ln -s /root/runner-b current && ln -s /root/runner-a old"
            f" && ln -s {running} toplevel",
            "systemctl start microvm@g.service",
            "hostname g",
        )
        use_target("g", {
            "schema": 1, "name": "g", "kind": "guest", "machine": "target", "ssh": "target",
            "approval": "agent", "activation": "microvm-hot", "program": None,
            "system": {"out": running, "drv": running + ".drv"},
            "guest": {"vsock": "localhost", "stateDir": "/var/lib/microvms",
                      "switch": {"out": "/x", "drv": "/x.drv"}, "install": {"out": "/y", "drv": "/y.drv"}},
        })
        before = target.succeed("systemctl show -p InvocationID --value microvm@g.service")
        status, output = deploy("rollback g")
        assert status == 0, output
        assert "from      /root/runner-b" in output and "to        /root/runner-a" in output, output
        assert target.succeed("readlink /var/lib/microvms/g/current").strip() == "/root/runner-a"
        invocation = target.succeed("systemctl show -p InvocationID --value microvm@g.service")
        assert invocation != before, "the guest runs runner-a only after a restart"
        assert target.succeed("readlink /var/lib/microvms/g/booted").strip() == "/root/runner-a"
        status, output = deploy("rollback g")
        assert status == 0, output
        assert "to        /root/runner-a (already current)" in output, output
        assert target.succeed("readlink /var/lib/microvms/g/current").strip() == "/root/runner-a"
        assert target.succeed("systemctl show -p InvocationID --value microvm@g.service") == invocation
        target.succeed("hostname target")
        status, output = deploy("rollback g")
        assert status == 1 and "localhost answers as target, not as g" in output, output
        assert target.succeed("systemctl show -p InvocationID --value microvm@g.service") != invocation, \
            "a guest address that answers as another guest says nothing about g, so g restarts"

    with subtest("a guest switch whose activation fails still installs the runner of the system it activated"):
        activated = guest_targets["activationFails"]["system"]["out"]
        target.wait_until_succeeds("ssh g true", timeout=60)
        use_target("g", guest_targets["activationFails"])
        status, output = deploy("switch g")
        assert status == 1, output
        assert "activating switch activation-fails" in output, output
        record = records()[-1]
        assert (record["outcome"], record["unit"]["exitStatus"]) == ("failed", 4), record
        assert target.succeed("readlink /var/lib/microvms/g/current").strip() == "/root/runners/activation-fails"
        assert record["systems"]["after"]["runner"]["current"] == "/root/runners/activation-fails", record
        assert record["systems"]["after"]["current"] == activated, record
        assert_no_unit(target)

    with subtest("a guest switch that fails while the guest already runs its system leaves the runner alone"):
        refused = guest_targets["refusesSwitch"]["system"]["out"]
        use_target("g", guest_targets["refusesSwitch"])
        status, output = deploy("test g")
        assert status == 0, output
        assert g.succeed("readlink -e /run/current-system").strip() == refused
        status, output = deploy("switch g")
        assert status == 1, output
        assert "cannot take the switch lock" in output, output
        record = records()[-1]
        assert (record["outcome"], record["unit"]["exitStatus"]) == ("failed", 1), record
        assert target.succeed("readlink /var/lib/microvms/g/current").strip() == "/root/runners/activation-fails"
        assert_no_unit(target)

    with subtest("a guest switch whose activation and then runner install fail records the activation's exit"):
        use_target("g", guest_targets["installFails"])
        status, output = deploy("switch g")
        assert status == 1, output
        assert "installing the runner failed: exit 1" in output, output
        record = records()[-1]
        assert (record["outcome"], record["unit"]["exitStatus"]) == ("failed", 4), record
        assert record["error"].endswith("exit 4); installing the runner failed: exit 1"), record
        assert target.succeed("readlink /var/lib/microvms/g/current").strip() == "/root/runners/activation-fails"
        assert_no_unit(target)

    with subtest("a guest switch that stops a lingering user's manager in the guest fails the run"):
        g.wait_for_unit("user@1001.service")
        target.wait_for_unit("user@1000.service")
        use_target("g", guest_targets["stopsGuestManager"])
        status, output = deploy("switch g")
        assert status == 1, output
        assert "stopped units: g/user@1001.service" in output, output
        assert records()[-1]["checks"]["stoppedUnits"] == ["g/user@1001.service"], records()[-1]
        target.succeed("systemctl is-active user@1000.service")
        g.succeed("systemctl start user@1001.service")

    with subtest("a unit that fails in the guest during a guest switch fails the run, named in the guest"):
        use_target("g", guest_targets["failsGuestUnit"])
        status, output = deploy("switch g")
        assert status == 1, output
        assert "new failed units: g/guest-doomed.service" in output, output
        checks = records()[-1]["checks"]
        assert checks["newFailedUnits"] == ["g/guest-doomed.service"], checks
        assert all(u.startswith("g/") for k in ["stoppedUnits", "badLoadStates"] for u in checks[k]), checks
        assert checks["incomplete"] == [], checks
        assert g.succeed("systemctl show -p ActiveState --value guest-doomed.service").strip() == "failed"
        target.fail("systemctl cat guest-doomed.service")
        assert target.succeed("readlink /var/lib/microvms/g/current").strip() == "/root/runners/fails-guest-unit"
        g.succeed("systemctl reset-failed guest-doomed.service")

    with subtest("a guest switch that removes a template instance and keeps the template succeeds"):
        g.succeed(
            "ln -sfn $(readlink -f /run/booted-system) /run/current-system",
            "/run/booted-system/specialisation/daily/bin/switch-to-configuration test",
        )
        g.succeed("systemctl is-active worker@daily.service worker@hourly.service")
        use_target("g", json.loads(deployer.succeed("cat /etc/nixos-guest-target.json")))
        status, output = deploy("switch g")
        assert status == 0, output
        assert "stopping the following units: worker@daily.service" in output, output
        assert "no new failed, stopped or broken units" in output, output
        assert records()[-1]["checks"]["stoppedUnits"] == [], records()[-1]
        assert g.succeed("systemctl show -p LoadState,ActiveState worker@daily.service").split() == ["LoadState=loaded", "ActiveState=inactive"], "the template still loads the removed instance"
        g.succeed("systemctl is-active worker@hourly.service")

    with subtest("a guest boot judges none of the old boot's units"):
        use_target("g", guest_targets["timerFails"])
        status, output = deploy("boot g")
        assert status == 0, output
        assert "guest units not checked: boot starts nothing in g" in output, output
        checks = records()[-1]["checks"]
        assert not any(u.startswith("g/") for k in ["newFailedUnits", "stoppedUnits", "badLoadStates"] for u in checks[k]), checks
        assert checks["incomplete"] == [], checks
        assert g.succeed("systemctl show -p ActiveState --value guest-backup.service").strip() == "failed"
        assert target.succeed("readlink /var/lib/microvms/g/current").strip() == "/root/runners/timer-fails"
        g.succeed("systemctl stop guest-backup.timer", "systemctl reset-failed guest-backup.service")

    with subtest("a guest restart judges the new boot once it has finished starting, not once the guest answers"):
        system = g.succeed("readlink -f /run/booted-system").strip()
        boot = g.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        for runner in ["reboot-a", "reboot-b"]:
            target.succeed(
                f"mkdir -p /root/runners/{runner}/bin",
                f"echo 'exec qemu -append \"init={system}/init\"' > /root/runners/{runner}/bin/microvm-run",
            )
        target.succeed(
            "cd /var/lib/microvms/g && rm -f rollback-pin && ln -sfnT /root/runners/reboot-b current && ln -sfnT /root/runners/reboot-a old",
            "touch /run/reboot-guest",
        )
        g.succeed("touch /var/lib/doom-boot")
        use_target("g", guest_targets["timerFails"])
        status, output = deploy("rollback g")
        g.connected = False
        g.wait_for_unit("multi-user.target")
        assert g.succeed("cat /proc/sys/kernel/random/boot_id").strip() != boot, "the rollback restarted the guest"
        assert status == 1, output
        assert "error     new failed units: g/boot-doomed.service" in output, output
        checks = records()[-1]["checks"]
        assert (checks["newFailedUnits"], checks["incomplete"]) == (["g/boot-doomed.service"], []), checks
        g.succeed("rm /var/lib/doom-boot", "systemctl reset-failed boot-doomed.service")

    with subtest("a guest reboot restarts its MicroVM and records the guest's new boot"):
        boot = g.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        invocation = target.succeed("systemctl show -p InvocationID --value microvm@g.service")
        target.succeed("touch /run/reboot-guest")
        use_target("g", guest_targets["timerFails"])
        status, output = deploy("reboot g")
        g.connected = False
        g.wait_for_unit("multi-user.target")
        assert status == 0, output
        new = g.succeed("cat /proc/sys/kernel/random/boot_id").strip()
        assert new != boot, "the guest rebooted"
        assert target.succeed("systemctl show -p InvocationID --value microvm@g.service") != invocation
        record = records()[-1]
        assert (record["action"], record["kind"], record["outcome"], record["revision"]) == ("reboot", "guest", "succeeded", None), record
        assert (record["systems"]["before"]["guestBootId"], record["systems"]["after"]["guestBootId"]) == (boot, new), record
        assert record["checks"]["newFailedUnits"] == [], record
        assert_no_unit(target)

    with subtest("a host switch that turns a retained oneshot into one that runs and exits succeeds"):
        target.succeed("ln -sfn $(readlink -f /run/booted-system) /run/current-system")
        assert target.succeed("systemctl show -p ActiveState,SubState retained.service").split() == ["ActiveState=active", "SubState=exited"]
        use_target("target", json.loads(deployer.succeed("cat /etc/oneshot-target.json")))
        status, output = deploy("switch target")
        assert status == 0, output
        assert "retained.service" in output, output
        assert "no new failed, stopped or broken units" in output, output
        assert records()[-1]["checks"]["stoppedUnits"] == [], records()[-1]
        shown = dict(p.split("=", 1) for p in target.succeed(
            "systemctl show -p ActiveState,Type,Result,ExecMainExitTimestampMonotonic,ActiveExitTimestampMonotonic retained.service"
        ).split())
        assert (shown["ActiveState"], shown["Type"], shown["Result"]) == ("inactive", "oneshot", "success"), shown
        assert int(shown["ExecMainExitTimestampMonotonic"]) > int(shown["ActiveExitTimestampMonotonic"]), shown
  '';
}
