{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  sshKeys = import "${pkgs.path}/nixos/tests/ssh-keys.nix" pkgs;
  mkGuest =
    release:
    inputs.self.lib.nixcfg.mkGuest "zvol-guest" {
      hostPath = ./fixtures/zvol-guest;
      extraModules = [
        {
          modules.microvm-guest.mounts = [ "srv" ];
          microvm.vcpu = lib.mkForce 2;
          environment.etc."moot-release".text = release;
        }
      ];
    };
  v1 = mkGuest "v1";
  v2 = mkGuest "v2";
  installer = import ./lib/prebuilt-installer.nix pkgs;
  selfDeployed = {
    microvm.vms = lib.mkForce { };
    modules.microvm-host.selfDeployedGuests = [ "zvol-guest" ];
  };
  packageBump = {
    systemd.services."microvm-zfs-datasets@".path = [ pkgs.hello ];
  };
  deployTargetJson = builtins.toJSON {
    schema = 1;
    name = "zvol-guest";
    kind = "guest";
    machine = "host";
    ssh = "localhost";
    approval = "agent";
    activation = "microvm-hot";
    program = null;
    system = {
      out = "${v2.config.system.build.toplevel}";
      drv = builtins.unsafeDiscardStringContext v2.config.system.build.toplevel.drvPath;
    };
    guest = {
      vsock = "vsock-mux/${state}/notify.vsock";
      stateDir = "/var/lib/microvms";
      switch = {
        out = "${v2.config.microvm.deploy.sshSwitch}";
        drv = builtins.unsafeDiscardStringContext v2.config.microvm.deploy.sshSwitch.drvPath;
      };
      install = {
        out = "${installer v2}";
        drv = builtins.unsafeDiscardStringContext (installer v2).drvPath;
      };
    };
  };
  closureInputs = lib.attrNames (
    lib.filterAttrs (_: context: context.allOutputs or false) (builtins.getContext deployTargetJson)
  );
  deployTarget =
    assert lib.assertMsg (closureInputs == [ ])
      "zvol-guest.json must not pull in build-time dependencies via drvPath: ${lib.concatStringsSep ", " closureInputs}";
    pkgs.writeText "zvol-guest.json" deployTargetJson;
  state = "/var/lib/microvms/zvol-guest";
in
pkgs.testers.runNixOSTest {
  name = "microvm-self-deployed";
  node.specialArgs = {
    inherit inputs;
    nodes.zvol-guest = v1;
  };

  nodes.host = {
    environment.systemPackages = [ pkgs.fleet-deploy ];
    imports = [
      inputs.microvm.nixosModules.host
      inputs.impermanence.nixosModules.impermanence
      ../modules/motd.nix
      ../modules/microvm-host
    ];
    environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
    modules.microvm-host = {
      enable = true;
      baseZfsDataset = "tank/microvms";
    };
    microvm.vms.zvol-guest = {
      evaluatedConfig = v1;
      autostart = false;
      restartIfChanged = true;
    };
    specialisation = {
      declared-bump.configuration = packageBump;
      self-deployed.configuration = selfDeployed;
      host-changed.configuration = {
        imports = [
          selfDeployed
          packageBump
        ];
        environment.etc."host-release".text = "changed";
        systemd.services."microvm@zvol-guest".environment.HOST_RELEASE = "changed";
        systemd.services."microvm-virtiofsd@zvol-guest".environment.HOST_RELEASE = "changed";
      };
    };
    boot.supportedFilesystems = [ "zfs" ];
    networking.hostId = "8425e349";
    networking.useNetworkd = true;
    nix.settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      min-free = lib.mkForce 0;
    };
    services.openssh.enable = true;
    users.users.root.openssh.authorizedKeys.keys = [ sshKeys.snakeOilEd25519PublicKey ];
    virtualisation = {
      cores = 4;
      memorySize = 3072;
      emptyDiskImages = [ 4096 ];
      qemu.options = [
        "-cpu"
        "host"
      ];
      additionalPaths = [
        (installer v2)
        v2.config.microvm.deploy.sshSwitch
      ];
    };
    environment.etc."microvm-test-key" = {
      source = sshKeys.snakeOilEd25519PrivateKey;
      mode = "0600";
    };
    programs.ssh.extraConfig = ''
      Host localhost vsock-mux/*
        User root
        IdentityFile /etc/microvm-test-key
        BatchMode yes
        StrictHostKeyChecking no
        UserKnownHostsFile /dev/null
      Host vsock-mux/*
        ControlMaster auto
        ControlPath /run/ssh-mux-%C
        ControlPersist 120
    '';
  };

  testScript = ''
    import json
    import shlex

    state = "${state}"
    target = f"root@vsock-mux/{state}/notify.vsock"
    v1_runner = "${v1.config.microvm.declaredRunner}"
    v2_runner = "${v2.config.microvm.declaredRunner}"
    v1_top = "${v1.config.system.build.toplevel}"
    v2_top = "${v2.config.system.build.toplevel}"
    v2_unrooted = ["${installer v2}", "${v2.config.microvm.deploy.sshSwitch}"]
    units = ["microvm@zvol-guest.service", "microvm-virtiofsd@zvol-guest.service"]
    datasets = "microvm-zfs-datasets@zvol-guest.service"


    def guest(cmd):
        return host.succeed(f"ssh -n {target} {shlex.quote(cmd)}").strip()


    def boot_guest():
        host.wait_for_unit("microvm@zvol-guest.service")
        host.wait_until_succeeds(f"ssh -n {target} true", timeout=300)
        guest("systemctl is-system-running --wait || true")


    def running():
        """Main PIDs of the guest's host units and the guest's boot id."""
        pids = [host.succeed(f"systemctl show -P MainPID {u}").strip() for u in units]
        assert "0" not in pids, pids
        return pids, guest("cat /proc/sys/kernel/random/boot_id")


    def runners():
        return tuple(host.succeed(f"readlink {state}/{link} || true").strip() for link in ["current", "old", "booted"])


    def switch_host(specialisation):
        host.succeed(f"/run/booted-system/specialisation/{specialisation}/bin/switch-to-configuration test")


    def started(unit):
        return host.succeed(f"systemctl show -P ActiveEnterTimestampMonotonic {unit}").strip()


    def guest_tmpfiles():
        return set(host.succeed("systemd-tmpfiles --cat-config | grep -F zvol-guest").splitlines())


    def deploy_rollback(run_id):
        """Rolls the guest back with the fleet-deploy engine, as the Swamp deploy method runs it for
        deploy rollback zvol-guest. Returns its exit status and final answer."""
        status, out = host.execute(
            f"cd / && deploy engine --target-json ${deployTarget} --action rollback --by vm-test"
            f" --revision {shlex.quote(json.dumps({'sha': '0' * 40}))} --run-id {run_id} 2>&1",
            timeout=600,
        )
        print(out)
        return status, json.loads(out.strip().splitlines()[-1])


    host.start()
    host.wait_for_unit("multi-user.target")
    host.succeed("zpool create -O mountpoint=none tank /dev/vdb")
    host.succeed("systemctl start microvm@zvol-guest.service")
    boot_guest()
    before = running()
    assert runners() == (v1_runner, "", v1_runner), runners()

    with subtest("the declared guest carries its system as a restart trigger"):
        unit = host.succeed("systemctl cat microvm@zvol-guest.service")
        assert "X-Restart-Triggers=" in unit, unit
        declared_type = host.succeed("systemctl show -P Type microvm@zvol-guest.service").strip()
        declared_tmpfiles = guest_tmpfiles()
        datasets_started = started(datasets)

    with subtest("a package bump in a declared guest's helper units restarts nothing"):
        switch_host("declared-bump")
        host.succeed(f"systemctl cat {datasets} | grep -q hello")
        assert started(datasets) == datasets_started
        assert running() == before, (running(), before)

    with subtest("switching the host to a self-deployed guest restarts nothing"):
        switch_host("self-deployed")
        assert running() == before, (running(), before)
        unit = host.succeed("systemctl cat microvm@zvol-guest.service")
        assert "X-Restart-Triggers=" not in unit, unit
        host.fail("systemctl cat install-microvm-zvol-guest.service")
        assert runners() == (v1_runner, "", v1_runner), runners()
        for root in ["zvol-guest", "booted-zvol-guest", "old-zvol-guest"]:
            host.succeed(f"test -L /nix/var/nix/gcroots/microvm/{root}")
        host.succeed("systemctl show -P Wants microvms.target | grep -qw microvm@zvol-guest.service")
        assert host.succeed("systemctl show -P Type microvm@zvol-guest.service").strip() == declared_type
        assert declared_tmpfiles <= guest_tmpfiles(), declared_tmpfiles - guest_tmpfiles()

    with subtest("a host change, including the guest's own host units and a package bump, restarts nothing"):
        switch_host("host-changed")
        host.succeed("grep -qx changed /etc/host-release")
        host.succeed("systemctl cat microvm@zvol-guest.service | grep -q HOST_RELEASE=changed")
        host.succeed(f"systemctl cat {datasets} | grep -q hello")
        assert started(datasets) == datasets_started
        assert running() == before, (running(), before)
        assert guest("cat /etc/moot-release") == "v1"

    with subtest("rollback refuses a guest with no old runner and changes nothing"):
        status, answer = deploy_rollback("vm-no-old")
        assert status == 1, answer
        record = answer["record"]
        assert (answer["disposition"], record["outcome"]) == ("failed", "failed-before-activation"), answer
        assert record["error"] == "zvol-guest has no old runner to roll back to", record
        assert runners() == (v1_runner, "", v1_runner), runners()
        assert running() == before, (running(), before)
        assert "not-found" in host.succeed("systemctl show -p LoadState nixcfg-activate.service")

    with subtest("installing a new runner and switching updates the guest in place"):
        host.succeed("timeout 600 ${installer v2}/bin/microvm-install-on-host root@localhost")
        assert runners() == (v2_runner, v1_runner, v1_runner), runners()
        assert host.succeed(f"readlink {state}/toplevel").strip() == v2_top
        host.succeed(f"timeout 600 ${v2.config.microvm.deploy.sshSwitch}/bin/microvm-switch {target} switch")
        assert guest("cat /etc/moot-release") == "v2"
        assert guest("readlink -f /run/current-system") == v2_top
        assert running() == before, (running(), before)

    with subtest("rollback restarts the guest onto its previous runner"):
        assert guest("getent passwd root").endswith("/zsh"), "the guest reads run under sh, not root's zsh"
        assert guest("ls -A /var/lib/systemd/linger") == "", "no user lingers, so a linger glob matches nothing"
        status, answer = deploy_rollback("vm-rollback")
        assert status == 0, answer
        record = answer["record"]
        assert (answer["disposition"], record["outcome"]) == ("succeeded", "succeeded"), answer
        assert record["systems"]["after"]["runner"] == {"current": v1_runner, "old": v2_runner}, record
        assert record["checks"]["incomplete"] == [], record["checks"]
        clear = json.loads(host.succeed("deploy engine-clear --machine host --ssh localhost --run-id vm-rollback").strip().splitlines()[-1])
        assert clear["disposition"] == "cleared", clear
        boot_guest()
        after = running()
        assert after[1] != before[1], "the guest did not restart"
        assert runners() == (v1_runner, v2_runner, v1_runner), runners()
        assert host.succeed(f"readlink {state}/toplevel").strip() == v1_top
        assert guest("readlink -f /run/booted-system") == v1_top
        assert guest("cat /etc/moot-release") == "v1"

    with subtest("after a boot's tmpfiles pass, garbage collection keeps the current, old and booted runners"):
        host.succeed("systemd-tmpfiles --create")
        host.succeed("nix-store --gc")
        for path in v2_unrooted:
            host.fail(f"test -e {path}")
        for link in ["current", "old", "booted"]:
            host.succeed(f"readlink -e {state}/{link}")
        assert guest("cat /etc/moot-release") == "v1"

    with subtest("a host with no installed runner boots cleanly and starts the guest once it has one"):
        host.succeed("systemctl stop microvm@zvol-guest.service microvm-set-booted@zvol-guest.service")
        host.succeed(f"rm -f {state}/current {state}/old {state}/booted")
        host.succeed("systemctl reset-failed")
        host.succeed("systemctl restart microvms.target")
        for unit in ["microvm@zvol-guest.service", "microvm-set-booted@zvol-guest.service"]:
            assert host.succeed(f"systemctl show -P ConditionResult {unit}").strip() == "no", unit
            host.fail(f"systemctl is-active {unit}")
        host.fail("systemctl --failed --no-legend | grep zvol-guest")
        host.succeed(f"ln -sfnT {v2_runner} {state}/current")
        host.succeed("systemctl start microvm@zvol-guest.service")
        boot_guest()
        assert runners() == (v2_runner, "", v2_runner), runners()
        assert guest("readlink -f /run/booted-system") == v2_top
  '';
}
