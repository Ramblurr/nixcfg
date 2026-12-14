{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  diskConfig = import ../hosts/peirce/disk-config.nix { inherit lib pkgs; };
  diskoTestLib =
    (import "${inputs.disko-unstable}/lib" {
      inherit lib;
      makeTest = import (pkgs.path + "/nixos/tests/make-test-python.nix");
      eval-config = import (pkgs.path + "/nixos/lib/eval-config.nix");
      qemu-common = import (pkgs.path + "/nixos/lib/qemu-common.nix");
    }).testLib;
in
diskoTestLib.makeDiskoTest {
  inherit pkgs;
  name = "peirce-mirrored-boot";
  disko-config = diskConfig;
  extraInstallerConfig = {
    networking.hostId = "8ab491d2";
    virtualisation.cores = 4;
    virtualisation.memorySize = 2048;
    virtualisation.emptyDiskImages = lib.mkForce [
      8192
      8192
    ];
  };
  extraSystemConfig = {
    imports = [
      ../hosts/peirce/hardware.nix
      ../modules/boot/zfs.nix
      ../modules/impermanence
      inputs.impermanence.nixosModules.impermanence
      {
        # No external monitoring integration is needed for this boot fixture.
        options.site.gatus = {
          heartbeatToken.available = lib.mkOption {
            type = lib.types.bool;
            default = false;
          };
          heartbeats = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
        };
      }
    ];
    modules.boot.zfs = {
      enable = true;
      usePlymouth = false;
      autoSnapshot.enable = false;
    };
    modules.impermanence = {
      enable = true;
      persistHomes = false;
    };
    environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
    # Exercise a native early bind alongside impermanence's early log/state binds.
    fileSystems."/var/lib/early-bind-proof" = {
      device = "/persist/var/lib/early-bind-proof";
      fsType = "none";
      options = [ "bind" ];
      neededForBoot = true;
    };
    # Observe the actual rollback, without replacing its script or dependencies.
    boot.initrd.systemd.services.rollback.preStart = ''
      echo rollback >> /run/rollback-invocations
    '';
    boot.initrd.systemd.services.zfs-import-rpool.path = lib.mkBefore [
      (pkgs.writeShellScriptBin "seq" ''
        if [ "$*" = "1 60" ]; then
          exec ${pkgs.coreutils}/bin/echo 1
        fi
        exec ${pkgs.coreutils}/bin/seq "$@"
      '')
      pkgs.coreutils
    ];
    networking.hostId = "8ab491d2";
    systemd.settings.Manager.DefaultDeviceTimeoutSec = lib.mkForce 5;
    boot.loader.systemd-boot.enable = lib.mkForce false;
    boot.loader.grub.devices = lib.mkForce [ ];
    boot.zfs.requestEncryptionCredentials = true;
    boot.zfs.forceImportRoot = false;
  };
  postDisko = ''
    installer_machine = machine
    machine.succeed("cmp -n 65 /dev/disk/by-partlabel/peirce-cryptkey-crucial /dev/disk/by-partlabel/peirce-cryptkey-samsung")
    _orig_disks = disks

    def disks(oldmachine, num_disks):
        return _orig_disks(oldmachine, num_disks) + ["-smp", "4"]
  '';
  extraTestScript = ''
    import subprocess

    early_bind_paths = ["/var/log", "/var/lib/nixos", "/var/lib/early-bind-proof"]

    def check_early_binds(machine):
        # /run survives switch-root but not a cold boot. A second invocation
        # during initrd isolation must fail even if the mount table looks valid.
        assert machine.succeed("cat /run/rollback-invocations").splitlines() == ["rollback"]
        for path in early_bind_paths:
            machine.succeed(f"test {path} -ef /persist{path}")

    with subtest("both disks boot through EFI and unlock ZFS unattended"):
        machine.wait_for_unit("multi-user.target")
        machine.succeed("test $(zpool list -H -o health rpool) = ONLINE")
        machine.succeed("test $(zfs get -H -o value keystatus rpool/encrypted) = available")
        machine.succeed("mountpoint /boot/crucial; mountpoint /boot/samsung")
        machine.succeed("test -f /boot/crucial/EFI/BOOT/BOOTX64.EFI; test -f /boot/samsung/EFI/BOOT/BOOTX64.EFI")
        check_early_binds(machine)
        for path in early_bind_paths:
            machine.succeed(f"echo persistent > {path}/early-bind-sentinel; test {path}/early-bind-sentinel -ef /persist{path}/early-bind-sentinel")
        machine.succeed("echo persistent > /persist/boot-proof; touch /root-must-disappear")
        machine.succeed("sync")
        machine.shutdown()

    survivor_machines = []
    for index, survivor in enumerate(["crucial", "samsung"]):
        overlay = installer_machine.state_dir / f"survivor-{survivor}.qcow2"
        subprocess.run([
            "${pkgs.qemu_test}/bin/qemu-img", "create", "-f", "qcow2",
            "-F", "qcow2", "-b", str(installer_machine.state_dir / f"empty{index}.qcow2"),
            str(overlay),
        ], check=True)

        def disks(oldmachine, num_disks, overlay=overlay):
            return ["-drive", f"file={overlay},id=survivor,if=none,format=qcow2",
                    "-device", "virtio-blk-pci,drive=survivor",
                    "-smp", "4"]

        survivor_machine = create_test_machine(oldmachine=installer_machine, name=f"only_{survivor}")
        survivor_machine.start()
        survivor_machines.append((survivor, survivor_machine))

    for survivor, machine in survivor_machines:
        with subtest(f"unattended EFI boot with only {survivor}"):
            machine.wait_for_unit("multi-user.target", timeout=240)
            machine.succeed("test $(zpool list -H -o health rpool) = DEGRADED")
            machine.succeed("test $(zfs get -H -o value keystatus rpool/encrypted) = available")
            machine.succeed(f"mountpoint /boot/{survivor}")
            check_early_binds(machine)
            for path in early_bind_paths:
                machine.succeed(f"grep -qx persistent {path}/early-bind-sentinel; test {path}/early-bind-sentinel -ef /persist{path}/early-bind-sentinel")
            machine.succeed("grep -qx persistent /persist/boot-proof; test ! -e /root-must-disappear")
            machine.succeed("test $(stat -c %a /run/peirce-zfs.key) = 400")
            machine.shutdown()
  '';
}
