{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  mkEvaluated =
    datasetConfig:
    inputs.nixpkgs.lib.nixosSystem {
      system = pkgs.stdenv.hostPlatform.system;
      modules = [
        ../modules/zfs-attrs.nix
        {
          nixpkgs.pkgs = pkgs;
          system.stateVersion = "26.05";
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          modules.zfs.datasets = datasetConfig;
        }
      ];
    };
  validConfig = {
    enable = true;
    properties = {
      "tank/services/alpha".mountpoint = "/srv/alpha";
      "tank/services/shared".mountpoint = "/srv/shared";
    };
    services = {
      "tank/services/alpha" = [
        "alpha"
        "shared"
      ];
      "tank/services/shared" = [ "shared" ];
    };
  };
  evaluated = mkEvaluated validConfig;
  failedAssertions =
    cfg: map (entry: entry.message) (lib.filter (entry: !entry.assertion) cfg.assertions);
  rejectedFor = datasetConfig: failedAssertions (mkEvaluated datasetConfig).config;
  invalidServiceMessage = "ZFS dataset service names must omit .service and cannot name dataset readiness services.";
  invalidDataset = rejectedFor (
    validConfig
    // {
      services."tank/services/missing" = [ "broken" ];
    }
  );
  invalidMountpoint = rejectedFor (
    lib.recursiveUpdate validConfig {
      properties."tank/services/alpha".mountpoint = "legacy";
    }
  );
  invalidService = rejectedFor (
    validConfig
    // {
      services."tank/services/alpha" = [ "broken.service" ];
    }
  );
  reservedService = rejectedFor (
    validConfig
    // {
      services."tank/services/alpha" = [ "zfs-datasets-reactivation" ];
    }
  );
  service = evaluated.config.systemd.services.zfs-datasets;
  reactivation = evaluated.config.systemd.services.zfs-datasets-reactivation;
  alpha = evaluated.config.systemd.services.alpha;
  shared = evaluated.config.systemd.services.shared;
in
assert failedAssertions evaluated.config == [ ];
assert
  invalidDataset == [
    "ZFS dataset services reference undeclared datasets: tank/services/missing"
  ];
assert
  invalidMountpoint == [
    "ZFS dataset services require absolute native mountpoints: tank/services/alpha"
  ];
assert invalidService == [ invalidServiceMessage ];
assert reservedService == [ invalidServiceMessage ];
assert builtins.elem "zfs-mount.service" service.wants;
assert !(builtins.elem "zfs-mount.service" service.requires);
assert builtins.elem "zfs-mount.service" service.after;
assert service.serviceConfig.Type == "oneshot";
assert service.serviceConfig.RemainAfterExit;
assert !service.restartIfChanged;
assert reactivation.script == service.script;
assert builtins.elem pkgs.zfs reactivation.path;
assert reactivation.serviceConfig.Type == "oneshot";
assert !(reactivation.serviceConfig.RemainAfterExit or false);
assert builtins.elem "systemd-tmpfiles-resetup.service" reactivation.requiredBy;
assert builtins.elem "systemd-tmpfiles-resetup.service" reactivation.before;
assert builtins.elem "zfs-datasets.service" reactivation.requires;
assert builtins.elem "zfs-datasets.service" reactivation.after;
assert builtins.elem "zfs-datasets.service" alpha.requires;
assert builtins.elem "zfs-datasets.service" alpha.after;
assert builtins.elem "zfs-mount.service" alpha.bindsTo;
assert alpha.unitConfig.AssertPathIsMountPoint == [ "/srv/alpha" ];
assert alpha.unitConfig.RequiresMountsFor == [ "/srv/alpha" ];
assert
  shared.unitConfig.AssertPathIsMountPoint == [
    "/srv/alpha"
    "/srv/shared"
  ];
assert
  shared.unitConfig.RequiresMountsFor == [
    "/srv/alpha"
    "/srv/shared"
  ];
pkgs.runCommand "zfs-datasets-evaluation" { } "touch $out"
