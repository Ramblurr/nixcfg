{ config, lib, ... }:
let
  cfg = config.modules.microvm-guest.hostSecrets;
  optional = config.modules.microvm-guest.optionalHostSecrets;
  hostName = config.networking.hostName;
  share = share: {
    inherit (share) source mountPoint tag;
    proto = "virtiofs";
    readOnly = true;
    cache = "never";
    socket = "${config.modules.microvm-guest.mountBase}/${share.tag}.socket";
  };
  hardened = [
    "ro"
    "nodev"
    "nosuid"
    "noexec"
  ];
  inside = parent: path: path == parent || lib.hasPrefix "${parent}/" path;
in
{
  options.modules.microvm-guest.hostSecrets = {
    enable = lib.mkEnableOption "a read-only host-provided MicroVM secrets share";

    source = lib.mkOption {
      type = lib.types.str;
      default = "/run/microvms/secrets/${hostName}";
      readOnly = true;
      description = "Host runtime directory shared with this MicroVM for volatile secrets.";
    };

    mountPoint = lib.mkOption {
      type = lib.types.str;
      default = "/run/host-secrets";
      description = "Guest path where the host-provided secrets share is mounted.";
    };

    tag = lib.mkOption {
      type = lib.types.str;
      default = "host-secrets";
      description = "VirtioFS tag for the host-provided secrets share.";
    };

    services = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Guest systemd services that consume files from the host secrets share.";
    };
  };

  options.modules.microvm-guest.optionalHostSecrets = {
    enable = lib.mkEnableOption ''
      a second read-only share of the files the host materializes one by one
      from onepassword-systemd-credentials.microvmOptionalSecrets. A missing
      file fails only the services that load it, and the host refreshes a file
      in place while the guest runs
    '';

    source = lib.mkOption {
      type = lib.types.str;
      default = "/run/microvms/optional-secrets/${hostName}";
      readOnly = true;
      description = "Host runtime directory shared with this MicroVM for its optional secrets.";
    };

    mountPoint = lib.mkOption {
      type = lib.types.str;
      default = "/run/optional-host-secrets";
      description = "Guest path where the optional secrets share is mounted.";
    };

    tag = lib.mkOption {
      type = lib.types.str;
      default = "optional-host-secrets";
      description = "VirtioFS tag for the optional secrets share.";
    };
  };

  config = lib.mkMerge [
    (lib.mkIf cfg.enable {
      assertions = [
        {
          assertion = lib.hasPrefix "/" cfg.mountPoint;
          message = "The MicroVM host secrets mount point must be absolute.";
        }
        {
          assertion = lib.hasPrefix "/" cfg.source;
          message = "The MicroVM host secrets source must be absolute.";
        }
        {
          assertion = !lib.hasPrefix builtins.storeDir cfg.source;
          message = "The MicroVM host secrets source must not be in the Nix store.";
        }
        {
          assertion = builtins.match "[A-Za-z0-9_.-]+" cfg.tag != null;
          message = "The MicroVM host secrets virtiofs tag contains invalid characters.";
        }
        {
          assertion = lib.all (service: !(lib.hasSuffix ".service" service)) cfg.services;
          message = "MicroVM host secrets consumer service names must omit the .service suffix.";
        }
      ];

      microvm.shares = [ (share cfg) ];

      fileSystems.${cfg.mountPoint}.options = hardened;

      systemd.services = lib.genAttrs cfg.services (_: {
        unitConfig.RequiresMountsFor = [ cfg.mountPoint ];
      });
    })
    (lib.mkIf optional.enable {
      assertions = [
        {
          assertion = lib.hasPrefix "/" optional.mountPoint;
          message = "The MicroVM optional secrets mount point must be absolute.";
        }
        {
          assertion = builtins.match "[A-Za-z0-9_.-]+" optional.tag != null && optional.tag != cfg.tag;
          message = "The MicroVM optional secrets virtiofs tag must be valid and differ from the host secrets tag.";
        }
        {
          assertion =
            !cfg.enable
            || !(inside cfg.mountPoint optional.mountPoint || inside optional.mountPoint cfg.mountPoint);
          message = "The MicroVM optional and required secrets shares must not be mounted inside each other.";
        }
      ];

      microvm.shares = [ (share optional) ];

      fileSystems.${optional.mountPoint}.options = hardened;
    })
  ];
}
