{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.pocket-id;
  dataDir = "/var/lib/pocket-id";

  mkContainer = name: instance: {
    fleet.purpose = "Pocket ID OIDC provider for ${name}";
    autoStart = true;
    privateNetwork = false;
    bindMounts = {
      ${dataDir} = {
        inherit (instance) hostPath;
        isReadOnly = false;
      };
      "/run/secrets/pocket-id-encryption-key" = {
        hostPath = config.sops.secrets.${instance.sopsKey}.path;
        isReadOnly = true;
      };
    };
    config = _: {
      nixpkgs.pkgs = pkgs;
      system.stateVersion = config.system.stateVersion;
      networking.firewall.enable = false;
      users.users.pocket-id = {
        isSystemUser = true;
        uid = 988;
        group = "pocket-id";
        createHome = false;
      };
      users.groups.pocket-id.gid = 987;
      services.pocket-id = {
        enable = true;
        credentials.ENCRYPTION_KEY = "/run/secrets/pocket-id-encryption-key";
        settings = {
          APP_URL = "https://${instance.publicDomain}";
          TRUST_PROXY = true;
          HOST = "127.0.0.1";
          PORT = instance.port;
          CLUSTER_PORT = instance.clusterPort;
        };
      };
    };
  };
in
{
  options.modules.services.pocket-id.instances = lib.mkOption {
    type = lib.types.attrsOf (
      lib.types.submodule {
        options = {
          containerName = lib.mkOption {
            type = lib.types.str;
            description = "NixOS container name.";
          };
          publicDomain = lib.mkOption {
            type = lib.types.str;
            description = "Public Pocket ID domain.";
          };
          port = lib.mkOption {
            type = lib.types.port;
            description = "Loopback port shared with the host.";
          };
          clusterPort = lib.mkOption {
            type = lib.types.port;
            description = "Loopback UDP port of the Pocket ID cluster WebTransport server.";
          };
          dataset = lib.mkOption {
            type = lib.types.str;
            description = "ZFS dataset storing Pocket ID data.";
          };
          hostPath = lib.mkOption {
            type = lib.types.str;
            description = "Host dataset mountpoint.";
          };
          sopsKey = lib.mkOption {
            type = lib.types.str;
            description = "SOPS encryption-key name.";
          };
        };
      }
    );
    default = { };
    description = "Declarative Pocket ID instances.";
  };

  config = lib.mkIf (cfg.instances != { }) {
    assertions = [
      {
        assertion =
          lib.length (lib.unique (map (instance: instance.containerName) (lib.attrValues cfg.instances)))
          == lib.length (lib.attrValues cfg.instances);
        message = "Pocket ID instances must use distinct container names";
      }
      {
        assertion =
          lib.length (lib.unique (map (instance: instance.port) (lib.attrValues cfg.instances)))
          == lib.length (lib.attrValues cfg.instances);
        message = "Pocket ID instances must use distinct ports";
      }
      {
        assertion =
          let
            ports = lib.concatMap (instance: [
              instance.port
              instance.clusterPort
            ]) (lib.attrValues cfg.instances);
          in
          lib.length (lib.unique ports) == lib.length ports;
        message = "Pocket ID instances share the host network, so every HTTP and cluster port must be distinct";
      }
    ];

    modules.zfs.datasets.properties = lib.mapAttrs' (
      _: instance:
      lib.nameValuePair instance.dataset {
        mountpoint = instance.hostPath;
        "com.sun:auto-snapshot" = "false";
      }
    ) cfg.instances;

    sops.secrets = lib.mapAttrs' (
      _: instance:
      lib.nameValuePair instance.sopsKey {
        restartUnits = [ "container@${instance.containerName}.service" ];
      }
    ) cfg.instances;

    containers = lib.mapAttrs' (
      name: instance: lib.nameValuePair instance.containerName (mkContainer name instance)
    ) cfg.instances;

    systemd.services = lib.mapAttrs' (
      _: instance:
      lib.nameValuePair "container@${instance.containerName}" {
        requires = [
          "sops-install-secrets.service"
          "zfs-datasets.service"
        ];
        after = [
          "sops-install-secrets.service"
          "zfs-datasets.service"
        ];
        unitConfig.RequiresMountsFor = [
          instance.hostPath
          config.sops.secrets.${instance.sopsKey}.path
        ];
      }
    ) cfg.instances;
  };
}
