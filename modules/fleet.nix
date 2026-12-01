{ config, lib, ... }:
let
  inherit (lib) types;

  excludedModules = [
    "docker"
    "flatpak"
    "onepassword-connect"
    "onepassword-systemd-credentials"
    "podman"
    "printing"
    "sshd"
  ];

  impliedModules = {
    immich-worker = [ "immich" ];
    ocis-home = [ "ocis" ];
    ocis-work = [ "ocis" ];
  };

  collectionModules = {
    mootLanFronts = [ ];
    opencloud = [ "instances" ];
    pocket-id = [ "instances" ];
    rclone = [ "mounts" ];
    staticSites = [ "sites" ];
  };

  stockServices = [
    {
      name = "AdGuard Home";
      path = "services.adguardhome.enable";
    }
    {
      name = "Attic";
      path = "services.atticd.enable";
    }
    {
      name = "Borg server";
      path = "services.borgbackup.repos";
    }
    {
      name = "Caddy";
      path = "services.caddy.enable";
    }
    {
      name = "chrony";
      path = "services.chrony.enable";
    }
    {
      name = "CrowdSec";
      path = "services.crowdsec.enable";
    }
    {
      name = "dnsdist";
      path = "services.dnsdist.enable";
    }
    {
      name = "Garage";
      path = "services.garage.enable";
    }
    {
      name = "HAProxy";
      path = "services.haproxy.enable";
    }
    {
      name = "Home Assistant backup retention";
      path = "services.homeassistant-backup-retention.enable";
    }
    {
      name = "Immich";
      path = "services.immich.enable";
    }
    {
      name = "Kea DHCP";
      path = "services.kea.dhcp4.enable";
    }
    {
      name = "Linux Voice Assistant";
      path = "services.linux-voice-assistant.enable";
    }
    {
      name = "Matrix Synapse";
      path = "services.matrix-synapse.enable";
    }
    {
      name = "NAD API";
      path = "services.nad-api.enable";
    }
    {
      name = "ncps";
      path = "services.ncps.enable";
    }
    {
      name = "NFS";
      path = "services.nfs.server.enable";
    }
    {
      name = "nixbot";
      path = "services.nixbot.enable";
    }
    {
      name = "ntopng";
      path = "services.ntopng.enable";
    }
    {
      name = "OctoPrint";
      path = "services.octoprint.enable";
    }
    {
      name = "Ollama";
      path = "services.ollama.enable";
    }
    {
      name = "Prometheus";
      path = "services.prometheus.enable";
    }
    {
      name = "rsync.net zrepl reconcile";
      path = "services.rsyncnet-zrepl-reconcile.enable";
    }
    {
      name = "Samba";
      path = "services.samba.enable";
    }
    {
      name = "Syncthing";
      path = "services.syncthing.enable";
    }
    {
      name = "Thanos";
      path = "services.thanos.query.enable";
    }
    {
      name = "UniFi";
      path = "services.unifi.enable";
    }
    {
      name = "zrepl";
      path = "services.zrepl.enable";
    }
  ];

  homeOps = config.home-ops.enable or false;

  moduleEnabled =
    name: value:
    if collectionModules ? ${name} then
      lib.any (entry: entry.enable or true) (
        lib.attrValues (lib.attrByPath collectionModules.${name} { } value)
      )
    else
      builtins.isAttrs value && (value.enable or false) == true;
  enabledNames = attrs: lib.attrNames (lib.filterAttrs moduleEnabled attrs);

  enabledModules = lib.unique (
    lib.optionals homeOps (enabledNames config.home-ops.apps)
    ++ enabledNames (config.modules.services or { })
  );
  implied = lib.concatMap (module: impliedModules.${module} or [ ]) enabledModules;
  modules = lib.naturalSort (lib.subtractLists (excludedModules ++ implied) enabledModules);

  isEnabled = value: value == true || (builtins.isAttrs value && value != { });
  wrappedByModule =
    service: builtins.elem (builtins.elemAt (lib.splitString "." service.path) 1) (modules ++ implied);
  stock = map (service: service.name) (
    lib.filter (
      service:
      isEnabled (lib.attrByPath (lib.splitString "." service.path) false config)
      && !wrappedByModule service
    ) stockServices
  );
in
{
  options.fleet.stockServices = lib.mkOption {
    internal = true;
    readOnly = true;
    default = stockServices;
    description = "Stock NixOS services the fleet facts look for, with display names and option paths.";
    type = types.listOf (types.attrsOf types.str);
  };

  options.fleet.purpose = lib.mkOption {
    type = types.nullOr types.str;
    default = null;
    description = "One-line purpose of this MicroVM guest for the fleet map. Hosts take theirs from hosts/inventory.nix.";
  };

  options.containers = lib.mkOption {
    type = types.attrsOf (
      types.submodule {
        options.fleet.purpose = lib.mkOption {
          type = types.nullOr types.str;
          default = null;
          description = "One-line purpose of this nspawn container for the fleet map.";
        };
      }
    );
  };

  options.fleet.facts = lib.mkOption {
    readOnly = true;
    description = "Facts about this machine for the generated fleet map.";
    type = types.submodule {
      options = {
        homeOps = lib.mkOption { type = types.bool; };
        guests = lib.mkOption {
          type = types.listOf (
            types.submodule {
              options.name = lib.mkOption { type = types.str; };
              options.type = lib.mkOption {
                type = types.enum [
                  "microvm"
                  "nspawn"
                ];
              };
              options.purpose = lib.mkOption { type = types.nullOr types.str; };
            }
          );
        };
        services.modules = lib.mkOption { type = types.listOf types.str; };
        services.stock = lib.mkOption { type = types.listOf types.str; };
      };
    };
  };

  config.fleet.facts = {
    inherit homeOps;
    guests =
      map (name: {
        inherit name;
        type = "microvm";
        purpose = null;
      }) (lib.attrNames (config.microvm.vms or { }) ++ config.modules.microvm-host.selfDeployedGuests or [ ])
      ++ lib.mapAttrsToList (name: container: {
        inherit name;
        type = "nspawn";
        inherit (container.fleet) purpose;
      }) config.containers;
    services = { inherit modules stock; };
  };
}
