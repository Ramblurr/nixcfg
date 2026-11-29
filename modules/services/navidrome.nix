{
  config,
  lib,
  utils,
  ...
}:
let
  cfg = config.modules.services.navidrome;
  localPath = "/mnt/mali/${cfg.nfsShare}";
  serviceDeps = [ "${utils.escapeSystemdPath localPath}.mount" ];
in
{
  options.modules.services.navidrome = {
    enable = lib.mkEnableOption "Navidrome";
    domain = lib.mkOption {
      type = lib.types.str;
      example = "navidrome.example.com";
    };
    allowedRemoteIPs = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Client ranges allowed through the Caddy route; empty allows all.";
    };
    ports.http = lib.mkOption {
      type = lib.types.port;
      default = 4533;
    };
    listenAddress = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      description = "Address Navidrome binds its plaintext HTTP port to.";
    };
    listenInterface = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "svc";
      description = "Interface on which allowedClientIPv4Ranges may reach the plaintext HTTP port directly.";
    };
    allowedClientIPv4Ranges = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "IPv4 CIDRs allowed to reach the plaintext HTTP port on listenInterface.";
    };
    nfsShare = lib.mkOption {
      type = lib.types.str;
      example = "tank2/media";
    };
    musicSubdir = lib.mkOption {
      type = lib.types.str;
      default = "music";
    };
    user = {
      name = lib.mkOption { type = lib.types.str; };
      uid = lib.mkOption { type = lib.types.int; };
    };
    group = {
      name = lib.mkOption { type = lib.types.str; };
      gid = lib.mkOption { type = lib.types.int; };
    };
    dataDir = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/navidrome";
    };
    zfsDataset = lib.mkOption {
      type = lib.types.str;
      default = "rpool/encrypted/safe/svc/navidrome";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.listenAddress != "0.0.0.0" && cfg.listenAddress != "::";
        message = "modules.services.navidrome.listenAddress must not be a wildcard";
      }
      {
        assertion = (cfg.listenInterface == null) == (cfg.allowedClientIPv4Ranges == [ ]);
        message = "modules.services.navidrome.listenInterface and allowedClientIPv4Ranges must be set together";
      }
      {
        assertion = !(builtins.elem cfg.ports.http config.networking.firewall.allowedTCPPorts);
        message = "Navidrome port ${toString cfg.ports.http} must not be in networking.firewall.allowedTCPPorts; use listenInterface and allowedClientIPv4Ranges";
      }
    ];

    modules.motd.units = [ config.systemd.services.navidrome.name ];

    site.gatus.endpoints = [
      {
        name = "Navidrome";
        group = config.site.gatus.groups.media;
        url = "https://${cfg.domain}/ping";
      }
    ];

    modules.services.caddy.routes.navidrome = {
      publicHost = cfg.domain;
      upstream = "http://${cfg.listenAddress}:${toString cfg.ports.http}";
      inherit (cfg) allowedRemoteIPs;
    };

    users.users.${cfg.user.name} = {
      inherit (cfg.user) name;
      inherit (cfg.user) uid;
      isSystemUser = true;
      group = cfg.group.name;
      extraGroups = [ "media" ];
    };

    users.groups.${cfg.group.name} = {
      inherit (cfg.group) name;
      inherit (cfg.group) gid;
    };

    fileSystems."${localPath}" = {
      device = "${lib.my.cidrToIp config.repo.secrets.global.nodes.mali.dataCIDR}:/mnt/${cfg.nfsShare}";
      fsType = "nfs";
    };

    modules.zfs.datasets = {
      properties.${cfg.zfsDataset} = {
        mountpoint = cfg.dataDir;
        "com.sun:auto-snapshot" = "false";
      };
      services.${cfg.zfsDataset} = [ "navidrome" ];
    };

    services.navidrome = {
      enable = true;
      openFirewall = false;
      user = cfg.user.name;
      group = cfg.group.name;
      settings = {
        Address = cfg.listenAddress;
        Port = cfg.ports.http;
        MusicFolder = "${localPath}/${cfg.musicSubdir}";
        DataFolder = cfg.dataDir;
        EnableInsightsCollector = false;
        Subsonic.DefaultReportRealPath = true;
      };
    };

    systemd.services.navidrome = {
      after = serviceDeps;
      bindsTo = serviceDeps;
      unitConfig.RequiresMountsFor = [
        localPath
        cfg.dataDir
      ];
      serviceConfig = {
        SupplementaryGroups = [ "media" ];
        PrivateUsers = lib.mkForce false;
      };
    };

    networking.firewall.extraInputRules = lib.mkIf (cfg.listenInterface != null) ''
      iifname "${cfg.listenInterface}" ip saddr { ${lib.concatStringsSep ", " cfg.allowedClientIPv4Ranges} } tcp dport ${toString cfg.ports.http} accept comment "Navidrome"
    '';

    networking.nftables.tables = lib.mkIf (cfg.listenInterface != null) {
      navidrome-guard = {
        family = "inet";
        content = ''
          chain input {
            type filter hook input priority filter - 1; policy accept;
            iifname "lo" accept
            iifname "${cfg.listenInterface}" ip saddr { ${lib.concatStringsSep ", " cfg.allowedClientIPv4Ranges} } ip daddr ${cfg.listenAddress} tcp dport ${toString cfg.ports.http} accept
            ip daddr ${cfg.listenAddress} tcp dport ${toString cfg.ports.http} drop
          }
        '';
      };
    };
  };
}
