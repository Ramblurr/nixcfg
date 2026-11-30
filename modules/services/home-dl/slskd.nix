{
  config,
  lib,
  utils,
  ...
}:
let
  cfg = config.modules.services.home-dl;
  inherit (config.repo.secrets) home-ops;

  mediaUser = home-ops.users.media.name;
  mediaGroup = home-ops.groups.media.name;
  namespaceName = "qbtvpn";
  namespace = config.vpnNamespaces.${namespaceName};
  slskdDomain = "slskd.${cfg.baseDomain}";
  webPort = config.services.slskd.settings.web.port;
  stateDir = "/var/lib/private/home-dl/slskd";
  appDir = "/var/lib/slskd";
  mediaLocalPath = "/mnt/mali/${cfg.mediaNfsShare}";
  inboxLocalPath = "/mnt/mali/fast/downloads/music/inbox";
  incompleteDir = "/mnt/downloads/soulseek/incomplete";
  environmentFile = "/run/slskd-env/slskd.env";
  nfsMountDeps = map (path: "${utils.escapeSystemdPath path}.mount") [
    mediaLocalPath
    inboxLocalPath
  ];
in
{
  config = lib.mkIf cfg.enable {
    modules.motd.units = [ config.systemd.services.slskd.name ];

    fileSystems.${inboxLocalPath} = {
      device = "${lib.my.cidrToIp config.repo.secrets.global.nodes.mali.dataCIDR}:/mnt/fast/downloads/music/inbox";
      fsType = "nfs";
    };

    modules.services.onepassword-systemd-credentials.consumers.slskd-env-setup = {
      SLSKD_SLSK_USERNAME = "op://home-ops-prod/slskd/soulseek-username";
      SLSKD_SLSK_PASSWORD = "op://home-ops-prod/slskd/soulseek-password";
    };

    systemd.services.slskd-env-setup = {
      description = "Prepare slskd environment from 1Password credentials";
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        RuntimeDirectory = "slskd-env";
        UMask = "0077";
        Restart = "on-failure";
        RestartSec = "30s";
      };
      script = ''
        : > ${environmentFile}
        printf '%s=%s\n' SLSKD_SLSK_USERNAME "$(cat "$CREDENTIALS_DIRECTORY/SLSKD_SLSK_USERNAME")" >> ${environmentFile}
        printf '%s=%s\n' SLSKD_SLSK_PASSWORD "$(cat "$CREDENTIALS_DIRECTORY/SLSKD_SLSK_PASSWORD")" >> ${environmentFile}
      '';
    };

    vpnNamespaces.${namespaceName}.portMappings = [
      {
        from = webPort;
        to = webPort;
        protocol = "tcp";
      }
    ];

    services.slskd = {
      enable = true;
      user = mediaUser;
      group = mediaGroup;
      inherit environmentFile;
      settings = {
        web.authentication.disabled = true;
        shares.directories = [ "${mediaLocalPath}/music/other" ];
        directories = {
          incomplete = incompleteDir;
          downloads = inboxLocalPath;
        };
      };
    };

    systemd.services.slskd = {
      requires = [ "slskd-env-setup.service" ];
      after = [ "slskd-env-setup.service" ] ++ nfsMountDeps;
      bindsTo = nfsMountDeps;
      vpnConfinement = {
        enable = true;
        vpnNamespace = namespaceName;
      };
      serviceConfig = {
        BindPaths = [ "${stateDir}:${appDir}" ];
        ReadWritePaths = [ appDir ];
        UMask = "0007";
      };
    };

    systemd.tmpfiles.rules = [
      "d ${stateDir} 0770 ${mediaUser} ${mediaGroup}"
      "d ${incompleteDir} 0770 ${mediaUser} ${mediaGroup}"
    ];

    site.gatus.endpoints = [
      {
        name = "slskd";
        group = config.site.gatus.groups.media;
        url = "https://${slskdDomain}/_health/gatus";
      }
    ];

    modules.services.caddy.protectedRoutes.slskd = {
      publicHost = slskdDomain;
      upstream = "http://${namespace.namespaceAddress}:${toString webPort}";
      healthCheckPath = "/health";
    };
  };
}
