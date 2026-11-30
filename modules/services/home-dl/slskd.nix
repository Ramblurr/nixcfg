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
  credentials = {
    SLSKD_SLSK_USERNAME = "op://home-ops-prod/slskd/soulseek-username";
    SLSKD_SLSK_PASSWORD = "op://home-ops-prod/slskd/soulseek-password";
  };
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

    modules.services.onepassword-systemd-credentials.consumers.slskd-env-setup = credentials;

    systemd.services.slskd-env-setup = {
      description = "Prepare slskd environment from 1Password credentials";
      before = [ "slskd.service" ];
      wantedBy = [ "slskd.service" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        RuntimeDirectory = "slskd-env";
        UMask = "0077";
      };
      script = ''
        ${lib.concatMapStrings (name: ''
          cred="$CREDENTIALS_DIRECTORY/${name}"
          if [ "$(wc -c < "$cred")" -ne "$(LC_ALL=C tr -d '\n\r\0\042\047\134' < "$cred" | wc -c)" ]; then
            printf '%s must be one line without quotes or backslashes\n' ${name} >&2
            exit 1
          fi
        '') (builtins.attrNames credentials)}
        {
          ${lib.concatMapStrings (name: ''
            printf '%s=%s\n' ${name} "$(cat "$CREDENTIALS_DIRECTORY/${name}")"
          '') (builtins.attrNames credentials)}
        } > ${environmentFile}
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
      partOf = [ "slskd-env-setup.service" ];
      after = [ "nftables.service" ] ++ nfsMountDeps;
      requires = [ "nftables.service" ];
      bindsTo = nfsMountDeps;
      vpnConfinement = {
        enable = true;
        vpnNamespace = namespaceName;
      };
      serviceConfig = {
        BindPaths = [ "${stateDir}:${appDir}" ];
        RestartSec = "30s";
        UMask = "0007";
      };
    };

    systemd.tmpfiles.rules = [
      "d ${stateDir} 0770 ${mediaUser} ${mediaGroup}"
      "d ${dirOf incompleteDir} 0770 ${mediaUser} ${mediaGroup}"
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
