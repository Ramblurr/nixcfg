{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.forgejo;
  socketDir = "/run/forgejo-http";
in
{
  options.modules.services.forgejo = {
    enable = lib.mkEnableOption "forgejo";
    appName = lib.mkOption {
      type = lib.types.nonEmptyStr;
      description = "Display name of the Forgejo instance";
    };
    domain = lib.mkOption {
      type = lib.types.str;
      example = "code.example.com";
      description = "The domain to use for the forgejo";
    };
    user = lib.mkOption { type = lib.types.unspecified; };
    group = lib.mkOption { type = lib.types.unspecified; };
    httpGroup = lib.mkOption {
      type = lib.types.str;
      default = "forgejo-http";
      readOnly = true;
      description = "Group whose members may open Forgejo's HTTP socket; Caddy is one.";
    };
    proxyAuthHeader = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "Tailscale-Node-User";
      description = ''
        Request header that signs a request in as the Forgejo user it names,
        through Forgejo's reverse-proxy authentication, for the web, git and
        the API. Requests without it sign in as before. Caddy strips it, so
        only another member of httpGroup can set it.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    modules.motd.units = [ config.systemd.services.forgejo.name ];
    users.users.forgejo.uid = lib.mkForce cfg.user.uid;
    users.groups.forgejo.gid = lib.mkForce cfg.group.gid;

    modules.zfs.datasets.properties = {
      "rpool/encrypted/safe/svc/forgejo"."mountpoint" = config.services.forgejo.stateDir;
      "rpool/encrypted/safe/svc/forgejo"."com.sun:auto-snapshot" = "false";
    };
    services.forgejo = {
      enable = true;
      package = pkgs.forgejo-lts.overrideAttrs (old: {
        patches = old.patches ++ [ ../../patches/forgejo-reverse-proxy-auth-unix-socket.patch ];
      });
      database.type = "sqlite3";
      settings = lib.mkMerge [
        {
          DEFAULT.APP_NAME = cfg.appName;
          log.LEVEL = "Warn";
          database.LOG_SQL = false;
          server = {
            DOMAIN = config.modules.services.forgejo.domain;
            ROOT_URL = "https://${config.modules.services.forgejo.domain}/";
            PROTOCOL = "http+unix";
            HTTP_ADDR = "${socketDir}/forgejo.sock";
            OFFLINE_MODE = true;
          };
          service = {
            DISABLE_REGISTRATION = true;
            ENABLE_NOTIFY_MAIL = false;
            "explore.DISABLE_USERS_PAGE" = false;
          };
          api.ENABLE_SWAGGER = true;
          oauth2.ACCESS_TOKEN_EXPIRATION_TIME = 86400;
          openid = {
            ENABLE_OPENID_SIGNIN = false;
            ENABLE_OPENID_SIGNUP = false;
          };
          mailer = {
            ENABLED = false;
          };
          session = {
            COOKIE_SECURE = true;
            PROVIDER = "db";
          };
          actions.ENABLED = true;
        }
        (lib.mkIf (cfg.proxyAuthHeader != null) {
          service = {
            ENABLE_REVERSE_PROXY_AUTHENTICATION = true;
            ENABLE_REVERSE_PROXY_AUTHENTICATION_API = true;
            ENABLE_REVERSE_PROXY_AUTO_REGISTRATION = false;
            ENABLE_REVERSE_PROXY_EMAIL = false;
            ENABLE_REVERSE_PROXY_FULL_NAME = false;
          };
          security.REVERSE_PROXY_AUTHENTICATION_USER = cfg.proxyAuthHeader;
        })
      ];
    };

    users.groups.${cfg.httpGroup} = { };
    systemd.services.caddy.serviceConfig.SupplementaryGroups = [ cfg.httpGroup ];
    systemd.tmpfiles.rules = [
      "d ${socketDir} 0750 ${config.services.forgejo.user} ${cfg.httpGroup} -"
    ];
    systemd.services.forgejo.serviceConfig.ReadWritePaths = [ socketDir ];

    # Forgejo keeps user and deploy keys in its own file. Our sshd reads only
    # /etc/ssh/authorized_keys.d/%u, so point it at that file for this user.
    services.openssh.extraConfig = ''
      Match User ${config.services.forgejo.user}
        AuthorizedKeysFile ${config.services.forgejo.stateDir}/.ssh/authorized_keys
    '';

    site.gatus.endpoints = [
      {
        name = "Forgejo (${cfg.domain})";
        group = config.site.gatus.groups.work;
        url = "https://${cfg.domain}/";
      }
    ];

    modules.services.caddy.routes.forgejo = {
      publicHost = cfg.domain;
      upstream = "unix/${config.services.forgejo.settings.server.HTTP_ADDR}";
      requestBodyMaxSize = "1GB";
      stripRequestHeaders = lib.optional (cfg.proxyAuthHeader != null) cfg.proxyAuthHeader;
    };
  };
}
