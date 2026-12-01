{ config, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  homeAssistant = "10.9.4.25";
  port = 3413;
  creds = config.modules.services.onepassword-systemd-credentials.creds.caddy;
  proxy = authorization: ''
    reverse_proxy ${homeAssistant}:8123 {
      header_up ${authorization}
      header_up -Cookie
      header_down -Set-Cookie
      flush_interval -1
    }
  '';
in
{
  modules.services.mootLanFronts.ha = {
    hostname = nodes.ha;
    tag = "tag:moot-ha";
    authKey = "op://home-ops-prod/moot-ha/auth-key";
    upstream = "127.0.0.1:${toString port}";
    ssh = {
      upstream = "${homeAssistant}:22";
      allowTags = [ "tag:moot-homestead" ];
    };
  };

  modules.services.onepassword-systemd-credentials.consumers.caddy = {
    moot-ha-token = "op://home-ops-prod/moot-ha/token";
    moot-ha-webhook-id = "op://home-ops-prod/moot-ha/webhook-id";
  };
  modules.services.caddy.adminSocket = true;

  services.caddy.virtualHosts."http://:${toString port}" = {
    listenAddresses = [ "127.0.0.1" ];
    logFormat = null;
    extraConfig = ''
      @encoded expression `{http.request.uri}.matches('(?i)%2e|%2f|%5c|\\.\\.')`
      @mcp path_regexp mcp ^/api/webhook/mcp_[^/]+(/.*)?$
      @api path /api/*

      handle @encoded {
        respond 403
      }
      handle @mcp {
        rewrite * /api/webhook/{file.${creds.moot-ha-webhook-id}}{re.mcp.1}
        ${proxy "-Authorization"}
      }
      handle @api {
        ${proxy ''Authorization "Bearer {file.${creds.moot-ha-token}}"''}
      }
      handle {
        respond 403
      }
    '';
  };
}
