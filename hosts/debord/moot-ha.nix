{ config, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  homeAssistant = "10.9.4.25";
  front = config.modules.services.mootLanFronts.ha;
  creds = config.modules.services.onepassword-systemd-credentials.creds.${front.proxy.unit};
  proxy = authorization: ''
    reverse_proxy ${homeAssistant}:8123 {
      header_up ${authorization}
      header_up -Cookie
      header_up -X-Forwarded-For
      header_up -X-Forwarded-Proto
      header_up -X-Forwarded-Host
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
    ssh = {
      upstream = "${homeAssistant}:22";
      allowTags = [ "tag:moot-homestead" ];
    };
    proxy = {
      port = 3413;
      credentials = {
        token = "op://home-ops-prod/moot-ha/token";
        webhook-id = "op://home-ops-prod/moot-ha/webhook-id";
      };
      site = ''
        @encoded expression `{http.request.uri}.matches('(?i)%2e|%2f|%5c|\\.\\.')`
        @mcp path_regexp mcp ^/api/webhook/mcp_[^/]+(/.*)?$
        @api path /api/*

        handle @encoded {
          respond 403
        }
        handle @mcp {
          rewrite * /api/webhook/{file.${creds.webhook-id}}{re.mcp.1}
          ${proxy "-Authorization"}
        }
        handle @api {
          ${proxy ''Authorization "Bearer {file.${creds.token}}"''}
        }
        handle {
          respond 403
        }
      '';
    };
  };
}
