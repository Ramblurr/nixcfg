{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  homeAssistant = "10.9.4.25";
  port = 3413;
  unit = "moot-ha-proxy";
  creds = config.modules.services.onepassword-systemd-credentials.creds.${unit};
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
  caddyfile = pkgs.writeText "${unit}.Caddyfile" ''
    {
      admin off
      persist_config off
      auto_https off
    }

    http://:${toString port} {
      bind 127.0.0.1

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

  modules.services.onepassword-systemd-credentials.consumers.${unit} = {
    token = "op://home-ops-prod/moot-ha/token";
    webhook-id = "op://home-ops-prod/moot-ha/webhook-id";
  };

  systemd.services.${unit} = {
    description = "Home Assistant proxy behind the moot-ha tailnet front";
    wantedBy = [ "multi-user.target" ];
    startLimitIntervalSec = 0;
    serviceConfig = {
      ExecStart = "${lib.getExe pkgs.caddy} run --adapter caddyfile --config ${caddyfile}";
      Restart = "always";
      RestartSec = 5;

      DynamicUser = true;
      RuntimeDirectory = unit;
      Environment = [
        "XDG_CONFIG_HOME=%t/${unit}"
        "XDG_DATA_HOME=%t/${unit}"
      ];
      UMask = "0077";

      CapabilityBoundingSet = "";
      NoNewPrivileges = true;
      RestrictAddressFamilies = [
        "AF_INET"
        "AF_INET6"
        "AF_UNIX"
      ];
      ProtectSystem = "strict";
      ProtectHome = true;
      PrivateTmp = true;
      PrivateDevices = true;
      ProtectKernelTunables = true;
      ProtectKernelModules = true;
      ProtectKernelLogs = true;
      ProtectControlGroups = true;
      ProtectClock = true;
      ProtectHostname = true;
      ProtectProc = "invisible";
      RestrictNamespaces = true;
      RestrictRealtime = true;
      RestrictSUIDSGID = true;
      LockPersonality = true;
      MemoryDenyWriteExecute = true;
      SystemCallArchitectures = "native";
      SystemCallFilter = [
        "@system-service"
        "~@privileged"
      ];
      SystemCallErrorNumber = "EPERM";
    };
  };
}
