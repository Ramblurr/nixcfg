{ lib, pkgs }:
let
  hardening = {
    CapabilityBoundingSet = "";
    NoNewPrivileges = true;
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
in
{
  inherit hardening;

  proxyService =
    {
      unit,
      group,
      description,
      site,
      socket ? "/run/${unit}/http.sock",
    }:
    let
      caddyfile = pkgs.writeText "${unit}.Caddyfile" ''
        {
          admin off
          persist_config off
          auto_https off
        }

        http:// {
          bind unix/${socket}|0222

          ${site}
        }
      '';
    in
    {
      inherit description;
      wantedBy = [ "multi-user.target" ];
      startLimitIntervalSec = 0;
      serviceConfig = {
        ExecStart = "${lib.getExe pkgs.caddy} run --adapter caddyfile --config ${caddyfile}";
        Restart = "always";
        RestartSec = 5;

        DynamicUser = true;
        Group = group;
        RuntimeDirectory = unit;
        RuntimeDirectoryMode = "0750";
        Environment = [
          "XDG_CONFIG_HOME=%t/${unit}"
          "XDG_DATA_HOME=%t/${unit}"
        ];
        UMask = "0077";
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
        ];
      }
      // hardening;
    };
}
