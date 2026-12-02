{
  config,
  lib,
  pkgs,
  ...
}:
let
  route = "/hooks/github";
  gate = {
    host = "127.0.0.1";
    port = 9446;
  };
  gateConfig = import ./swamp-hooks-gate.nix {
    inherit pkgs;
    listen = gate;
    upstream = "127.0.0.1:9090";
  };
in
{
  systemd.services.swamp-hooks-gate = {
    description = "Loopback gate that passes only POST /hooks/github to swamp serve";
    wantedBy = [ "multi-user.target" ];
    after = [ "network.target" ];
    environment = {
      HOME = "/run/swamp-hooks-gate";
      XDG_CONFIG_HOME = "/run/swamp-hooks-gate/config";
      XDG_DATA_HOME = "/run/swamp-hooks-gate/data";
    };
    serviceConfig = {
      ExecStart = "${lib.getExe pkgs.caddy} run --adapter caddyfile --config ${gateConfig}";
      DynamicUser = true;
      RuntimeDirectory = "swamp-hooks-gate";
      Restart = "on-failure";
      RestartSec = 5;
      CapabilityBoundingSet = "";
      NoNewPrivileges = true;
      PrivateDevices = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
      RestrictAddressFamilies = [
        "AF_INET"
        "AF_INET6"
        "AF_UNIX"
      ];
    };
  };

  systemd.services.swamp-hooks-tailscale-serve = {
    description = "Swamp GitHub webhook route on Tailscale HTTPS";
    wantedBy = [
      "multi-user.target"
      "tailscaled.service"
    ];
    partOf = [ "tailscaled.service" ];
    after = [
      "tailscaled.service"
      "swamp-hooks-gate.service"
    ];
    requires = [
      "tailscaled.service"
      "swamp-hooks-gate.service"
    ];
    serviceConfig = {
      ExecStart = "${lib.getExe config.services.tailscale.package} serve --https=8446 --set-path=${route} http://${gate.host}:${toString gate.port}${route}";
      Restart = "on-failure";
      RestartSec = 5;
    };
  };
}
