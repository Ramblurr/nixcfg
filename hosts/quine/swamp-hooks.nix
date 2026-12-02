{ config, lib, ... }:
let
  route = "/hooks/github";
in
{
  systemd.services.swamp-hooks-tailscale-serve = {
    description = "Swamp GitHub webhook route on Tailscale HTTPS";
    wantedBy = [
      "multi-user.target"
      "tailscaled.service"
    ];
    partOf = [ "tailscaled.service" ];
    after = [ "tailscaled.service" ];
    requires = [ "tailscaled.service" ];
    serviceConfig = {
      ExecStart = "${lib.getExe config.services.tailscale.package} serve --https=8446 --set-path=${route} http://127.0.0.1:9090${route}";
      Restart = "on-failure";
      RestartSec = 5;
    };
  };
}
