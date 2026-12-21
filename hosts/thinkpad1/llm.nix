{ config, lib, ... }:
{
  modules.dev.llms = {
    agents.enable = config.modules.dev.llms.agents.extraText != "";
    proxy.enable = true;
    codex.enable = true;
    codex.agents.preamble = "";
    claude.enable = true;
    claude.agents.preamble = "";
    t3.desktop.enable = true;
    t3.desktop.port = 3774;
  };

  systemd.services.t3-desktop-serve = {
    description = "Serve T3 Desktop over tailnet HTTPS";
    wantedBy = [ "multi-user.target" ];
    after = [ "tailscaled.service" ];
    requires = [ "tailscaled.service" ];
    partOf = [ "tailscaled.service" ];
    serviceConfig = {
      ExecStart = "${lib.getExe config.services.tailscale.package} serve --https=443 http://127.0.0.1:${toString config.modules.dev.llms.t3.desktop.port}";
      Restart = "on-failure";
      RestartSec = "10s";
    };
  };
}
