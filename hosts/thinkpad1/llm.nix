{
  config,
  lib,
  pkgs,
  ...
}:
let
  user = config.modules.users.primaryUser.username;
  codex = config.modules.dev.llms.codex.finalPackage;
in
{
  modules.dev.llms = {
    agents.enable = config.modules.dev.llms.agents.extraText != "";
    proxy.enable = true;
    codex.enable = true;
    codex.settings.model_provider = lib.mkForce "openai";
    t3.settings.providerInstances.codex.config.binaryPath =
      "/etc/profiles/per-user/${user}/bin/codex-moot";
    codex.agents.preamble = "";
    claude.enable = true;
    claude.agents.preamble = "";
    t3.desktop.enable = true;
    t3.desktop.port = 3774;
  };

  myhm = _: {
    home.packages = [
      (pkgs.writeShellScriptBin "codex-moot" ''
        exec ${codex}/bin/codex -c model_provider=cliproxy "$@"
      '')
    ];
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
