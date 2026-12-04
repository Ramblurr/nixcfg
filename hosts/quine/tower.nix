{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config.repo.secrets.global) domain;
in
{
  myhm = hm: {
    home.packages = [ pkgs.tower ];
    xdg.configFile."tower/config.edn".text = ''
      {:t3         "${hm.config.home.profileDirectory}/bin/t3"
       :nixbot-cli "${lib.getExe pkgs.nixbot-cli}"
       :nixbot     {:url "https://ci.${domain.work}" :repo "github/Ramblurr/nixcfg-private"}
       :github     {:public "Ramblurr/nixcfg" :private "Ramblurr/nixcfg-private"}}
    '';
    systemd.user.services.tower = {
      Unit = {
        Description = "tower: the fleet state behind the dashboard";
        After = [
          "network-online.target"
          "swamp-serve.service"
        ];
        Wants = [ "network-online.target" ];
      };
      Service = {
        ExecStart = lib.escapeShellArgs [
          (lib.getExe pkgs.tower)
          "serve"
          "--port"
          "9092"
          "--repo"
          "${hm.config.home.homeDirectory}/nixcfg-private"
          "--public"
          "${hm.config.home.homeDirectory}/nixcfg"
          "--prometheus"
          "https://prom.${domain.home}"
        ];
        Environment = [ "T3CODE_HOME=${hm.config.xdg.configHome}/t3" ];
        Restart = "always";
        RestartSec = 10;
      };
      Install.WantedBy = [ "default.target" ];
    };
  };
}
