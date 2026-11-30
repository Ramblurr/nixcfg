{ config, lib, ... }:
{
  config = lib.mkIf config.services.dnsdist.enable {
    systemd.services.dnsdist = {
      stopIfChanged = false;
      serviceConfig = {
        Restart = "always";
        RestartSec = "5s";
      };
    };
  };
}
