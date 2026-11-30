{ config, lib, ... }:
{
  config = lib.mkIf config.services.dnsdist.enable {
    systemd.services.dnsdist.serviceConfig = {
      Restart = "always";
      RestartSec = "5s";
    };
  };
}
