{
  config,
  lib,
  ...
}:
let
  inherit (config.site.ups) name;
in
{
  powerManagement.cpuFreqGovernor = lib.mkDefault "powersave";
  power.ups = {
    enable = true;
    ups.${name} = {
      driver = "usbhid-ups";
      port = "auto";
      description = "APC UPS";
      directives = [
        "ignorelb"
        "override.battery.charge.low = 50"
        "override.battery.runtime.low = 300"
      ];
    };
    users = {
      upsmon = {
        passwordFile = config.sops.secrets.upsAdminPassword.path;
        upsmon = "primary";
      };
    };
    upsmon = {
      monitor.${name} = {
        system = "${name}@127.0.0.1";
        user = "upsmon";
        passwordFile = config.sops.secrets.upsAdminPassword.path;
        powerValue = 1;
      };
      settings = {
        MINSUPPLIES = 1;
        RUN_AS_USER = "root";

        SHUTDOWNCMD = "shutdown -h 0";
        POLLFREQ = 5;
        POLLFREQALERT = 5;
        HOSTSYNC = 15;
        DEADTIME = 15;
        RBWARNTIME = 43200;
        NOCOMMWARNTIME = 300;
        FINALDELAY = 5;

        NOTIFYCMD = "/run/current-system/sw/bin/upssched";

        NOTIFYFLAG = [
          [
            "ONLINE"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "ONBATT"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "LOWBATT"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "FSD"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "COMMOK"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "COMMBAD"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "SHUTDOWN"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "REPLBATT"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "NOCOMM"
            "SYSLOG+WALL+EXEC"
          ]
          [
            "NOPARENT"
            "SYSLOG+WALL+EXEC"
          ]
        ];
      };
    };
  };
  sops.secrets.upsAdminPassword = {
    mode = "0440";
    group = "nut";
  };
  # Preserve NUT state ownership across impermanent-root boots that rebuild accounts with userborn.
  users.users.nut = {
    uid = 992;
    isSystemUser = true;
    home = "/var/lib/nut";
    createHome = true;
    group = "nut";
    description = "UPS monitor user";
  };
  users.groups.nut.gid = 993;
  users.users.nutmon.uid = 991;
  users.groups.nutmon.gid = 992;
  systemd.services.upsd.serviceConfig = {
    User = "root";
    Group = "nut";
  };

  systemd.services.upsdrv.serviceConfig = {
    User = "root";
    Group = "nut";
  };

  systemd.services.upsdrv.serviceConfig = {
    Restart = lib.mkOverride 0 "on-failure";
    RestartSec = "3";
  };

  environment.persistence."/persist" = {
    hideMounts = true;
    directories = [ "/var/lib/nut" ];
  };
}
