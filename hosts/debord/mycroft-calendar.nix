{
  config,
  lib,
  pkgs,
  ...
}:
let
  unit = "mycroft-calendar-viki";
  broker = pkgs.callPackage ../../pkgs/mycroft-calendar/package.nix { };
  port = "8447";
  origin = "https://debord.${config.repo.secrets.global.domain.tailnet}:${port}";
  enabled = "/persist/etc/household-swamp/enable-${unit}";
in
{
  users.groups.${unit} = { };
  users.users.${unit} = {
    isSystemUser = true;
    group = unit;
  };

  systemd.services.household-swamp.serviceConfig.SupplementaryGroups = [ unit ];
  modules.services.onepassword-systemd-credentials.consumers.${unit}."google-client.json" =
    "op://home-ops-prod/google-oauth-client-mycroft/google-client.json";

  environment.persistence."/persist".directories = [
    {
      directory = "/var/lib/${unit}";
      user = unit;
      group = unit;
      mode = "0700";
    }
  ];

  systemd.services.${unit} = {
    description = "Google Calendar for Viki's Mycroft";
    wantedBy = [ "multi-user.target" ];
    after = [ "network-online.target" ];
    unitConfig.ConditionPathExists = enabled;
    environment = {
      CALENDAR_ORIGIN = origin;
      CALENDAR_LOGIN = "viki@passkey";
      CALENDAR_BROWSER_LOGIN = "Ramblurr@github";
      CALENDAR_DEV_SOCKET = "/run/${unit}/dev.sock";
    };
    serviceConfig = {
      ExecStart = lib.getExe broker;
      User = unit;
      Group = unit;
      RuntimeDirectory = unit;
      RuntimeDirectoryMode = "0750";
      StateDirectory = unit;
      StateDirectoryMode = "0700";
      UMask = "0077";
      Restart = "on-failure";
      RestartSec = 10;
      LimitCORE = 0;
      NoNewPrivileges = true;
      PrivateDevices = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
      ProtectKernelTunables = true;
      ProtectKernelModules = true;
      ProtectControlGroups = true;
      RestrictAddressFamilies = [
        "AF_UNIX"
        "AF_INET"
        "AF_INET6"
      ];
    };
  };

  systemd.services."${unit}-serve" = {
    description = "Tailnet-only Google Calendar consent for Viki";
    wantedBy = [ "multi-user.target" ];
    requires = [
      "tailscaled.service"
      "${unit}.service"
    ];
    after = [
      "tailscaled.service"
      "tailscale-serve.service"
      "${unit}.service"
    ];
    partOf = [
      "tailscaled.service"
      "${unit}.service"
    ];
    unitConfig.ConditionPathExists = enabled;
    serviceConfig = {
      ExecStartPre = "${lib.getExe config.services.tailscale.package} wait";
      ExecStart = "${lib.getExe config.services.tailscale.package} serve --yes --https=${port} unix:/run/${unit}/browser.sock";
      Restart = "always";
      RestartSec = 5;
    };
  };
}
