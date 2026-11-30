{ pkgs, ... }:
let
  inboxDir = "/mnt/fast/downloads/music/inbox";
in
{
  systemd.services.music-inbox-permissions = {
    wantedBy = [ "multi-user.target" ];
    before = [ "nfs-server.service" ];
    unitConfig.RequiresMountsFor = [ inboxDir ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      ${pkgs.coreutils}/bin/chgrp k8s-nfs ${inboxDir}
      ${pkgs.coreutils}/bin/chmod 2775 ${inboxDir}
    '';
  };
}
