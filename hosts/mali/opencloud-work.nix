{ pkgs, ... }:
let
  dataset = "tank2/services/opencloud-outskirtslabs";
  dataDir = "/mnt/${dataset}";
in
{
  users.groups.opencloud-work.gid = 3101;
  users.users.opencloud-work = {
    isSystemUser = true;
    uid = 3101;
    group = "opencloud-work";
  };

  modules.zfs.datasets = {
    properties.${dataset} = {
      mountpoint = dataDir;
      xattr = "sa";
    };
    services.${dataset} = [ "opencloud-work-nfs-path" ];
  };

  systemd.services.opencloud-work-nfs-path = {
    wantedBy = [ "multi-user.target" ];
    unitConfig.AssertPathIsMountPoint = [ dataDir ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      ${pkgs.coreutils}/bin/chmod 0700 ${dataDir}
      ${pkgs.coreutils}/bin/chown opencloud-work:opencloud-work ${dataDir}
    '';
  };
}
