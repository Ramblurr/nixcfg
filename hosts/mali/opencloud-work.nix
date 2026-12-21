{
  config,
  lib,
  pkgs,
  ...
}:
let
  dataset = "tank2/services/opencloud-outskirtslabs";
  dataDir = "/mnt/${dataset}";
  guestAddress = builtins.head config.site.net.svc.hosts4.opencloud-work;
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
    before = [ "nfs-server.service" ];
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
  systemd.services.nfs-server = {
    wants = [ "opencloud-work-nfs-path.service" ];
    after = [ "opencloud-work-nfs-path.service" ];
  };
  services.nfs.server.exports = lib.mkAfter ''
    ${dataDir} ${guestAddress}(rw,sync,root_squash,no_subtree_check,mp)
  '';
}
