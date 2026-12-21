{ pkgs, ... }:
let
  dataset = "rpool/encrypted/safe/vms/opencloud-work";
  stateDir = "/var/lib/opencloud-work-vm";
in
{
  modules.zfs.datasets.properties.${dataset}.mountpoint = stateDir;
  modules.zfs.datasets.services.${dataset} = [ "opencloud-work-vm-path" ];
  systemd.services.opencloud-work-vm-path = {
    wantedBy = [ "multi-user.target" ];
    unitConfig.AssertPathIsMountPoint = [ stateDir ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      ${pkgs.coreutils}/bin/chmod 0700 ${stateDir}
      ${pkgs.coreutils}/bin/chown microvm:kvm ${stateDir}
    '';
  };
}
