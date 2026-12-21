{ config, pkgs, ... }:
let
  dataset = "rpool/encrypted/safe/vms/opencloud-work";
  stateDir = "/var/lib/opencloud-work-vm";
in
{
  modules = {
    microvm-host.selfDeployedGuests = [ "opencloud-work" ];
    zfs.datasets = {
      properties.${dataset}.mountpoint = stateDir;
      services.${dataset} = [ "opencloud-work-vm-path" ];
    };
    services.onepassword-systemd-credentials.microvmSecrets.opencloud-work = {
      IDM_ADMIN_PASSWORD = "op://home-ops-prod/opencloud-work/admin-password";
      JWT_SECRET = "op://home-ops-prod/opencloud-work/office-jwt-secret";
    };
  };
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
  systemd.services."microvm@opencloud-work" = {
    requires = [
      "zfs-datasets.service"
      "opencloud-work-vm-path.service"
    ];
    after = [
      "zfs-datasets.service"
      "opencloud-work-vm-path.service"
    ];
    unitConfig = {
      AssertPathIsMountPoint = [ stateDir ];
      RequiresMountsFor = [ stateDir ];
    };
  };
  systemd.tmpfiles.rules = [ "z ${stateDir}/var.img 0644 microvm kvm - -" ];
  assertions = [
    {
      assertion = config.modules.services.onepassword-systemd-credentials.enable;
      message = "OpenCloud host credentials require the 1Password systemd provider.";
    }
  ];
}
