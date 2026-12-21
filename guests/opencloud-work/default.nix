{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  work = config.repo.secrets.home-ops;
  address = builtins.head config.site.net.svc.hosts4.opencloud-work;
  deweyAddress = builtins.head config.site.net.svc.hosts4.dewey;
  dataSource = "${builtins.head config.site.net.prim.hosts4.mali}:/mnt/tank2/services/opencloud-outskirtslabs";
  uid = 3101;
  user = "opencloud-work";
  ingressNames = [
    "data.${work.workDomain}"
    "euro-office.${work.workDomain}"
  ];
in
{
  imports = [
    (import ../../modules/quadlet-nix.nix inputs)
    ../../modules/services/opencloud.nix
    ../../modules/mount-retry.nix
  ];

  networking.hostName = "opencloud-work";
  system.stateVersion = "26.05";
  fleet.purpose = "OpenCloud file sync for work, data on mali";
  modules = {
    microvm-guest = {
      host = "dewey";
      hostFQDN = "dewey.${config.site.net.svc.domainName}";
      hostSecrets = {
        enable = true;
        services = [ "opencloud-work-credentials" ];
      };
    };
    users.enable = lib.mkForce false;
    services.sshd.enable = lib.mkForce false;
  };
  microvm = {
    hypervisor = "cloud-hypervisor";
    mem = 8192;
    vcpu = 4;
    volumes = [
      {
        image = "/var/lib/opencloud-work-vm/var.img";
        mountPoint = "/var";
        fsType = "ext4";
        size = 128 * 1024;
      }
    ];
  };
  fileSystems."/var".neededForBoot = true;
  boot.supportedFilesystems = [ "nfs" ];
  networking.nftables.enable = true;

  users.users.root.hashedPassword = "!";
  services.openssh = {
    enable = true;
    openFirewall = false;
    hostKeys = [
      {
        type = "ed25519";
        path = "/var/lib/ssh/ssh_host_ed25519_key";
      }
    ];
    settings = {
      PermitRootLogin = "prohibit-password";
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PermitEmptyPasswords = false;
    };
  };

  networking.hosts.${deweyAddress} = ingressNames;
  virtualisation.quadlet.containers =
    lib.genAttrs
      [
        "opencloud-work"
        "opencloud-work-office"
      ]
      (_container: {
        containerConfig.AddHost = map (name: "${name}:${deweyAddress}") ingressNames;
      });

  modules.services.opencloud.instances.work = {
    inherit uid;
    gid = uid;
    subIds.start = 100000;
    dataMount = "/mnt/opencloud";
    inherit dataSource;
    domain = "data.${work.workDomain}";
    listenAddress = address;
    ports = {
      app = 9200;
      office = 9201;
    };
    environmentFile = "/run/opencloud-work/app.env";
    oidc = {
      issuer = "https://id.${work.workDomain}";
      clientId = "work-ocis";
    };
    environment = {
      COLLABORATION_APP_PROOF_DISABLE = "false";
    };
    office = {
      domain = "euro-office.${work.workDomain}";
      environmentFile = "/run/opencloud-work/office.env";
    };
  };
  fileSystems."/mnt/opencloud" = {
    device = dataSource;
    fsType = "nfs";
    options = [
      "vers=4.2"
      "noac"
      "hard"
      "nofail"
    ];
  };
  modules.mount-retry.mountPoints = [ "/mnt/opencloud" ];
  networking.firewall.extraInputRules = ''
    ip saddr ${deweyAddress} tcp dport { 22, 9200, 9201 } accept
  '';
  services.openssh.listenAddresses = [
    {
      addr = address;
      port = 22;
    }
  ];

  systemd.services.opencloud-work-credentials = {
    wantedBy = [ "multi-user.target" ];
    after = [ "systemd-tmpfiles-setup.service" ];
    before = [ "user@${toString uid}.service" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      LoadCredential = [
        "IDM_ADMIN_PASSWORD:${config.modules.microvm-guest.hostSecrets.mountPoint}/IDM_ADMIN_PASSWORD"
        "JWT_SECRET:${config.modules.microvm-guest.hostSecrets.mountPoint}/JWT_SECRET"
      ];
    };
    script = ''
      set -eu
      umask 077
      ${pkgs.coreutils}/bin/install -d -m 0700 -o ${user} -g ${user} /run/opencloud-work
      trap '${pkgs.coreutils}/bin/rm -f /run/opencloud-work/*.new' EXIT
      {
        printf 'IDM_ADMIN_PASSWORD='
        ${pkgs.coreutils}/bin/cat "$CREDENTIALS_DIRECTORY/IDM_ADMIN_PASSWORD"
        printf '\n'
      } > /run/opencloud-work/app.env.new
      {
        printf 'JWT_SECRET='
        ${pkgs.coreutils}/bin/cat "$CREDENTIALS_DIRECTORY/JWT_SECRET"
        printf '\n'
      } > /run/opencloud-work/office.env.new
      ${pkgs.coreutils}/bin/chown ${user}:${user} /run/opencloud-work/*.new
      ${pkgs.coreutils}/bin/chmod 0400 /run/opencloud-work/*.new
      ${pkgs.coreutils}/bin/mv -f /run/opencloud-work/app.env.new /run/opencloud-work/app.env
      ${pkgs.coreutils}/bin/mv -f /run/opencloud-work/office.env.new /run/opencloud-work/office.env
    '';
  };
  systemd.services."user@${toString uid}" = {
    requires = [ "opencloud-work-credentials.service" ];
    after = [ "opencloud-work-credentials.service" ];
  };
}
