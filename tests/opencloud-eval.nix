{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  configuration = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      { nixpkgs.pkgs = pkgs; }
      (import ../modules/quadlet-nix.nix inputs)
      ../modules/services/opencloud.nix
      {
        boot.isContainer = true;
        system.stateVersion = "26.05";
        modules.services.opencloud.instances = {
          alpha = {
            uid = 3101;
            gid = 3101;
            subIds.start = 100000;
            dataMount = "/mnt/alpha";
            domain = "alpha.example.test";
            office.domain = "docs-alpha.example.test";
            ports = {
              app = 9200;
              office = 9201;
            };
            environmentFile = "/run/credentials/alpha.env";
            office.environmentFile = "/run/credentials/alpha-office.env";
            oidc.issuer = "https://id.example.test";
          };
          beta = {
            uid = 3102;
            gid = 3102;
            subIds.start = 165536;
            dataMount = "/mnt/beta";
            domain = "beta.example.test";
            office.domain = "docs-beta.example.test";
            ports = {
              app = 9300;
              office = 9301;
            };
            environmentFile = "/run/credentials/beta.env";
            office.environmentFile = "/run/credentials/beta-office.env";
            oidc.issuer = "https://id.example.test";
          };
        };
      }
    ];
  };
  rejects =
    extra:
    let
      changed = configuration.extendModules { modules = [ extra ]; };
    in
    lib.any (a: !a.assertion) changed.config.assertions;
  c = configuration.config;
  alphaExecStartPre = c.virtualisation.quadlet.containers.opencloud-alpha.serviceConfig.ExecStartPre;
  officeWait = lib.findFirst (lib.hasInfix "-wait-for-office") null alphaExecStartPre;
in
assert lib.all (a: a.assertion) c.assertions;
assert c.users.users.opencloud-alpha.uid == 3101;
assert c.users.users.opencloud-beta.uid == 3102;
assert c.users.users.opencloud-alpha.linger;
assert !c.users.users.opencloud-alpha.autoSubUidGidRange;
assert
  c.users.users.opencloud-beta.subUidRanges == [
    {
      startUid = 165536;
      count = 65536;
    }
  ];
assert
  c.users.users.opencloud-beta.subGidRanges == [
    {
      startGid = 165536;
      count = 65536;
    }
  ];
assert c.virtualisation.quadlet.containers.opencloud-alpha.uid == 3101;
assert c.virtualisation.quadlet.containers.opencloud-beta.uid == 3102;
assert builtins.elem "PROXY_OIDC_REWRITE_WELLKNOWN=true"
  c.virtualisation.quadlet.containers.opencloud-alpha.containerConfig.Environment;
assert builtins.elem "opencloud-alpha-office.service" (
  c.virtualisation.quadlet.containers.opencloud-alpha.unitConfig.Wants or [ ]
);
assert !(c.virtualisation.quadlet.containers.opencloud-alpha.unitConfig ? Requires);
assert builtins.elem "opencloud-alpha-office.service" (
  c.virtualisation.quadlet.containers.opencloud-alpha.unitConfig.After or [ ]
);
assert
  c.virtualisation.quadlet.containers.opencloud-alpha.containerConfig.UserNS
  == "keep-id:uid=1000,gid=1000";
assert officeWait != null;
assert rejects { modules.services.opencloud.instances.beta.uid = lib.mkForce 3101; };
assert rejects { modules.services.opencloud.instances.beta.subIds.start = lib.mkForce 160000; };
assert rejects { modules.services.opencloud.instances.beta.subIds.start = lib.mkForce 1000; };
assert rejects { modules.services.opencloud.instances.beta.ports.app = lib.mkForce 9200; };
assert rejects {
  modules.services.opencloud.instances.beta.dataMount = lib.mkForce "/mnt/alpha/child";
};
assert rejects {
  modules.services.opencloud.instances.beta.stateDir =
    lib.mkForce "/var/lib/other/../opencloud-alpha";
};
pkgs.runCommand "opencloud-evaluation" { } ''
  ${pkgs.gnugrep}/bin/grep -F \
    'http://127.0.0.1:9201/hosting/discovery' \
    ${officeWait}
  ${pkgs.gnugrep}/bin/grep -F -- '--max-time 10' ${officeWait}
  touch $out
''
