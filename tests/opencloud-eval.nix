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
    message: extra:
    let
      changed = configuration.extendModules { modules = [ extra ]; };
    in
    lib.any (a: !a.assertion && a.message == message) changed.config.assertions;
  c = configuration.config;
  alphaExecStartPre = c.virtualisation.quadlet.containers.opencloud-alpha.serviceConfig.ExecStartPre;
  officeWait = lib.findFirst (lib.hasInfix "-wait-for-office") null alphaExecStartPre;
in
assert lib.all (a: a.assertion) c.assertions;
assert officeWait != null;
assert rejects "OpenCloud instances require distinct users, UIDs and GIDs." {
  modules.services.opencloud.instances.beta.uid = lib.mkForce 3101;
};
assert rejects "OpenCloud instances require non-overlapping subordinate ID ranges." {
  modules.services.opencloud.instances.beta.subIds.start = lib.mkForce 160000;
};
assert rejects
  "OpenCloud subordinate ID ranges must start at 100000 or above, clear of login UIDs and GIDs."
  {
    modules.services.opencloud.instances.beta.subIds.start = lib.mkForce 1000;
  };
assert rejects "OpenCloud published ports must be distinct." {
  modules.services.opencloud.instances.beta.ports.app = lib.mkForce 9200;
};
assert rejects "OpenCloud writable roots must be absolute, distinct and non-overlapping." {
  modules.services.opencloud.instances.beta.dataMount = lib.mkForce "/mnt/alpha/child";
};
assert rejects "OpenCloud writable roots must be absolute, distinct and non-overlapping." {
  modules.services.opencloud.instances.beta.stateDir =
    lib.mkForce "/var/lib/other/../opencloud-alpha";
};
pkgs.runCommand "opencloud-evaluation" { } ''
  ${pkgs.gnugrep}/bin/grep -F \
    'http://127.0.0.1:9201/hosting/discovery' \
    ${officeWait}
  touch $out
''
