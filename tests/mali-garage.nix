{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  secretFile = pkgs.writeText "mali-garage-test-secrets.yaml" "{}\n";
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      inputs.impermanence.nixosModules.impermanence
      inputs.sops-nix.nixosModules.sops
      ../modules/motd.nix
      ../modules/services/caddy.nix
      ../modules/services/onepassword-systemd-credentials.nix
      ../modules/zfs-attrs.nix
      ../hosts/mali/caddy.nix
      ../modules/site/gatus.nix
      ../hosts/mali/garage.nix
      {
        options.repo.secrets = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
        options.site.net = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
      }
      {
        nixpkgs.pkgs = pkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        sops.defaultSopsFile = secretFile;
        sops.age.keyFile = "/tmp/age-key.txt";
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        repo.secrets.global = {
          domain.home = "example.test";
          email.acme = "admin@example.test";
        };
        site.net = {
          mgmt = {
            subnet4 = "192.0.2.0/24";
            hosts4.mali = [ "192.0.2.3" ];
          };
          data.subnet4 = "198.51.100.0/24";
        };
      }
    ];
  };
  cfg = evaluated.config;
  settings = cfg.services.garage.settings;
  garageService = cfg.systemd.services.garage;
  caddy = cfg.services.caddy;
  failedAssertions = map (entry: entry.message) (lib.filter (entry: !entry.assertion) cfg.assertions);
in
assert
  failedAssertions == [ ]
  || throw "failed Mali Garage assertions: ${lib.concatStringsSep "; " failedAssertions}";
assert lib.all (path: builtins.elem path garageService.serviceConfig.ReadWritePaths) [
  settings.metadata_dir
  settings.data_dir
  settings.metadata_snapshots_dir
];
assert !(builtins.elem 3900 cfg.networking.firewall.allowedTCPPorts);
assert !(builtins.elem 3901 cfg.networking.firewall.allowedTCPPorts);
assert !(builtins.elem 3903 cfg.networking.firewall.allowedTCPPorts);
assert builtins.elem "garage.data.example.test" cfg.modules.services.caddy.edge.certificateHosts;
assert builtins.elem "garage.mgmt.example.test" cfg.modules.services.caddy.edge.certificateHosts;
assert lib.all (
  host: !(lib.hasInfix "garage" host) || !(lib.hasPrefix "*." host)
) cfg.modules.services.caddy.edge.certificateHosts;
assert lib.hasInfix "@plain_garage_data host garage.data.example.test" caddy.extraConfig;
assert lib.hasInfix "remote_ip 198.51.100.0/24" caddy.extraConfig;
assert lib.hasInfix "@plain_garage_management host garage.mgmt.example.test" caddy.extraConfig;
assert lib.hasInfix "remote_ip 192.0.2.0/24" caddy.extraConfig;
pkgs.runCommand "mali-garage-test"
  {
    nativeBuildInputs = [ pkgs.caddy-with-security ];
  }
  ''
    set -euo pipefail
    sed "s#/var/log/caddy/access.log#$TMPDIR/access.log#g" ${caddy.configFile} > "$TMPDIR/Caddyfile"
    caddy validate --adapter caddyfile --config "$TMPDIR/Caddyfile"
    caddy adapt --adapter caddyfile --config ${caddy.configFile} > "$TMPDIR/caddy.json"
    grep -Fq 'garage.data.example.test' "$TMPDIR/caddy.json"
    grep -Fq 'garage.mgmt.example.test' "$TMPDIR/caddy.json"
    touch "$out"
  ''
