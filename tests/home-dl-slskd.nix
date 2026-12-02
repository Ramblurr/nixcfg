{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  hostPkgs = import inputs.nixpkgs {
    system = pkgs.stdenv.hostPlatform.system;
    config.allowUnfree = true;
    overlays = [
      (import ../lib inputs)
      (import ../overlays/nixpkgs-mine-packages.nix inputs)
    ];
  };
  fixtureModule = { lib, ... }: {
    options = {
      modules.services.home-dl = {
        enable = lib.mkEnableOption "home-dl test fixture";
        baseDomain = lib.mkOption { type = lib.types.str; };
        mediaNfsShare = lib.mkOption { type = lib.types.str; };
      };
      modules.motd.units = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
      };
      modules.services.caddy.routes = lib.mkOption {
        type = lib.types.attrsOf lib.types.attrs;
        default = { };
      };
      modules.services.caddy.protectedRoutes = lib.mkOption {
        type = lib.types.attrsOf lib.types.attrs;
        default = { };
      };
      repo.secrets = lib.mkOption { type = lib.types.unspecified; };
      site.net.mgmt.hosts4.onepassword-connect = lib.mkOption {
        type = lib.types.listOf lib.types.str;
      };
      site.gatus.groups.media = lib.mkOption { type = lib.types.str; };
      site.gatus.endpoints = lib.mkOption {
        type = lib.types.listOf lib.types.attrs;
        default = [ ];
      };
    };
  };
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    specialArgs.lib = hostPkgs.lib;
    modules = [
      inputs.sops-nix.nixosModules.sops
      inputs.vpn-confinement.nixosModules.default
      ../modules/services/onepassword-systemd-credentials.nix
      ../modules/services/home-dl/qbittorrent.nix
      ../modules/services/home-dl/slskd.nix
      fixtureModule
      {
        nixpkgs.pkgs = hostPkgs;
        networking.hostName = "dewey";
        boot.kernel.sysctl."net.ipv6.conf.all.forwarding" = true;
        system.stateVersion = "26.05";
        modules.services.home-dl = {
          enable = true;
          baseDomain = "example.test";
          mediaNfsShare = "tank2/media";
          ports.qbittorrent = 10019;
        };
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          bootstrapTokenFile = "/run/test-onepassword-token";
          package = pkgs.writeShellScriptBin "op" "exit 1";
        };
        repo.secrets = {
          global.nodes.mali.dataCIDR = "192.0.2.1/24";
          home-ops = {
            users = {
              media.name = "media";
              qui = {
                name = "qui";
                uid = 3023;
                isSystemUser = true;
              };
            };
            groups = {
              media.name = "media";
              qui = {
                name = "qui";
                gid = 3023;
              };
            };
          };
        };
        users.users.media = {
          isSystemUser = true;
          group = "media";
        };
        users.groups.media = { };
        site.net.mgmt.hosts4.onepassword-connect = [ "192.0.2.22" ];
        site.gatus.groups.media = "Media";
      }
    ];
  };
  inherit (evaluated) config;
  slskd = config.systemd.services.slskd;
  qbittorrent = config.systemd.services.qbittorrent;
  envSetup = config.systemd.services.slskd-env-setup;
  envSetupScript = pkgs.writeShellScript "slskd-env-setup" (
    lib.replaceStrings [ "/run/slskd-env/slskd.env" ] [ "$OUT_ENV" ] envSetup.script
  );
  guardLine = lib.findFirst (lib.hasInfix ''oifname "qbtvpn-br"'') "" (
    lib.splitString "\n" config.networking.nftables.tables.qbtvpn-auth.content
  );
in
assert lib.assertMsg (
  slskd.serviceConfig ? NetworkNamespacePath
  && slskd.serviceConfig.NetworkNamespacePath == qbittorrent.serviceConfig.NetworkNamespacePath
  && lib.elem "${qbittorrent.vpnConfinement.vpnNamespace}.service" slskd.bindsTo
) "slskd must run in qBittorrent's VPN namespace and stop with it";
assert lib.assertMsg (
  lib.elem "nftables.service" slskd.requires && lib.elem "nftables.service" slskd.after
) "slskd must start after the nftables guard on its UI ports";
assert
  lib.hasInfix "5030" guardLine
  && lib.hasInfix "8085" guardLine
  && lib.hasSuffix "counter drop" guardLine;
pkgs.runCommand "home-dl-slskd" { inherit (slskd.serviceConfig) ExecStart; } ''
  slskd_yaml=''${ExecStart##* --config }
  ${pkgs.yq-go}/bin/yq -o json "$slskd_yaml" > slskd.json
  ${pkgs.jq}/bin/jq -e '
    (.soulseek | has("username") | not)
    and (.soulseek | has("password") | not)
  ' slskd.json >/dev/null
  if grep -qiE 'op://|password' "$slskd_yaml"; then
    echo "slskd YAML contains a credential reference" >&2
    exit 1
  fi

  export CREDENTIALS_DIRECTORY=$PWD/creds OUT_ENV=$PWD/slskd.env
  mkdir creds
  printf %s 'user-1' > creds/SLSKD_SLSK_USERNAME
  printf %s 'p@ss word!$x' > creds/SLSKD_SLSK_PASSWORD
  ${envSetupScript}
  printf '%s\n' 'SLSKD_SLSK_PASSWORD=p@ss word!$x' 'SLSKD_SLSK_USERNAME=user-1' | diff - slskd.env

  printf %s 'back\slash' > creds/SLSKD_SLSK_PASSWORD
  rm slskd.env
  if ${envSetupScript} 2>/dev/null; then
    echo "env setup accepted a backslash" >&2
    exit 1
  fi
  test ! -e slskd.env
  touch $out
''
