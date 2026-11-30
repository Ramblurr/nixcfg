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
  envSetup = config.systemd.services.slskd-env-setup;
  envSetupScript = pkgs.writeShellScript "slskd-env-setup" (
    lib.replaceStrings [ "/run/slskd-env/slskd.env" ] [ "$OUT_ENV" ] envSetup.script
  );
  guardLine = lib.findFirst (lib.hasInfix ''oifname "qbtvpn-br"'') "" (
    lib.splitString "\n" config.networking.nftables.tables.qbtvpn-auth.content
  );
  inbox = config.fileSystems."/mnt/mali/fast/downloads/music/inbox";
  credentialProvider = config.modules.services.onepassword-systemd-credentials;
  nfsMounts = [
    "mnt-mali-tank2-media.mount"
    "mnt-mali-fast-downloads-music-inbox.mount"
  ];
in
assert slskd.serviceConfig.NetworkNamespacePath == "/run/netns/qbtvpn";
assert lib.elem "qbtvpn.service" slskd.bindsTo;
assert
  lib.sort (a: b: a.from < b.from) config.vpnNamespaces.qbtvpn.portMappings == [
    {
      from = 5030;
      protocol = "tcp";
      to = 5030;
    }
    {
      from = 8085;
      protocol = "tcp";
      to = 8085;
    }
  ];
assert
  config.modules.services.caddy.protectedRoutes.slskd == {
    publicHost = "slskd.example.test";
    upstream = "http://192.168.15.1:5030";
    healthCheckPath = "/health";
  };
assert !(config.modules.services.caddy.routes ? slskd);
assert builtins.any (
  endpoint: endpoint.url == "https://slskd.example.test/_health/gatus"
) config.site.gatus.endpoints;
assert lib.all (mount: lib.elem mount slskd.after && lib.elem mount slskd.bindsTo) nfsMounts;
assert inbox.device == "192.0.2.1:/mnt/fast/downloads/music/inbox" && inbox.fsType == "nfs";
assert slskd.serviceConfig.User == "media" && slskd.serviceConfig.Group == "media";
assert slskd.serviceConfig.UMask == "0007";
assert slskd.serviceConfig.BindPaths == [ "/var/lib/private/home-dl/slskd:/var/lib/slskd" ];
assert lib.elem "d /var/lib/private/home-dl/slskd 0770 media media" config.systemd.tmpfiles.rules;
assert lib.elem "d /mnt/downloads/soulseek 0770 media media" config.systemd.tmpfiles.rules;
assert lib.elem "d /mnt/downloads/soulseek/incomplete 0770 media media"
  config.systemd.tmpfiles.rules;
assert slskd.serviceConfig.EnvironmentFile == "/run/slskd-env/slskd.env";
assert
  slskd.vpnConfinement.vpnNamespace
  == config.systemd.services.qbittorrent.vpnConfinement.vpnNamespace;
assert lib.elem "slskd.service" envSetup.before && lib.elem "slskd.service" envSetup.wantedBy;
assert lib.elem "slskd-env-setup.service" slskd.partOf;
assert !(lib.elem "slskd-env-setup.service" slskd.requires);
assert slskd.serviceConfig.RestartSec == "30s";
assert lib.elem "nftables.service" slskd.requires && lib.elem "nftables.service" slskd.after;
assert
  lib.hasInfix "5030" guardLine
  && lib.hasInfix "8085" guardLine
  && lib.hasSuffix "counter drop" guardLine;
assert
  credentialProvider.consumers.slskd-env-setup == {
    SLSKD_SLSK_USERNAME = "op://home-ops-prod/slskd/soulseek-username";
    SLSKD_SLSK_PASSWORD = "op://home-ops-prod/slskd/soulseek-password";
  };
pkgs.runCommand "home-dl-slskd" { inherit (slskd.serviceConfig) ExecStart; } ''
  slskd_yaml=''${ExecStart##* --config }
  ${pkgs.yq-go}/bin/yq -o json "$slskd_yaml" > slskd.json
  ${pkgs.jq}/bin/jq -e '
    .web.authentication.disabled == true
    and .shares.directories == [ "/mnt/mali/tank2/media/music/other" ]
    and .directories.incomplete == "/mnt/downloads/soulseek/incomplete"
    and .directories.downloads == "/mnt/mali/fast/downloads/music/inbox"
    and (.soulseek | has("username") | not)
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
