{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  swampUnits = [
    "household-swamp"
    "household-swamp-sync"
    "household-swamp-install"
    "household-swamp-activate@"
    "moot-lan-swamp"
    "moot-swamp-proxy"
  ];
  connectToken = "/persist/etc/op-connect-token-household-swamp";
  optional = "/run/optional-host-secrets";
  swampFile = name: lib.hasPrefix "household-swamp" name || lib.hasPrefix "moot-lan-swamp" name;

  placement = (import ../config/household-swamp.nix).host;
  place = host: { modules.services.household-swamp.host = lib.mkForce host; };

  wardWith =
    modules:
    inputs.self.lib.nixcfg.mkGuest "ward" {
      extraModules = [
        {
          repo.secretFiles = {
            global = lib.mkForce ./fixtures/moot-wright/global.nix;
            site = lib.mkForce ./fixtures/household-swamp/site.nix;
            local = lib.mkForce ./fixtures/immich/local.nix;
          };
        }
      ]
      ++ modules;
    };
  ward = host: (wardWith [ (place host) ]).config;

  debordWith =
    modules:
    inputs.nixpkgs.lib.nixosSystem {
      specialArgs = { inherit inputs; };
      modules = [
        ./lib/debord-household-swamp.nix
        {
          nixpkgs.pkgs = pkgs;
          boot.loader.grub.enable = false;
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          system.stateVersion = "26.05";
        }
      ]
      ++ modules;
    };
  debord = host: (debordWith [ (place host) ]).config;
  placesItself =
    system:
    system.options.modules.services.household-swamp.host.highestPrio != (lib.mkOptionDefault null)
    .priority
    || system.config.modules.services.household-swamp.host != placement;
  pairs = map (endpoint: "${endpoint.address}:${toString endpoint.port}");
  laserPrinter = "10.9.5.1:631";

  units = cfg: builtins.filter (unit: cfg.systemd.services ? ${unit}) swampUnits;
  loads =
    cfg: unit:
    lib.sort lib.lessThan (
      lib.toList (cfg.systemd.services.${unit}.serviceConfig.LoadCredential or [ ])
    );
  shareFiles =
    cfg:
    map (entry: lib.last (lib.splitString "/" entry)) (
      lib.filter (lib.hasInfix "${optional}/") (lib.concatMap (loads cfg) swampUnits)
    );
  credentials = cfg: cfg.modules.services.onepassword-systemd-credentials;
  wardShare = cfg: (credentials cfg).microvmOptionalSecrets.ward or { };
  wardRequired = cfg: (credentials cfg).microvmSecrets.ward;
  connectTokenLoads = cfg: loads cfg "microvm-secret-ward-household-swamp-op-connect-token";
  optionalShare = cfg: cfg.modules.microvm-guest.optionalHostSecrets.enable;
  lanGuard = cfg: cfg.networking.nftables.tables ? household-swamp;
  persisted = cfg: lib.concatMap (p: p.directories) (builtins.attrValues cfg.environment.persistence);

  atDebord = {
    ward = ward "debord";
    debord = debord "debord";
  };
  atWard = {
    ward = ward "ward";
    debord = debord "ward";
  };
  w = atWard.ward;
  wardConnectors =
    (wardWith [
      (place "ward")
      {
        modules.services.ts-broker.connectors.enable = true;
        modules.services.ts-egress.connector.enable = true;
        modules.services.household-swamp.connectors.enable = true;
      }
    ]).config;
  failedAssertions =
    modules: map (a: a.message) (lib.filter (a: !a.assertion) (wardWith modules).config.assertions);
  swampBadNoGroups = failedAssertions [
    (place "ward")
    {
      modules.services.household-swamp.connectors = {
        enable = true;
        brokerGroup = null;
        egressGroup = null;
      };
    }
  ];
  swampBadDupGroups = failedAssertions [
    (place "ward")
    {
      modules.services.household-swamp.connectors = {
        enable = true;
        brokerGroup = "ts-broker-connector";
        egressGroup = "ts-broker-connector";
      };
    }
  ];
  swampBadReservedGroup = failedAssertions [
    (place "ward")
    {
      modules.services.household-swamp.connectors = {
        enable = true;
        brokerGroup = "ts-broker-authorize";
      };
    }
  ];
  server = w.systemd.services.household-swamp.serviceConfig;
  connServer = wardConnectors.systemd.services.household-swamp.serviceConfig;
  connEgress = wardConnectors.systemd.services.ts-egress.serviceConfig;
  connBroker = wardConnectors.systemd.services.ts-broker.serviceConfig;
  inSlice = unit: (w.systemd.services.${unit}.serviceConfig.Slice or null) == "household-swamp.slice";

  failures =
    lib.concatMap
      (
        { name, placed }:
        lib.optional (
          lib.intersectLists (units placed.ward) (units placed.debord) != [ ]
        ) "${name}: a unit runs on both hosts"
        ++ lib.optional (
          lib.sort lib.lessThan (units placed.ward ++ units placed.debord) != lib.sort lib.lessThan swampUnits
        ) "${name}: the units are not all on exactly one host"
      )
      [
        {
          name = "at debord";
          placed = atDebord;
        }
        {
          name = "at ward";
          placed = atWard;
        }
      ]
    ++ lib.optional (units atDebord.ward != [ ]) "ward runs Swamp units while debord holds them"
    ++ lib.optional (
      (credentials atDebord.debord).microvmOptionalSecrets != { }
      || lib.any swampFile (builtins.attrNames (wardRequired atDebord.debord))
    ) "debord fills Swamp files into a ward share before the move"
    ++ lib.optional (optionalShare atDebord.ward) "ward mounts the optional share before the move"
    ++ lib.optional (!optionalShare atWard.ward) "ward does not mount the optional share after the move"
    ++ lib.optional (lib.any swampFile (builtins.attrNames (wardRequired atWard.debord))) "a Swamp file rides ward's required share, so its failure would stop ward"
    ++ lib.optional (
      !(atDebord.debord.users.users ? household-swamp)
    ) "debord lost the household-swamp user"
    ++ lib.optional (
      atWard.debord.users.users ? household-swamp
    ) "debord keeps the household-swamp user after the move"
    ++ lib.optional (
      !(atWard.debord.systemd.services ? household-hindsight)
    ) "debord lost household-hindsight"
    ++ lib.optional (
      lib.subtractLists (builtins.attrNames (wardShare atWard.debord)) (shareFiles w) != [ ]
    ) "ward loads share files debord does not fill: ${toString (shareFiles w)}"
    ++ lib.optional (
      wardShare atWard.debord != {
        household-swamp-swamp-api-key = "op://home-ops-prod/household-swamp/swamp-api-key";
        household-swamp-install-swamp-api-key = "op://home-ops-prod/household-swamp/swamp-api-key";
        household-swamp-sync-forgejo-token = "op://home-ops-prod/household-swamp/forgejo-token";
        household-swamp-op-connect-token = connectToken;
        moot-lan-swamp-ts-authkey = "op://home-ops-prod/moot-swamp/auth-key";
      }
    ) "debord fills ward's optional share with other sources than the units use on debord"
    ++ lib.optional (
      !(lib.elem "op-connect-token:${connectToken}" (loads atDebord.debord "household-swamp"))
    ) "the server on debord does not load its Connect token file as before"
    ++ lib.optional (
      connectTokenLoads atWard.debord != [ "household-swamp-op-connect-token:${connectToken}" ]
    ) "debord does not copy the server's Connect token file, and only that, into ward's optional share"
    ++
      lib.optional
        (
          lib.genAttrs [
            "household-swamp"
            "household-swamp-sync"
            "household-swamp-install"
            "moot-lan-swamp"
            "moot-swamp-proxy"
          ] (loads w) != {
            household-swamp = [
              "op-connect-token:${optional}/household-swamp-op-connect-token"
              "swamp-api-key:${optional}/household-swamp-swamp-api-key"
            ];
            household-swamp-sync = [ "forgejo-token:${optional}/household-swamp-sync-forgejo-token" ];
            household-swamp-install = [
              "swamp-api-key:${optional}/household-swamp-install-swamp-api-key"
            ];
            moot-lan-swamp = [ "ts-authkey:${optional}/moot-lan-swamp-ts-authkey" ];
            moot-swamp-proxy = [
              "token-casey:/var/lib/household-swamp-secrets/token-casey"
              "token-viki:/var/lib/household-swamp-secrets/token-viki"
            ];
          }
        )
        "a ward unit loads another unit's credential: ${builtins.toJSON (lib.genAttrs swampUnits (loads w))}"
    ++ lib.optional (lib.any (lib.hasInfix "swamp") (
      lib.concatMap (loads w) [
        "ts-egress"
        "ts-broker"
        "cliproxy-api"
      ]
    )) "a Moot service on ward loads a Swamp credential"
    ++ lib.optional (
      persisted w != [ ]
    ) "ward declares /persist directories, which would hide its /var/lib"
    ++ lib.optional (lib.any (fs: lib.hasPrefix "/persist" (fs.device or "")) (
      builtins.attrValues w.fileSystems
    )) "ward bind-mounts from /persist"
    ++ lib.optional (
      !(lib.elem "d /var/lib/household-swamp-secrets 0700 root root -" w.systemd.tmpfiles.rules)
    ) "the server tokens are not in a root-only directory under /var/lib"
    ++ lib.optional (
      w.modules.services.mootLanFronts.swamp.peerHTTPS.peer != "moot-hindsight.example.ts.net"
    ) "the front does not open the peer socket to moot-hindsight"
    ++ lib.optional (
      server.SupplementaryGroups != [ "household-swamp-memory" ]
    ) "the server is not the only memory group member"
    ++ lib.optional (
      w.modules.services.household-swamp.connectors.enable
      || w.modules.services.ts-broker.connectors.enable
      || w.modules.services.ts-egress.connector.enable
    ) "ward enables connector unit wiring by default without opt-in"
    ++ lib.optional (
      (w.systemd.services.ts-egress.serviceConfig.SupplementaryGroups or [ ]) != [ "ts-broker-clients" ]
    ) "ts-egress joins extra groups without connector opt-in"
    ++ lib.optional (
      w.users.groups ? ts-broker-connector
      || w.users.groups ? ts-broker-authorize
      || w.users.groups ? ts-egress-connector
    ) "connector groups exist on ward without opt-in"
    ++ lib.optional (
      connServer.SupplementaryGroups != [
        "household-swamp-memory"
        "ts-broker-connector"
        "ts-egress-connector"
      ]
    ) "opted-in household-swamp.service lacks exact memory and connector SupplementaryGroups"
    ++ lib.optional (lib.any
      (unit: wardConnectors.systemd.services.${unit}.serviceConfig ? SupplementaryGroups)
      [
        "household-swamp-sync"
        "household-swamp-install"
        "household-swamp-activate@"
        "moot-lan-swamp"
        "moot-swamp-proxy"
      ]
    ) "a non-server Swamp unit joins a group when connectors are opted in"
    ++ lib.optional (
      connEgress.User != "ts-egress"
      || connEgress.Group != "ts-egress"
      || (connEgress.DynamicUser or false)
      ||
        connEgress.SupplementaryGroups != [
          "ts-broker-clients"
          "ts-broker-authorize"
        ]
    ) "opted-in ts-egress.service lacks static user or exact SupplementaryGroups"
    ++ lib.optional (
      connBroker.User != "ts-broker"
      || connBroker.Group != "ts-broker-clients"
      || (connBroker ? SupplementaryGroups)
      || lib.hasInfix "rm" connBroker.ExecStartPre
    ) "opted-in ts-broker.service has unexpected groups or rm in ExecStartPre"
    ++ lib.optional (lib.any (g: (wardConnectors.users.groups.${g}.members or [ ]) != [ ]) [
      "ts-broker-clients"
      "ts-broker-connector"
      "ts-broker-authorize"
      "ts-egress-connector"
    ]) "a connector group has static /etc/group members instead of unit-scoped SupplementaryGroups"
    ++ lib.optional (
      (wardConnectors.users.users.household-swamp.extraGroups or [ ]) != [ ]
      || (wardConnectors.users.users.household-swamp-sync.extraGroups or [ ]) != [ "household-swamp" ]
      || (wardConnectors.users.users.ts-egress.extraGroups or [ ]) != [ ]
    ) "a connector client user has unexpected extraGroups"
    ++ lib.optional (
      !(lib.elem "modules.services.household-swamp.connectors.enable requires at least one of brokerGroup or egressGroup." swampBadNoGroups)
    ) "household-swamp connectors accepted both groups null"
    ++ lib.optional (
      !(lib.elem "modules.services.household-swamp.connectors brokerGroup and egressGroup must be distinct." swampBadDupGroups)
    ) "household-swamp connectors accepted duplicate groups"
    ++ lib.optional (
      !(lib.elem "modules.services.household-swamp.connectors groups must be dedicated connector groups." swampBadReservedGroup)
    ) "household-swamp connectors accepted reserved group ts-broker-authorize"
    ++ lib.optional (lib.any (unit: w.systemd.services.${unit}.serviceConfig ? SupplementaryGroups) [
      "household-swamp-sync"
      "household-swamp-install"
      "household-swamp-activate@"
    ]) "a unit other than the server joins a group"
    ++ lib.optional (
      !(lib.elem "/run/moot-lan-swamp-peer:/run/household-hindsight" server.BindReadOnlyPaths)
    ) "the server does not see the peer socket where the definitions expect household memory"
    ++ lib.optional (
      !(lib.all inSlice [
        "household-swamp"
        "household-swamp-sync"
        "household-swamp-install"
        "household-swamp-activate@"
      ])
    ) "a Swamp unit runs outside household-swamp.slice"
    ++ lib.optional (lib.any inSlice [
      "ts-egress"
      "ts-broker"
      "cliproxy-api"
      "moot-lan-swamp"
      "moot-swamp-proxy"
    ]) "a Moot service shares Swamp's slice"
    ++ lib.optional (
      !(w.systemd.slices.household-swamp.sliceConfig ? MemoryMax)
    ) "Swamp's slice has no memory cap"
    ++ lib.optional (lanGuard atDebord.ward) "ward guards Swamp's LAN endpoints while debord holds them"
    ++ lib.optional (
      lanGuard atDebord.debord || lanGuard atWard.debord
    ) "debord carries Swamp's LAN guard"
    ++ lib.optional (!(lanGuard w)) "ward does not guard Swamp's LAN endpoints"
    ++ lib.optional (
      (w.systemd.services.household-swamp-install.serviceConfig.IPAddressDeny or [ ]) == [ ]
    ) "the installer may reach private addresses"
    ++ lib.optional (
      !(lib.elem laserPrinter (pairs w.modules.services.household-swamp.lan.server))
    ) "the server does not reach the laser printer"
    ++ lib.optional (lib.elem laserPrinter (pairs w.modules.services.household-swamp.lan.sync)) "sync reaches the laser printer"
    ++ lib.optional (lib.any placesItself [
      (wardWith [ ])
      (debordWith [ ])
    ]) "a machine places the server itself instead of reading config/household-swamp.nix";
in
if failures == [ ] then
  pkgs.runCommand "household-swamp-placement" { } "touch $out"
else
  throw "household-swamp-placement:\n  ${lib.concatStringsSep "\n  " failures}"
