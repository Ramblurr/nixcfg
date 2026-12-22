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

  place = host: { modules.services.household-swamp.host = lib.mkForce host; };

  ward =
    host:
    (inputs.self.lib.nixcfg.mkGuest "ward" {
      extraModules = [
        {
          repo.secretFiles = {
            global = lib.mkForce ./fixtures/moot-wright/global.nix;
            site = lib.mkForce ./fixtures/immich/site.nix;
            local = lib.mkForce ./fixtures/immich/local.nix;
          };
        }
        (place host)
      ];
    }).config;

  debord =
    host:
    (inputs.nixpkgs.lib.nixosSystem {
      specialArgs = { inherit inputs; };
      modules = [
        ./lib/debord-household-swamp.nix
        (place host)
        {
          nixpkgs.pkgs = pkgs;
          boot.loader.grub.enable = false;
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          system.stateVersion = "26.05";
        }
      ];
    }).config;

  units = cfg: builtins.filter (unit: cfg.systemd.services ? ${unit}) swampUnits;
  loads =
    cfg: unit:
    lib.sort lib.lessThan (
      lib.toList (cfg.systemd.services.${unit}.serviceConfig.LoadCredential or [ ])
    );
  shareFiles =
    cfg:
    map (entry: lib.last (lib.splitString "/" entry)) (
      lib.filter (lib.hasInfix "/run/host-secrets/") (lib.concatMap (loads cfg) swampUnits)
    );
  wardShare = cfg: cfg.modules.services.onepassword-systemd-credentials.microvmSecrets.ward;
  connectTokenLoads =
    cfg:
    lib.filter (lib.hasPrefix "household-swamp-op-connect-token:") (loads cfg "microvm-secrets-ward");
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
  server = w.systemd.services.household-swamp.serviceConfig;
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
    ++ lib.optional (lib.any (lib.hasPrefix "household-swamp") (builtins.attrNames (wardShare atDebord.debord))) "debord fills Swamp files into ward's share before the move"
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
      lib.filterAttrs (
        name: _: lib.hasPrefix "household-swamp" name || lib.hasPrefix "moot-lan-swamp" name
      ) (wardShare atWard.debord) != {
        household-swamp-swamp-api-key = "op://home-ops-prod/household-swamp/swamp-api-key";
        household-swamp-install-swamp-api-key = "op://home-ops-prod/household-swamp/swamp-api-key";
        household-swamp-sync-forgejo-token = "op://home-ops-prod/household-swamp/forgejo-token";
        household-swamp-op-connect-token = connectToken;
        moot-lan-swamp-ts-authkey = "op://home-ops-prod/moot-swamp/auth-key";
      }
    ) "debord fills ward's share with other sources than the units use on debord"
    ++ lib.optional (
      !(lib.elem "op-connect-token:${connectToken}" (loads atDebord.debord "household-swamp"))
    ) "the server on debord does not load its Connect token file as before"
    ++ lib.optional (
      connectTokenLoads atWard.debord != [ "household-swamp-op-connect-token:${connectToken}" ]
    ) "debord does not copy the server's Connect token file, and only that, into ward's share"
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
              "op-connect-token:/run/host-secrets/household-swamp-op-connect-token"
              "swamp-api-key:/run/host-secrets/household-swamp-swamp-api-key"
            ];
            household-swamp-sync = [ "forgejo-token:/run/host-secrets/household-swamp-sync-forgejo-token" ];
            household-swamp-install = [
              "swamp-api-key:/run/host-secrets/household-swamp-install-swamp-api-key"
            ];
            moot-lan-swamp = [ "ts-authkey:/run/host-secrets/moot-lan-swamp-ts-authkey" ];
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
    ) "Swamp's slice has no memory cap";
in
if failures == [ ] then
  pkgs.runCommand "household-swamp-placement" { } "touch $out"
else
  throw "household-swamp-placement:\n  ${lib.concatStringsSep "\n  " failures}"
