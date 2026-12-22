{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.microvm-guest.mootViewerGate;
  ipv4 = import ../../lib/ipv4.nix { inherit lib; };
  helper = import ../../lib/moot-viewer-gate.nix { inherit lib; };

  enabledMembers = lib.optionals cfg.enable (
    lib.filter (member: member.enable) (lib.attrValues cfg.members)
  );

  duplicates = list: lib.filter (x: lib.count (y: y == x) list > 1) (lib.unique list);

  duplicatePorts = duplicates (map (member: member.viewerPort) enabledMembers);
  duplicateUids = duplicates (map (member: member.uid) enabledMembers);
  duplicateNames = duplicates (map (member: member.name) enabledMembers);
  duplicateHosts = duplicates (map (member: member.viewerHost) enabledMembers);
  duplicateSockets = duplicates (map (member: member.socketPath) enabledMembers);

  memberErrors = lib.concatMap (
    member:
    helper.validateMember {
      inherit (cfg) tapHostAddress guestAddress;
      inherit member;
    }
  ) enabledMembers;

  failures =
    lib.optionals (enabledMembers != [ ]) (
      lib.optional (duplicatePorts != [ ])
        "modules.microvm-guest.mootViewerGate: duplicate viewerPort values: ${
          lib.concatMapStringsSep ", " toString duplicatePorts
        }"
      ++
        lib.optional (duplicateUids != [ ])
          "modules.microvm-guest.mootViewerGate: duplicate uid values: ${
            lib.concatMapStringsSep ", " toString duplicateUids
          }"
      ++
        lib.optional (duplicateNames != [ ])
          "modules.microvm-guest.mootViewerGate: duplicate member names: ${lib.concatStringsSep ", " duplicateNames}"
      ++
        lib.optional (duplicateHosts != [ ])
          "modules.microvm-guest.mootViewerGate: duplicate viewerHost values: ${lib.concatStringsSep ", " duplicateHosts}"
      ++
        lib.optional (duplicateSockets != [ ])
          "modules.microvm-guest.mootViewerGate: duplicate socketPath values: ${lib.concatStringsSep ", " duplicateSockets}"
    )
    ++ memberErrors;

  memberSubmodule = lib.types.submodule (
    { name, config, ... }:
    {
      options = {
        enable = lib.mkEnableOption "authenticated browser viewer gate for this member";

        id = lib.mkOption {
          type = lib.types.strMatching "[a-z][a-z0-9-]*";
          default = name;
          defaultText = lib.literalExpression "<name>";
          description = "Member identifier matching config/moot-members.nix.";
        };

        name = lib.mkOption {
          type = lib.types.strMatching "[a-z][a-z0-9-]{0,31}";
          default = "wright-${config.id}";
          defaultText = lib.literalExpression ''"wright-''${id}"'';
          description = "Existing member wright Unix user and group.";
        };

        uid = lib.mkOption {
          type = lib.types.ints.between 1000 59999;
          description = "Existing member wright Unix UID and GID.";
        };

        viewerPort = lib.mkOption {
          type = lib.types.port;
          description = "Guest backend TCP port for this member's viewer gate (3981 + slot, equal to splitterPort + 100).";
        };

        ownerLogin = lib.mkOption {
          type = lib.types.str;
          description = "Owning untagged Tailscale login matched against Tailscale-User-Login from ts-plug WhoIs.";
        };

        viewerHost = lib.mkOption {
          type = lib.types.str;
          default = helper.viewerHostFor {
            inherit (config) name;
            inherit (cfg) tailnet;
          };
          defaultText = lib.literalExpression ''"''${name}-browser.''${tailnet}"'';
          description = "Canonical lowercase HTTPS viewer hostname for this member.";
        };

        socketPath = lib.mkOption {
          type = lib.types.str;
          default = helper.socketPathFor config.uid;
          defaultText = lib.literalExpression ''"/run/user/''${toString uid}/mycroft-browser/selkies.sock"'';
          description = "Owner-only Selkies UNIX socket path under the member's 0700 runtime directory.";
        };
      };
    }
  );
in
{
  options.modules.microvm-guest.mootViewerGate = {
    enable = lib.mkEnableOption "guest authenticated browser viewer gates for enabled member wrights";

    tapHostAddress = lib.mkOption {
      inherit (ipv4) type;
      default = "10.77.0.1";
      description = "Host tap IPv4 address of the member ts-plug proxy; the only peer IP the gate accepts.";
    };

    guestAddress = lib.mkOption {
      inherit (ipv4) type;
      default = "10.77.0.2";
      description = "Guest IPv4 address the socket-activated viewer gates listen on.";
    };

    tailnet = lib.mkOption {
      type = lib.types.str;
      default = "";
      description = "Tailnet DNS suffix used to derive default per-member viewerHost values.";
    };

    caddyPackage = lib.mkOption {
      type = lib.types.package;
      default = pkgs.caddy;
      defaultText = lib.literalExpression "pkgs.caddy";
      description = "Caddy package used to validate and run per-member viewer gates.";
    };

    manageNftables = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Install an inet nftables table restricting guest loopback access to each enabled viewerPort to the owning UID.";
    };

    members = lib.mkOption {
      type = lib.types.attrsOf memberSubmodule;
      default = { };
      description = "Per-member viewer gate definitions, keyed by member id. Each member stays disabled until explicitly enabled.";
    };

    enabledMembers = lib.mkOption {
      type = lib.types.listOf lib.types.attrs;
      readOnly = true;
      internal = true;
      default = enabledMembers;
      description = "Enabled member viewer gate configurations.";
    };

    ingressPorts = lib.mkOption {
      type = lib.types.listOf lib.types.port;
      readOnly = true;
      internal = true;
      default = map (member: member.viewerPort) enabledMembers;
      description = "Guest TCP ingress ports required by enabled viewer gates.";
    };

    memberViewerOrigins = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      readOnly = true;
      internal = true;
      default = lib.listToAttrs (
        map (member: lib.nameValuePair member.id "https://${member.viewerHost}") enabledMembers
      );
      description = "Canonical viewer origins (https://<viewerHost>, lowercase, no port, no trailing slash) keyed by enabled member id, for wiring Selkies --allowed-origins or SELKIES_ALLOWED_ORIGINS.";
    };

    memberViewerUrls = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      readOnly = true;
      internal = true;
      default = lib.listToAttrs (
        map (member: lib.nameValuePair member.id "https://${member.viewerHost}/") enabledMembers
      );
      description = "Canonical viewer URLs (with trailing slash) keyed by enabled member id, for wiring MYCROFT_BROWSER_VIEWER_URL. Do not pass these to Selkies --allowed-origins; use memberViewerOrigins instead.";
    };
  };

  config = lib.mkMerge [
    {
      assertions = map (message: {
        assertion = false;
        inherit message;
      }) failures;
    }
    (lib.mkIf (enabledMembers != [ ]) {
      systemd = lib.mkMerge (
        map (
          member:
          helper.mkSystemdUnits {
            inherit pkgs;
            inherit (cfg) caddyPackage tapHostAddress guestAddress;
            inherit member;
          }
        ) enabledMembers
      );

      networking.nftables = lib.mkIf cfg.manageNftables {
        enable = true;
        tables.moot-viewer-gate = {
          family = "inet";
          content = helper.mkLoopbackFirewallTable enabledMembers;
        };
      };
    })
  ];
}
