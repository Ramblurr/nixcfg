{ inputs, pkgs }:
let
  lib = inputs.nixpkgs.lib;
  syntheticDefinitions = [
    {
      id = "11111111-2222-4333-8444-555555555555";
      name = "google-calendar-alice";
      member = "alice";
    }
    {
      id = "22222222-3333-4444-8555-666666666666";
      name = "google-calendar-bob";
      member = "bob";
    }
  ];
  evaluate =
    extra:
    lib.nixosSystem {
      modules = [
        ../modules/motd.nix
        ../modules/services/ts-broker.nix
        {
          nixpkgs.pkgs = pkgs;
          system.stateVersion = "26.05";
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          modules.services.ts-broker = {
            enable = true;
            members = {
              "alice@example" = "alice";
              "bob@example" = "bob";
            };
            admins = [ "alice" ];
          };
        }
        extra
      ];
    };
  failedAssertions =
    system: map (a: a.message) (lib.filter (a: !a.assertion) system.config.assertions);

  minimal = evaluate { };
  withOnepassword = evaluate {
    modules.services.ts-broker.onepassword.url = "https://op-connect.example.ts.net";
  };
  withConnectors = evaluate {
    modules.services.ts-broker = {
      definitions = syntheticDefinitions;
      onepassword.url = "https://op-connect.example.ts.net";
      connectors = {
        enable = true;
        google.origin = "https://moot-broker.example.ts.net";
        discovery.swampUrl = "http://127.0.0.1:3414";
      };
    };
  };
  withConsent = evaluate {
    modules.services.ts-broker = {
      definitions = syntheticDefinitions;
      connectors = {
        enable = true;
        google = {
          origin = "https://moot-broker.example.ts.net";
          consent = true;
        };
      };
    };
  };
  socketsOnly = evaluate {
    modules.services.ts-broker = {
      definitions = syntheticDefinitions;
      connectors.enable = true;
    };
  };

  badAdmin = evaluate {
    modules.services.ts-broker.admins = [ "carol" ];
  };
  badDefMember = evaluate {
    modules.services.ts-broker.definitions = [
      {
        id = "11111111-2222-4333-8444-555555555555";
        name = "google-calendar-carol";
        member = "carol";
      }
    ];
  };
  dupDefId = evaluate {
    modules.services.ts-broker.definitions = [
      {
        id = "11111111-2222-4333-8444-555555555555";
        name = "google-calendar-alice";
        member = "alice";
      }
      {
        id = "11111111-2222-4333-8444-555555555555";
        name = "google-calendar-bob";
        member = "bob";
      }
    ];
  };
  dupDefName = evaluate {
    modules.services.ts-broker.definitions = [
      {
        id = "11111111-2222-4333-8444-555555555555";
        name = "google-calendar-alice";
        member = "alice";
      }
      {
        id = "22222222-3333-4444-8555-666666666666";
        name = "google-calendar-alice";
        member = "bob";
      }
    ];
  };
  badConnectorDir = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      connector.socket = "/run/connector.sock";
      setup.socket = "/run/setup.sock";
    };
  };
  connectorInsideBrokerDir = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      connector.socket = "/run/ts-broker/connector.sock";
      setup.socket = "/run/ts-broker/setup.sock";
    };
  };
  setupDifferentDir = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      setup.socket = "/run/ts-broker-setup/setup.sock";
    };
  };
  setupSameSocket = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      setup.socket = "/run/ts-broker-connector/connector.sock";
    };
  };
  authorizeSharesConnectorDir = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      authorize.socket = "/run/ts-broker-connector/authorize.sock";
    };
  };
  connectorGroupIsClients = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      connector.group = "ts-broker-clients";
    };
  };
  connectorGroupIsPeerUser = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      connector.group = "household-swamp";
    };
  };
  authorizeGroupIsPeerUser = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      authorize.group = "ts-egress";
    };
  };
  sharedConnectorAuthGroup = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      authorize.group = "ts-broker-connector";
    };
  };
  samePeerUser = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      authorize.peerUser = "household-swamp";
    };
  };
  badPeerUser = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      connector.peerUser = "ts-broker";
    };
  };
  consentWithoutOrigin = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      google.consent = true;
    };
  };
  discoveryWithoutSetup = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      setup.enable = false;
      discovery.swampUrl = "http://127.0.0.1:3414";
    };
  };
  sharedCredentialFiles = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      google = {
        origin = "https://moot-broker.example.ts.net";
        clientFile = "/run/optional-host-secrets/shared";
      };
      discovery = {
        swampUrl = "http://127.0.0.1:3414";
        tokenFile = "/run/optional-host-secrets/shared";
      };
    };
  };
  sharedWithConnectToken = evaluate {
    modules.services.ts-broker = {
      onepassword.url = "https://op-connect.example.ts.net";
      connectors = {
        enable = true;
        google = {
          origin = "https://moot-broker.example.ts.net";
          clientFile = "/run/host-secrets/ts-broker-op-connect-token";
        };
      };
    };
  };

  storeGoogleFile = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      google = {
        origin = "https://moot-broker.example.ts.net";
        clientFile = "${../config/moot-broker-members.nix}";
      };
    };
  };
  storeDiscoveryFile = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      discovery = {
        swampUrl = "http://127.0.0.1:3414";
        tokenFile = "${../config/moot-broker-members.nix}";
      };
    };
  };
  nonHttpsOrigin = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      google.origin = "http://moot-broker.example.ts.net";
    };
  };
  nonLoopbackSwampUrl = evaluate {
    modules.services.ts-broker.connectors = {
      enable = true;
      discovery.swampUrl = "http://192.0.2.10:3414";
    };
  };

  minimalUnit = minimal.config.systemd.services.ts-broker;
  opUnit = withOnepassword.config.systemd.services.ts-broker;
  connUnit = withConnectors.config.systemd.services.ts-broker;
  consentUnit = withConsent.config.systemd.services.ts-broker;
  socketsUnit = socketsOnly.config.systemd.services.ts-broker;
in
assert failedAssertions minimal == [ ];
assert failedAssertions withOnepassword == [ ];
assert failedAssertions withConnectors == [ ];
assert failedAssertions withConsent == [ ];
assert failedAssertions socketsOnly == [ ];

assert
  failedAssertions badAdmin == [
    "modules.services.ts-broker.admins must name member IDs from modules.services.ts-broker.members."
  ];
assert
  failedAssertions badDefMember == [
    "modules.services.ts-broker.definitions must name member IDs from modules.services.ts-broker.members."
  ];
assert
  failedAssertions dupDefId == [
    "modules.services.ts-broker.definitions must have unique IDs."
  ];
assert
  failedAssertions dupDefName == [
    "modules.services.ts-broker.definitions must have unique names."
  ];
assert lib.elem
  "modules.services.ts-broker.connectors.connector.socket must live in a dedicated directory under /run outside /run/ts-broker."
  (failedAssertions badConnectorDir);
assert lib.elem
  "modules.services.ts-broker.connectors.connector.socket must live in a dedicated directory under /run outside /run/ts-broker."
  (failedAssertions connectorInsideBrokerDir);
assert
  failedAssertions setupDifferentDir == [
    "modules.services.ts-broker.connectors.setup.socket must share the connector socket directory with a distinct filename."
  ];
assert
  failedAssertions setupSameSocket == [
    "modules.services.ts-broker.connectors.setup.socket must share the connector socket directory with a distinct filename."
  ];
assert
  failedAssertions authorizeSharesConnectorDir == [
    "modules.services.ts-broker.connectors connector and authorize sockets must live in distinct directories."
  ];
assert
  failedAssertions connectorGroupIsClients == [
    "modules.services.ts-broker.connectors.connector.group must be a dedicated group distinct from ts-broker, socketGroup, and its peer user."
  ];
assert
  failedAssertions connectorGroupIsPeerUser == [
    "modules.services.ts-broker.connectors.connector.group must be a dedicated group distinct from ts-broker, socketGroup, and its peer user."
  ];
assert
  failedAssertions authorizeGroupIsPeerUser == [
    "modules.services.ts-broker.connectors.authorize.group must be a dedicated group distinct from ts-broker, socketGroup, and its peer user."
  ];
assert
  failedAssertions sharedConnectorAuthGroup == [
    "modules.services.ts-broker.connectors connector and authorize groups must be distinct."
  ];
assert lib.elem
  "modules.services.ts-broker.connectors connector and authorize peer users must be distinct."
  (failedAssertions samePeerUser);
assert
  failedAssertions badPeerUser == [
    "modules.services.ts-broker.connectors.connector.peerUser must name a dedicated client user, not ts-broker or root."
  ];
assert
  failedAssertions consentWithoutOrigin == [
    "modules.services.ts-broker.connectors.google.consent requires connectors.google.origin."
  ];
assert
  failedAssertions discoveryWithoutSetup == [
    "modules.services.ts-broker.connectors.discovery.swampUrl requires connectors.setup.enable."
  ];
assert
  failedAssertions sharedCredentialFiles == [
    "modules.services.ts-broker credential source files must be distinct."
  ];
assert
  failedAssertions sharedWithConnectToken == [
    "modules.services.ts-broker credential source files must be distinct."
  ];
assert
  !(builtins.tryEval storeGoogleFile.config.modules.services.ts-broker.connectors.google.clientFile)
  .success;
assert
  !(builtins.tryEval storeDiscoveryFile.config.modules.services.ts-broker.connectors.discovery.tokenFile)
  .success;
assert
  !(builtins.tryEval nonHttpsOrigin.config.modules.services.ts-broker.connectors.google.origin)
  .success;
assert
  !(builtins.tryEval nonLoopbackSwampUrl.config.modules.services.ts-broker.connectors.discovery.swampUrl)
  .success;

assert !minimal.config.modules.services.ts-broker.connectors.enable;
assert minimal.config.modules.services.ts-broker.definitions == [ ];
assert !(minimal.config.users.groups ? ts-broker-connector);
assert !(minimal.config.users.groups ? ts-broker-authorize);
assert minimal.config.users.groups ? ts-broker-clients;
assert minimal.config.users.groups.ts-broker-clients.members == [ ];
assert !(lib.any (lib.hasInfix "ts-broker-connector") minimal.config.systemd.tmpfiles.rules);
assert !(lib.any (lib.hasInfix "ts-broker-authorize") minimal.config.systemd.tmpfiles.rules);
assert !(minimalUnit.serviceConfig ? ReadWritePaths);
assert !(minimalUnit.serviceConfig ? KillMode);
assert !(minimalUnit.serviceConfig ? KillSignal);
assert !(minimalUnit.serviceConfig ? TimeoutStopSec);
assert !(opUnit.serviceConfig ? KillMode);
assert !(opUnit.serviceConfig ? KillSignal);
assert !(opUnit.serviceConfig ? TimeoutStopSec);
assert builtins.isString minimalUnit.serviceConfig.ExecStartPre;
assert !(minimalUnit.serviceConfig ? SupplementaryGroups);
assert !(minimal.config.systemd.sockets ? ts-broker-google-client);
assert !(minimal.config.systemd.sockets ? ts-broker-discovery-token);
assert !(minimal.config.systemd.services ? "ts-broker-google-client@");
assert !(minimal.config.systemd.services ? "ts-broker-discovery-token@");
assert
  minimalUnit.serviceConfig.LoadCredential == [
    "ts-authkey:/run/host-secrets/ts-broker-authkey"
  ];
assert
  opUnit.serviceConfig.LoadCredential == [
    "ts-authkey:/run/host-secrets/ts-broker-authkey"
    "op-connect-token:/run/host-secrets/ts-broker-op-connect-token"
  ];

assert withConnectors.config.users.groups ? ts-broker-connector;
assert withConnectors.config.users.groups.ts-broker-connector.members == [ ];
assert withConnectors.config.users.groups ? ts-broker-authorize;
assert withConnectors.config.users.groups.ts-broker-authorize.members == [ ];
assert withConnectors.config.users.groups.ts-broker-clients.members == [ ];
assert lib.elem "d /run/ts-broker-connector 2750 ts-broker ts-broker-connector -"
  withConnectors.config.systemd.tmpfiles.rules;
assert lib.elem "d /run/ts-broker-authorize 2750 ts-broker ts-broker-authorize -"
  withConnectors.config.systemd.tmpfiles.rules;
assert connUnit.serviceConfig.User == "ts-broker";
assert connUnit.serviceConfig.Group == "ts-broker-clients";
assert !(connUnit.serviceConfig ? SupplementaryGroups);
assert builtins.isString connUnit.serviceConfig.ExecStartPre;
assert connUnit.serviceConfig.ExecStartPre == minimalUnit.serviceConfig.ExecStartPre;
assert !(lib.hasInfix "rm" connUnit.serviceConfig.ExecStartPre);
assert socketsUnit.serviceConfig.ExecStartPre == minimalUnit.serviceConfig.ExecStartPre;
assert
  connUnit.serviceConfig.ReadWritePaths == [
    "/run/ts-broker-connector"
    "/run/ts-broker-authorize"
  ];
assert connUnit.serviceConfig.ProtectSystem == "strict";
assert connUnit.serviceConfig.UMask == "0077";
assert connUnit.serviceConfig.NoNewPrivileges;
assert connUnit.serviceConfig.RestrictSUIDSGID;
assert connUnit.serviceConfig.CapabilityBoundingSet == "";
assert connUnit.serviceConfig.KillMode == "mixed";
assert connUnit.serviceConfig.KillSignal == "SIGTERM";
assert connUnit.serviceConfig.TimeoutStopSec == "120s";
assert
  connUnit.serviceConfig.LoadCredential == [
    "ts-authkey:/run/host-secrets/ts-broker-authkey"
    "op-connect-token:/run/host-secrets/ts-broker-op-connect-token"
    "google-client:/run/ts-broker-google-client.sock"
    "discovery-token:/run/ts-broker-discovery-token.sock"
  ];
assert lib.elem "ts-broker-google-client.socket" connUnit.requires;
assert lib.elem "ts-broker-discovery-token.socket" connUnit.requires;
assert lib.elem "ts-broker-google-client.socket" connUnit.after;
assert lib.elem "ts-broker-discovery-token.socket" connUnit.after;

assert
  withConnectors.config.systemd.sockets.ts-broker-google-client.socketConfig.SocketMode == "0600";
assert withConnectors.config.systemd.sockets.ts-broker-google-client.socketConfig.Accept;
assert
  withConnectors.config.systemd.services."ts-broker-google-client@".unitConfig.ConditionPathExists
  == "/run/optional-host-secrets/ts-broker-google-client";
assert withConnectors.config.systemd.services."ts-broker-google-client@".serviceConfig.DynamicUser;
assert
  withConnectors.config.systemd.services."ts-broker-google-client@".serviceConfig.LoadCredential == [
    "source:/run/optional-host-secrets/ts-broker-google-client"
  ];

assert
  withConnectors.config.systemd.sockets.ts-broker-discovery-token.socketConfig.SocketMode == "0600";
assert withConnectors.config.systemd.sockets.ts-broker-discovery-token.socketConfig.Accept;
assert
  withConnectors.config.systemd.services."ts-broker-discovery-token@".unitConfig.ConditionPathExists
  == "/run/optional-host-secrets/ts-broker-discovery-token";
assert
  withConnectors.config.systemd.services."ts-broker-discovery-token@".serviceConfig.DynamicUser;
assert
  withConnectors.config.systemd.services."ts-broker-discovery-token@".serviceConfig.LoadCredential
  == [
    "source:/run/optional-host-secrets/ts-broker-discovery-token"
  ];

assert !(socketsOnly.config.systemd.sockets ? ts-broker-google-client);
assert !(socketsOnly.config.systemd.sockets ? ts-broker-discovery-token);
assert
  socketsUnit.serviceConfig.LoadCredential == [
    "ts-authkey:/run/host-secrets/ts-broker-authkey"
  ];
assert
  socketsUnit.serviceConfig.ReadWritePaths == [
    "/run/ts-broker-connector"
    "/run/ts-broker-authorize"
  ];
assert socketsUnit.serviceConfig.KillMode == "mixed";
assert socketsUnit.serviceConfig.KillSignal == "SIGTERM";
assert socketsUnit.serviceConfig.TimeoutStopSec == "120s";

pkgs.runCommand "ts-broker-evaluation"
  {
    nativeBuildInputs = [
      pkgs.gnugrep
      pkgs.jq
    ];
  }
  ''
    minimal_start=${minimalUnit.serviceConfig.ExecStart}
    op_start=${opUnit.serviceConfig.ExecStart}
    conn_start=${connUnit.serviceConfig.ExecStart}
    consent_start=${consentUnit.serviceConfig.ExecStart}
    sockets_start=${socketsUnit.serviceConfig.ExecStart}
    google_reader=${
      withConnectors.config.systemd.services."ts-broker-google-client@".serviceConfig.ExecStart
    }
    discovery_reader=${
      withConnectors.config.systemd.services."ts-broker-discovery-token@".serviceConfig.ExecStart
    }

    for reader in "$google_reader" "$discovery_reader"; do
      if grep -qiF "python" "$reader"; then
        echo "credential reader must not depend on python: $reader" >&2
        exit 1
      fi
      grep -qF "REMOTE_ADDR" "$reader"
      grep -qF "head -c" "$reader"
    done
    grep -qF "head -c 65537" "$google_reader"
    grep -qF "head -c 8193" "$discovery_reader"

    for default_start in "$minimal_start" "$op_start"; do
      grep -qE -- "-response-header-timeout[[:space:]]+15s([[:space:]]|$)" "$default_start"
      if grep -qE -- "-response-header-timeout[[:space:]]+(0|80s)([[:space:]]|$)" "$default_start"; then
        echo "non-connector ts-broker-start must keep 15s response-header-timeout: $default_start" >&2
        exit 1
      fi
    done

    for flag in -child-shutdown-timeout --connector-socket --setup-socket --authorize-socket --google-origin --google-client-file --google-consent --swamp-url --discovery-token-file; do
      if grep -qF -- "$flag" "$minimal_start"; then
        echo "default ts-broker-start must not contain $flag" >&2
        exit 1
      fi
    done

    for connector_start in "$conn_start" "$consent_start" "$sockets_start"; do
      grep -qE -- "-response-header-timeout[[:space:]]+80s([[:space:]]|$)" "$connector_start"
      if grep -qE -- "-response-header-timeout[[:space:]]+(0|15s)([[:space:]]|$)" "$connector_start"; then
        echo "connector ts-broker-start must use finite 80s response-header-timeout: $connector_start" >&2
        exit 1
      fi
    done

    for expected in \
      "-child-shutdown-timeout" \
      "105s" \
      "--connector-socket" \
      "/run/ts-broker-connector/connector.sock" \
      "--connector-peer-user" \
      "household-swamp" \
      "--setup-socket" \
      "/run/ts-broker-connector/setup.sock" \
      "--setup-peer-user" \
      "--authorize-socket" \
      "/run/ts-broker-authorize/authorize.sock" \
      "--authorize-peer-user" \
      "ts-egress" \
      "--google-origin" \
      "https://moot-broker.example.ts.net" \
      "--google-client-file" \
      "--swamp-url" \
      "http://127.0.0.1:3414" \
      "--discovery-token-file"; do
      grep -qF -- "$expected" "$conn_start"
    done
    if grep -qF -- "--google-consent" "$conn_start"; then
      echo "consent must remain off by default" >&2
      exit 1
    fi
    grep -qF -- "--google-consent" "$consent_start"

    for absent in --google-origin --google-client-file --google-consent --swamp-url --discovery-token-file; do
      if grep -qF -- "$absent" "$sockets_start"; then
        echo "sockets-only start must not contain $absent" >&2
        exit 1
      fi
    done
    grep -qF -- "-child-shutdown-timeout" "$sockets_start"
    grep -qF -- "105s" "$sockets_start"

    minimal_members=$(grep -oE "/nix/store/[^[:space:]'\"]+-ts-broker-members\.json" "$minimal_start" | head -n1)
    conn_members=$(grep -oE "/nix/store/[^[:space:]'\"]+-ts-broker-members\.json" "$conn_start" | head -n1)
    jq -e 'keys == ["admins", "members"]' "$minimal_members"
    jq -e '
      keys == ["admins", "definitions", "members"]
      and (.definitions | length == 2)
      and .definitions[0].name == "google-calendar-alice"
      and .definitions[1].name == "google-calendar-bob"
    ' "$conn_members"

    touch "$out"
  ''
