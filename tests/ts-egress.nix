{ inputs, pkgs }:
let
  lib = inputs.nixpkgs.lib;
  evaluate =
    extra:
    lib.nixosSystem {
      modules = [
        ../modules/motd.nix
        ../modules/services/ts-egress.nix
        {
          nixpkgs.pkgs = pkgs;
          system.stateVersion = "26.05";
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          modules.services.ts-egress = {
            enable = true;
            dnsUpstream = "192.0.2.1:53";
          };
        }
        extra
      ];
    };
  failedAssertions =
    system: map (a: a.message) (lib.filter (a: !a.assertion) system.config.assertions);

  full = evaluate {
    modules.services.ts-egress = {
      selfAddresses = [ "192.0.2.26" ];
      helper = {
        address = "192.0.2.26";
        interface = "svc";
        allowFrom = [ "192.0.2.0/24" ];
      };
      ca.enable = true;
      onepassword.url = "https://op-connect.example.ts.net";
      broker.socket = "/run/ts-broker/decide.sock";
    };
  };
  withConnector = evaluate {
    modules.services.ts-egress = {
      selfAddresses = [ "192.0.2.26" ];
      ca.enable = true;
      onepassword.url = "https://op-connect.example.ts.net";
      broker.socket = "/run/ts-broker/decide.sock";
      connector.enable = true;
    };
  };
  connectorStandalone = evaluate {
    modules.services.ts-egress.connector = {
      enable = true;
      authorizeTimeout = "1500ms";
      maxConnections = 8;
    };
  };
  minimal = evaluate { };
  halfOnepassword = evaluate {
    modules.services.ts-egress.onepassword.url = "https://op-connect.example.ts.net";
  };
  halfBroker = evaluate {
    modules.services.ts-egress = {
      ca.enable = true;
      broker.socket = "/run/ts-broker/decide.sock";
    };
  };
  badConnectorDir = evaluate {
    modules.services.ts-egress.connector = {
      enable = true;
      socket = "/run/connector.sock";
    };
  };
  sharedConnectorAuthDir = evaluate {
    modules.services.ts-egress.connector = {
      enable = true;
      socket = "/run/ts-egress-connector/connector.sock";
      authorizeSocket = "/run/ts-egress-connector/authorize.sock";
    };
  };
  sharedAuthBrokerDir = evaluate {
    modules.services.ts-egress = {
      ca.enable = true;
      onepassword.url = "https://op-connect.example.ts.net";
      broker.socket = "/run/ts-broker/decide.sock";
      connector = {
        enable = true;
        authorizeSocket = "/run/ts-broker/authorize.sock";
      };
    };
  };
  sharedConnectorGroups = evaluate {
    modules.services.ts-egress = {
      ca.enable = true;
      onepassword.url = "https://op-connect.example.ts.net";
      broker.socket = "/run/ts-broker/decide.sock";
      connector = {
        enable = true;
        authorizeGroup = "ts-broker-clients";
      };
    };
  };
  badPeerUser = evaluate {
    modules.services.ts-egress.connector = {
      enable = true;
      peerUser = "ts-egress";
    };
  };
  # A credential source in the world-readable store is a type error.
  storeKey = evaluate { modules.services.ts-egress.ca.keyFile = "${../config/ts-egress-ca.pem}"; };

  inherit (full) config;
  inputRules = config.networking.firewall.extraInputRules;
  unit = config.systemd.services.ts-egress;
  exec = unit.serviceConfig.ExecStart;
  configFile = lib.last (lib.splitString " " exec);
  minimalExec = minimal.config.systemd.services.ts-egress.serviceConfig.ExecStart;
  minimalConfigFile = lib.last (lib.splitString " " minimalExec);
  connectorUnit = withConnector.config.systemd.services.ts-egress;
  connectorConfigFile = lib.last (lib.splitString " " connectorUnit.serviceConfig.ExecStart);
  standaloneUnit = connectorStandalone.config.systemd.services.ts-egress;
  standaloneConfigFile = lib.last (lib.splitString " " standaloneUnit.serviceConfig.ExecStart);
in
assert failedAssertions full == [ ];
assert failedAssertions withConnector == [ ];
assert failedAssertions connectorStandalone == [ ];
assert failedAssertions minimal == [ ];
assert
  failedAssertions halfOnepassword == [
    "modules.services.ts-egress.onepassword injects secrets only into decrypted flows and needs ca.enable."
  ];
assert
  failedAssertions halfBroker == [
    "modules.services.ts-egress.broker names op:// secrets and needs onepassword.url."
  ];
assert
  failedAssertions badConnectorDir == [
    "modules.services.ts-egress.connector.socket must live in a dedicated directory under /run."
  ];
assert
  failedAssertions sharedConnectorAuthDir == [
    "modules.services.ts-egress.connector.socket and connector.authorizeSocket must live in distinct normalized directories."
  ];
assert
  failedAssertions sharedAuthBrokerDir == [
    "modules.services.ts-egress.connector sockets must be distinct from broker.socket and its directory."
  ];
assert
  failedAssertions sharedConnectorGroups == [
    "modules.services.ts-egress.connector groups must be distinct from broker.group."
  ];
assert
  failedAssertions badPeerUser == [
    "modules.services.ts-egress.connector.peerUser must name a dedicated client user, not ts-egress or root."
  ];
assert unit.serviceConfig.SupplementaryGroups == [ "ts-broker-clients" ];
assert unit.serviceConfig.DynamicUser;
assert unit.serviceConfig.StateDirectory == "ts-egress";
assert !(unit.serviceConfig ? ReadWritePaths);
assert !(config.systemd.services ? ts-egress-state);
assert !(config.users.users ? ts-egress);
assert !(config.users.groups ? ts-egress);
assert !(config.users.groups ? ts-egress-connector);
assert !(config.users.groups ? ts-broker-authorize);
assert config.users.groups ? ts-broker-clients;
assert !(lib.any (lib.hasInfix "ts-egress-connector") config.systemd.tmpfiles.rules);
assert minimal.config.systemd.services.ts-egress.serviceConfig.SupplementaryGroups == [ ];
assert minimal.config.systemd.services.ts-egress.serviceConfig.DynamicUser;
assert !(minimal.config.users.users ? ts-egress);
assert !(builtins.tryEval storeKey.config.modules.services.ts-egress.ca.keyFile).success;

assert withConnector.config.users.users.ts-egress.isSystemUser;
assert withConnector.config.users.users.ts-egress.group == "ts-egress";
assert withConnector.config.users.groups ? ts-egress;
assert withConnector.config.users.groups ? ts-egress-connector;
assert withConnector.config.users.groups.ts-egress-connector.members == [ ];
assert withConnector.config.users.groups ? ts-broker-authorize;
assert withConnector.config.users.groups.ts-broker-authorize.members == [ ];
assert withConnector.config.users.groups ? ts-broker-clients;
assert lib.elem "d /run/ts-egress-connector 2750 ts-egress ts-egress-connector -"
  withConnector.config.systemd.tmpfiles.rules;
assert !(connectorUnit.serviceConfig.DynamicUser or false);
assert !(connectorUnit.serviceConfig ? StateDirectory);
assert !(connectorUnit.serviceConfig ? ExecStartPre);
assert withConnector.config.systemd.services ? ts-egress-state;
assert lib.elem "ts-egress-state.service" connectorUnit.requires;
assert lib.elem "ts-egress-state.service" connectorUnit.after;
assert connectorUnit.unitConfig.RequiresMountsFor == [ "/var/lib" ];
assert connectorUnit.serviceConfig.User == "ts-egress";
assert connectorUnit.serviceConfig.Group == "ts-egress";
assert
  connectorUnit.serviceConfig.SupplementaryGroups == [
    "ts-broker-clients"
    "ts-broker-authorize"
  ];
assert connectorUnit.serviceConfig.ReadWritePaths == [ "/run/ts-egress-connector" ];
assert connectorUnit.serviceConfig.TemporaryFileSystem == "/var/lib/private:ro,mode=0711";
assert connectorUnit.serviceConfig.BindPaths == [ "/var/lib/private/ts-egress" ];
assert connectorUnit.serviceConfig.ProtectSystem == "strict";
assert connectorUnit.serviceConfig.UMask == "0077";
assert connectorUnit.serviceConfig.RemoveIPC;
assert connectorUnit.serviceConfig.NoNewPrivileges;
assert connectorUnit.serviceConfig.RestrictSUIDSGID;
assert connectorUnit.serviceConfig.CapabilityBoundingSet == "";
assert standaloneUnit.serviceConfig.SupplementaryGroups == [ "ts-broker-authorize" ];
assert !(connectorStandalone.config.users.groups ? ts-broker-clients);

# Only the helper port from the LAN is let in, through the nftables firewall
# that extraInputRules needs.
assert config.networking.nftables.enable;
assert !minimal.config.networking.nftables.enable;
assert lib.hasInfix ''iifname "svc" ip saddr { 192.0.2.0/24 } tcp dport 3128 accept'' inputRules;
assert !(lib.hasInfix "3128" minimal.config.networking.firewall.extraInputRules);

assert
  unit.serviceConfig.LoadCredential == [
    "ts-authkey:/run/host-secrets/ts-authkey"
    "ca-cert:/run/host-secrets/ca-cert"
    "ca-key:/run/host-secrets/ca-key"
    "op-connect-token:/run/host-secrets/op-connect-token"
  ];
assert
  minimal.config.systemd.services.ts-egress.serviceConfig.LoadCredential == [
    "ts-authkey:/run/host-secrets/ts-authkey"
  ];

# The config names credentials and holds no secret or secret path. ts-egress
# accepts it and, without the credentials, refuses to start (exit 1, not the
# usage exit 2).
pkgs.runCommand "ts-egress-evaluation"
  {
    nativeBuildInputs = [
      pkgs.jq
      config.modules.services.ts-egress.package
    ];
  }
  ''
    full=${configFile}
    minimal=${minimalConfigFile}
    connector=${connectorConfigFile}
    standalone=${standaloneConfigFile}
    jq -e '
      .hostname == "egress"
      and .port == 41641
      and .stateDir == "/var/lib/ts-egress"
      and .authKeyCredential == "ts-authkey"
      and .tags == ["tag:egress"]
      and .dnsUpstream == "192.0.2.1:53"
      and .self == ["192.0.2.26"]
      and .helper == {listen: "192.0.2.26:3128"}
      and .ca == {certCredential: "ca-cert", keyCredential: "ca-key"}
      and .onepassword == {url: "https://op-connect.example.ts.net", tokenCredential: "op-connect-token"}
      and .brokerSocket == "/run/ts-broker/decide.sock"
      and (has("connector") | not)
    ' "$full"
    jq -e '. == {
      hostname: "egress",
      port: 41641,
      stateDir: "/var/lib/ts-egress",
      authKeyCredential: "ts-authkey",
      tags: ["tag:egress"],
      dnsUpstream: "192.0.2.1:53",
      self: []
    }' "$minimal"
    jq -e '
      .brokerSocket == "/run/ts-broker/decide.sock"
      and .connector == {
        socket: "/run/ts-egress-connector/connector.sock",
        authorizeSocket: "/run/ts-broker-authorize/authorize.sock",
        peerUser: "household-swamp"
      }
    ' "$connector"
    jq -e '. == {
      hostname: "egress",
      port: 41641,
      stateDir: "/var/lib/ts-egress",
      authKeyCredential: "ts-authkey",
      tags: ["tag:egress"],
      dnsUpstream: "192.0.2.1:53",
      self: [],
      connector: {
        socket: "/run/ts-egress-connector/connector.sock",
        authorizeSocket: "/run/ts-broker-authorize/authorize.sock",
        peerUser: "household-swamp",
        authorizeTimeout: "1500ms",
        maxConnections: 8
      }
    }' "$standalone"
    for f in "$full" "$minimal" "$connector" "$standalone"; do
      if grep -E 'host-secrets|/run/secrets|/run/credentials|BEGIN|PRIVATE' "$f"; then
        echo "$f carries a secret path or value" >&2
        exit 1
      fi
    done

    for f in "$full" "$minimal" "$connector" "$standalone"; do
      status=0
      env -u CREDENTIALS_DIRECTORY ts-egress -config "$f" 2>err || status=$?
      cat err
      test "$status" = 1
      grep -qF 'credential ts-authkey: $CREDENTIALS_DIRECTORY is not set' err
    done
    touch $out
  ''
