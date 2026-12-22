{
  config,
  lib,
  pkgs,
  ...
}:

# ts-plug puts the broker on the tailnet as its own node, named by hostname. It
# starts the broker as its child, so both run as the ts-broker user, and
# answers HTTPS on the tailnet by proxying to the UI socket with the
# caller's identity headers. The UI socket and ts-plug's HTTP proxy for
# Connect sit in uiDir, mode 0700, which no other user can traverse: no
# other local process can forge the identity headers or dial the tailnet as
# ts-broker. The broker opens no TCP port and needs no firewall rule.
let
  cfg = config.modules.services.ts-broker;
  connectTokenCredential = "op-connect-token";
  authKeyCredential = "ts-authkey";
  googleClientCredential = "google-client";
  discoveryTokenCredential = "discovery-token";
  connectEnabled = cfg.onepassword.url != null;
  connectorsEnabled = cfg.connectors.enable;
  connectorSocketEnabled = connectorsEnabled && cfg.connectors.connector.enable;
  setupSocketEnabled = connectorsEnabled && cfg.connectors.setup.enable;
  authorizeSocketEnabled = connectorsEnabled && cfg.connectors.authorize.enable;
  googleEnabled = connectorsEnabled && cfg.connectors.google.origin != null;
  discoveryEnabled = connectorsEnabled && cfg.connectors.discovery.swampUrl != null;

  connectorDir =
    if connectorSocketEnabled then
      dirOf cfg.connectors.connector.socket
    else if setupSocketEnabled then
      dirOf cfg.connectors.setup.socket
    else
      null;
  authorizeDir = if authorizeSocketEnabled then dirOf cfg.connectors.authorize.socket else null;
  listenerDirs =
    lib.optional (connectorDir != null) connectorDir
    ++ lib.optional (authorizeDir != null) authorizeDir;
  optionalSockets =
    lib.optional connectorSocketEnabled cfg.connectors.connector.socket
    ++ lib.optional setupSocketEnabled cfg.connectors.setup.socket
    ++ lib.optional authorizeSocketEnabled cfg.connectors.authorize.socket;

  uiDir = "/run/ts-broker/ui";
  uiSocket = "${uiDir}/ui.sock";
  proxySocket = "${uiDir}/proxy.sock";
  membersFile = pkgs.writeText "ts-broker-members.json" (
    builtins.toJSON (
      {
        inherit (cfg) members admins;
      }
      // lib.optionalAttrs (cfg.definitions != [ ]) {
        inherit (cfg) definitions;
      }
    )
  );

  mkOptionalCredentialReader =
    {
      unitSuffix,
      credentialId,
      sourceFile,
      maxBytes,
    }:
    let
      unitName = "ts-broker-${unitSuffix}";
      socketPath = "/run/${unitName}.sock";
      reader = pkgs.writers.writePython3 "${unitName}-reader" { } ''
        import os
        import re
        import stat
        import sys

        MAX_BYTES = ${toString maxBytes}
        EXPECTED_UNIT = "ts-broker.service"
        EXPECTED_ID = ${builtins.toJSON credentialId}


        def warn(msg):
            print(f"${unitName}: {msg}", file=sys.stderr, flush=True)


        remote = os.environ.get("REMOTE_ADDR", "")
        match = re.fullmatch(r"@[^/]+/unit/([^/]+)/([^/]+)", remote)
        if match is None or match.groups() != (EXPECTED_UNIT, EXPECTED_ID):
            warn("unauthorized credential request")
            raise SystemExit(1)

        cred_dir = os.environ.get("CREDENTIALS_DIRECTORY")
        if not cred_dir:
            raise SystemExit(0)

        path = os.path.join(cred_dir, "source")
        try:
            fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW)
        except FileNotFoundError:
            raise SystemExit(0)
        except OSError:
            warn("unreadable credential source")
            raise SystemExit(0)

        try:
            st = os.fstat(fd)
            if not stat.S_ISREG(st.st_mode):
                warn("non-regular credential source")
                raise SystemExit(0)
            with os.fdopen(fd, "rb", closefd=False) as fh:
                data = fh.read(MAX_BYTES + 1)
        finally:
            os.close(fd)

        if data:
            sys.stdout.buffer.write(data)
            sys.stdout.buffer.flush()
      '';
    in
    {
      inherit socketPath;
      socketUnitName = "${unitName}.socket";
      sockets.${unitName} = {
        description = "Optional credential reader socket for ts-broker (${credentialId})";
        wantedBy = [ "sockets.target" ];
        socketConfig = {
          ListenStream = socketPath;
          Accept = true;
          SocketMode = "0600";
          SocketUser = "root";
          SocketGroup = "root";
          RemoveOnStop = true;
          MaxConnections = 8;
        };
      };
      services."${unitName}@" = {
        description = "Read optional ${credentialId} credential for ts-broker";
        unitConfig = {
          ConditionPathExists = sourceFile;
          CollectMode = "inactive-or-failed";
        };
        serviceConfig = {
          Type = "exec";
          ExecStart = reader;
          StandardInput = "socket";
          StandardOutput = "socket";
          StandardError = "journal";
          LoadCredential = [ "source:${sourceFile}" ];
          TimeoutStartSec = "5s";
          DynamicUser = true;
          CapabilityBoundingSet = "";
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          PrivateDevices = true;
          ProtectKernelTunables = true;
          ProtectKernelModules = true;
          ProtectKernelLogs = true;
          ProtectControlGroups = true;
          ProtectClock = true;
          ProtectHostname = true;
          ProtectProc = "invisible";
          RestrictNamespaces = true;
          RestrictRealtime = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          MemoryDenyWriteExecute = true;
          SystemCallArchitectures = "native";
          SystemCallFilter = [
            "@system-service"
            "~@privileged"
          ];
          SystemCallErrorNumber = "EPERM";
          RestrictAddressFamilies = [ "AF_UNIX" ];
          UMask = "0077";
        };
      };
    };

  googleReader = mkOptionalCredentialReader {
    unitSuffix = "google-client";
    credentialId = googleClientCredential;
    sourceFile = cfg.connectors.google.clientFile;
    maxBytes = 65536;
  };
  discoveryReader = mkOptionalCredentialReader {
    unitSuffix = "discovery-token";
    credentialId = discoveryTokenCredential;
    sourceFile = cfg.connectors.discovery.tokenFile;
    maxBytes = 8192;
  };
  readerSockets =
    lib.optional googleEnabled googleReader.socketUnitName
    ++ lib.optional discoveryEnabled discoveryReader.socketUnitName;

  broker = [
    (lib.getExe cfg.package)
    "serve"
    "--db"
    "/var/lib/ts-broker/broker.db"
    "--socket"
    "/run/ts-broker/decide.sock"
    "--ui-socket"
    uiSocket
    "--members"
    membersFile
  ]
  ++ lib.optionals connectEnabled [
    "--connect-url"
    cfg.onepassword.url
    "--connect-proxy"
    proxySocket
  ]
  ++ lib.optionals connectorSocketEnabled [
    "--connector-socket"
    cfg.connectors.connector.socket
    "--connector-peer-user"
    cfg.connectors.connector.peerUser
  ]
  ++ lib.optionals setupSocketEnabled [
    "--setup-socket"
    cfg.connectors.setup.socket
    "--setup-peer-user"
    cfg.connectors.setup.peerUser
  ]
  ++ lib.optionals authorizeSocketEnabled [
    "--authorize-socket"
    cfg.connectors.authorize.socket
    "--authorize-peer-user"
    cfg.connectors.authorize.peerUser
  ]
  ++ lib.optionals googleEnabled (
    [
      "--google-origin"
      cfg.connectors.google.origin
    ]
    ++ lib.optional cfg.connectors.google.consent "--google-consent"
  )
  ++ lib.optionals discoveryEnabled [
    "--swamp-url"
    cfg.connectors.discovery.swampUrl
  ];
  plug = [
    (lib.getExe cfg.plugPackage)
    "-hostname"
    cfg.hostname
    "-dir"
    "/var/lib/ts-broker-tailscale"
    "-https-port"
    "443:unix:${uiSocket}"
    "-inherit-output"
    "-response-header-timeout"
    "15s"
  ]
  ++ lib.optionals connectEnabled [
    "-http-proxy"
    "unix:${proxySocket}"
  ];
  prepareRuntime =
    if optionalSockets == [ ] then
      "${pkgs.coreutils}/bin/install -d -m 0700 ${uiDir}"
    else
      pkgs.writeShellScript "ts-broker-prepare" ''
        set -eu
        ${pkgs.coreutils}/bin/install -d -m 0700 ${uiDir}
        ${pkgs.coreutils}/bin/rm -f ${lib.escapeShellArgs optionalSockets}
      '';
  # tsnet reads the auth key from TS_AUTHKEY for its first login.
  start = pkgs.writeShellScript "ts-broker-start" (
    ''
      TS_AUTHKEY=$(< "$CREDENTIALS_DIRECTORY/${authKeyCredential}")
      export TS_AUTHKEY
    ''
    + (
      if googleEnabled || discoveryEnabled then
        ''
          extra_args=()
          ${lib.optionalString googleEnabled ''
            if [ -s "$CREDENTIALS_DIRECTORY/${googleClientCredential}" ]; then
              extra_args+=(--google-client-file "$CREDENTIALS_DIRECTORY/${googleClientCredential}")
            else
              extra_args+=(--google-client-file "$CREDENTIALS_DIRECTORY/${googleClientCredential}.absent")
            fi
          ''}
          ${lib.optionalString discoveryEnabled ''
            if [ -s "$CREDENTIALS_DIRECTORY/${discoveryTokenCredential}" ]; then
              extra_args+=(--discovery-token-file "$CREDENTIALS_DIRECTORY/${discoveryTokenCredential}")
            else
              extra_args+=(--discovery-token-file "$CREDENTIALS_DIRECTORY/${discoveryTokenCredential}.absent")
            fi
          ''}
          exec ${lib.escapeShellArgs (plug ++ [ "--" ] ++ broker)} "''${extra_args[@]}"
        ''
      else
        ''
          exec ${lib.escapeShellArgs (plug ++ [ "--" ] ++ broker)}
        ''
    )
  );

  unixSocketPath = lib.types.addCheck lib.types.str (
    p: lib.hasPrefix "/" p && !lib.hasSuffix "/" p && !lib.hasPrefix builtins.storeDir p
  );
  groupName = lib.types.strMatching "[a-z][a-z0-9_-]{0,31}";
  peerUserName = lib.types.addCheck (lib.types.strMatching "[A-Za-z0-9_.-]+") (
    u: u != "." && u != ".."
  );
  secretPath =
    default: description:
    lib.mkOption {
      type = lib.types.addCheck lib.types.str (
        p: lib.hasPrefix "/" p && !lib.hasPrefix builtins.storeDir p
      );
      inherit default description;
    };
  originType = lib.types.addCheck (lib.types.strMatching "https://[a-z0-9]([a-z0-9.-]*[a-z0-9])?") (
    o: !(lib.hasInfix ".." o)
  );
  loopbackUrlType =
    lib.types.addCheck (lib.types.strMatching "http://127\\.0\\.0\\.1:[1-9][0-9]{0,4}")
      (
        u:
        let
          port = lib.toInt (lib.last (lib.splitString ":" u));
        in
        port >= 1 && port <= 65535
      );
  definitionType = lib.types.submodule {
    options = {
      id = lib.mkOption {
        type = lib.types.strMatching "[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}";
        description = "UUID of the reviewed household Swamp definition.";
      };
      name = lib.mkOption {
        type = lib.types.strMatching "[a-z][a-z0-9-]{0,63}";
        description = "Name of the reviewed household Swamp definition.";
      };
      member = lib.mkOption {
        type = lib.types.strMatching "[a-z][a-z0-9-]{0,31}";
        description = "Household member ID bound to this definition.";
      };
    };
  };
  isNormalizedRunDir =
    socket:
    let
      dir = dirOf socket;
    in
    lib.hasPrefix "/run/" dir
    && dir != "/run/"
    && dir != "/run"
    && !(lib.hasInfix "/../" "${socket}/")
    && !(lib.hasInfix "/./" "${socket}/");
  pathOverlaps = a: b: a == b || lib.hasPrefix "${a}/" b || lib.hasPrefix "${b}/" a;
in
{
  options.modules.services.ts-broker = {
    enable = lib.mkEnableOption "the ts-egress credential approval broker";

    package = lib.mkPackageOption pkgs "ts-broker" { };

    plugPackage = lib.mkPackageOption pkgs "ts-plug" { };

    hostname = lib.mkOption {
      type = lib.types.str;
      default = "ts-broker";
      description = "Tailscale hostname of the broker's node, which serves the approval UI.";
    };

    authKeyFile = secretPath "/run/host-secrets/ts-broker-authkey" ''
      File holding the Tailscale auth key, tagged tag:ts-broker, that the
      ts-broker node logs in with once. Loaded as the systemd credential
      ${authKeyCredential}. Never the Nix store, which is world-readable.
    '';

    members = lib.mkOption {
      type = lib.types.attrsOf (lib.types.strMatching "[a-z][a-z0-9-]{0,31}");
      default = { };
      example = {
        "alice@github" = "alice";
      };
      description = ''
        Tailscale logins of the household members, mapped to member IDs. Only
        these logins reach the UI; every other caller gets 403.
      '';
    };

    admins = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Member IDs that reach the administration pages under /admin.";
    };

    definitions = lib.mkOption {
      type = lib.types.listOf definitionType;
      default = [ ];
      description = ''
        Reviewed household Swamp definitions included in the broker's member
        table. Each entry maps a unique definition UUID and name to one member
        ID.
      '';
    };

    socketGroup = lib.mkOption {
      type = lib.types.str;
      default = "ts-broker-clients";
      description = "Group that owns /run/ts-broker/decide.sock. Its members can ask for decisions.";
    };

    onepassword = {
      url = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "1Password Connect URL the catalog reads vaults and items from. Null leaves the catalog empty.";
      };
      tokenFile = secretPath "/run/host-secrets/ts-broker-op-connect-token" ''
        File holding the Connect token of the broker, loaded as the systemd
        credential ${connectTokenCredential}. The token decides which items
        the catalog offers. Never the Nix store, which is world-readable.
      '';
    };

    connectors = {
      enable = lib.mkEnableOption ''
        the opt-in ward connector sockets, optional Google OAuth client reader,
        and loopback household Swamp discovery starter
      '';

      connector = {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = "Bind the read-only connector Unix socket for household Swamp.";
        };
        socket = lib.mkOption {
          type = unixSocketPath;
          default = "/run/ts-broker-connector/connector.sock";
          description = ''
            Absolute path of the read-only connector Unix socket. Its parent
            directory is created with mode 2750, owned by ts-broker and
            connectors.connector.group.
          '';
        };
        group = lib.mkOption {
          type = groupName;
          default = "ts-broker-connector";
          description = ''
            Group that owns the setgid 2750 connector directory and 0660
            connector and setup sockets. Only the household-swamp service unit
            should join this group via SupplementaryGroups.
          '';
        };
        peerUser = lib.mkOption {
          type = peerUserName;
          default = "household-swamp";
          description = "Local Unix user name admitted by SO_PEERCRED on connector.socket.";
        };
      };

      setup = {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = "Bind the setup discovery report Unix socket for household Swamp.";
        };
        socket = lib.mkOption {
          type = unixSocketPath;
          default = "/run/ts-broker-connector/setup.sock";
          description = ''
            Absolute path of the setup discovery report Unix socket. Shares the
            setgid 2750 connector directory with connector.socket.
          '';
        };
        peerUser = lib.mkOption {
          type = peerUserName;
          default = "household-swamp";
          description = "Local Unix user name admitted by SO_PEERCRED on setup.socket.";
        };
      };

      authorize = {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = ''
            Bind the operation-bound Calendar authorization Unix socket for
            ts-egress when Google OAuth is configured.
          '';
        };
        socket = lib.mkOption {
          type = unixSocketPath;
          default = "/run/ts-broker-authorize/authorize.sock";
          description = ''
            Absolute path of the authorization Unix socket. Its parent
            directory is created with mode 2750, owned by ts-broker and
            connectors.authorize.group.
          '';
        };
        group = lib.mkOption {
          type = groupName;
          default = "ts-broker-authorize";
          description = ''
            Group that owns the setgid 2750 authorization directory and 0660
            authorize socket. Only the static ts-egress service unit should
            join this group via SupplementaryGroups.
          '';
        };
        peerUser = lib.mkOption {
          type = peerUserName;
          default = "ts-egress";
          description = "Local Unix user name admitted by SO_PEERCRED on authorize.socket.";
        };
      };

      google = {
        origin = lib.mkOption {
          type = lib.types.nullOr originType;
          default = null;
          example = "https://moot-broker.example.ts.net";
          description = ''
            HTTPS origin of the broker for Google OAuth callbacks. Null leaves
            Google OAuth unconfigured.
          '';
        };
        clientFile = secretPath "/run/optional-host-secrets/ts-broker-google-client" ''
          Optional canonical Google Web OAuth client JSON file, read through
          its own systemd credential reader unit so a missing file disables
          Google OAuth without failing ts-broker. Never the Nix store.
        '';
        consent = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = ''
            Allow starting Google consent flows when Google OAuth is
            configured. Stays false until live activation is approved.
          '';
        };
      };

      discovery = {
        swampUrl = lib.mkOption {
          type = lib.types.nullOr loopbackUrlType;
          default = null;
          example = "http://127.0.0.1:3414";
          description = ''
            Loopback household Swamp base URL for starting setup discovery.
            Null leaves discovery disabled.
          '';
        };
        tokenFile = secretPath "/run/optional-host-secrets/ts-broker-discovery-token" ''
          Optional bearer token file for user:ts-broker-setup, read through its
          own systemd credential reader unit so a missing file disables
          discovery without failing ts-broker. Never the Nix store.
        '';
      };
    };

    auditOutput = lib.mkOption {
      type = lib.types.str;
      default = "journal";
      example = "append:/var/log/ts-broker/audit.jsonl";
      description = "systemd StandardOutput= for the JSON audit log. Diagnostics go to stderr.";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = lib.all (id: lib.elem id (lib.attrValues cfg.members)) cfg.admins;
        message = "modules.services.ts-broker.admins must name member IDs from modules.services.ts-broker.members.";
      }
      {
        assertion = lib.all (d: lib.elem d.member (lib.attrValues cfg.members)) cfg.definitions;
        message = "modules.services.ts-broker.definitions must name member IDs from modules.services.ts-broker.members.";
      }
      {
        assertion = lib.allUnique (map (d: d.id) cfg.definitions);
        message = "modules.services.ts-broker.definitions must have unique IDs.";
      }
      {
        assertion = lib.allUnique (map (d: d.name) cfg.definitions);
        message = "modules.services.ts-broker.definitions must have unique names.";
      }
      {
        assertion =
          connectorSocketEnabled
          -> (
            isNormalizedRunDir cfg.connectors.connector.socket
            && !(pathOverlaps "/run/ts-broker" (dirOf cfg.connectors.connector.socket))
          );
        message = "modules.services.ts-broker.connectors.connector.socket must live in a dedicated directory under /run outside /run/ts-broker.";
      }
      {
        assertion =
          setupSocketEnabled
          -> (
            isNormalizedRunDir cfg.connectors.setup.socket
            && !(pathOverlaps "/run/ts-broker" (dirOf cfg.connectors.setup.socket))
          );
        message = "modules.services.ts-broker.connectors.setup.socket must live in a dedicated directory under /run outside /run/ts-broker.";
      }
      {
        assertion =
          (connectorSocketEnabled && setupSocketEnabled)
          -> (
            dirOf cfg.connectors.setup.socket == dirOf cfg.connectors.connector.socket
            && cfg.connectors.setup.socket != cfg.connectors.connector.socket
          );
        message = "modules.services.ts-broker.connectors.setup.socket must share the connector socket directory with a distinct filename.";
      }
      {
        assertion =
          authorizeSocketEnabled
          -> (
            isNormalizedRunDir cfg.connectors.authorize.socket
            && !(pathOverlaps "/run/ts-broker" (dirOf cfg.connectors.authorize.socket))
          );
        message = "modules.services.ts-broker.connectors.authorize.socket must live in a dedicated directory under /run outside /run/ts-broker.";
      }
      {
        assertion =
          (connectorDir != null && authorizeDir != null) -> !(pathOverlaps connectorDir authorizeDir);
        message = "modules.services.ts-broker.connectors connector and authorize sockets must live in distinct directories.";
      }
      {
        assertion =
          (connectorDir != null)
          -> (
            cfg.connectors.connector.group != "ts-broker"
            && cfg.connectors.connector.group != cfg.socketGroup
            && (!connectorSocketEnabled || cfg.connectors.connector.group != cfg.connectors.connector.peerUser)
            && (!setupSocketEnabled || cfg.connectors.connector.group != cfg.connectors.setup.peerUser)
          );
        message = "modules.services.ts-broker.connectors.connector.group must be a dedicated group distinct from ts-broker, socketGroup, and its peer user.";
      }
      {
        assertion =
          (authorizeDir != null)
          -> (
            cfg.connectors.authorize.group != "ts-broker"
            && cfg.connectors.authorize.group != cfg.socketGroup
            && cfg.connectors.authorize.group != cfg.connectors.authorize.peerUser
          );
        message = "modules.services.ts-broker.connectors.authorize.group must be a dedicated group distinct from ts-broker, socketGroup, and its peer user.";
      }
      {
        assertion =
          (connectorDir != null && authorizeDir != null)
          -> (cfg.connectors.connector.group != cfg.connectors.authorize.group);
        message = "modules.services.ts-broker.connectors connector and authorize groups must be distinct.";
      }
      {
        assertion =
          connectorSocketEnabled
          -> (
            cfg.connectors.connector.peerUser != "ts-broker" && cfg.connectors.connector.peerUser != "root"
          );
        message = "modules.services.ts-broker.connectors.connector.peerUser must name a dedicated client user, not ts-broker or root.";
      }
      {
        assertion =
          setupSocketEnabled
          -> (cfg.connectors.setup.peerUser != "ts-broker" && cfg.connectors.setup.peerUser != "root");
        message = "modules.services.ts-broker.connectors.setup.peerUser must name a dedicated client user, not ts-broker or root.";
      }
      {
        assertion =
          authorizeSocketEnabled
          -> (
            cfg.connectors.authorize.peerUser != "ts-broker" && cfg.connectors.authorize.peerUser != "root"
          );
        message = "modules.services.ts-broker.connectors.authorize.peerUser must name a dedicated client user, not ts-broker or root.";
      }
      {
        assertion =
          (connectorSocketEnabled && authorizeSocketEnabled)
          -> (cfg.connectors.connector.peerUser != cfg.connectors.authorize.peerUser);
        message = "modules.services.ts-broker.connectors connector and authorize peer users must be distinct.";
      }
      {
        assertion =
          (setupSocketEnabled && authorizeSocketEnabled)
          -> (cfg.connectors.setup.peerUser != cfg.connectors.authorize.peerUser);
        message = "modules.services.ts-broker.connectors setup and authorize peer users must be distinct.";
      }
      {
        assertion = (connectorsEnabled && cfg.connectors.google.consent) -> googleEnabled;
        message = "modules.services.ts-broker.connectors.google.consent requires connectors.google.origin.";
      }
      {
        assertion = discoveryEnabled -> setupSocketEnabled;
        message = "modules.services.ts-broker.connectors.discovery.swampUrl requires connectors.setup.enable.";
      }
      {
        assertion = lib.allUnique (
          [ cfg.authKeyFile ]
          ++ lib.optional connectEnabled cfg.onepassword.tokenFile
          ++ lib.optional googleEnabled cfg.connectors.google.clientFile
          ++ lib.optional discoveryEnabled cfg.connectors.discovery.tokenFile
        );
        message = "modules.services.ts-broker credential source files must be distinct.";
      }
    ];
    modules.motd.units = [ config.systemd.services.ts-broker.name ];
    users.users.ts-broker = {
      isSystemUser = true;
      group = "ts-broker";
    };
    users.groups = {
      ts-broker = { };
      ${cfg.socketGroup} = { };
    }
    // lib.optionalAttrs (connectorDir != null) {
      ${cfg.connectors.connector.group} = { };
    }
    // lib.optionalAttrs (authorizeDir != null) {
      ${cfg.connectors.authorize.group} = { };
    };

    systemd.tmpfiles.rules =
      lib.optional (
        connectorDir != null
      ) "d ${connectorDir} 2750 ts-broker ${cfg.connectors.connector.group} -"
      ++ lib.optional (
        authorizeDir != null
      ) "d ${authorizeDir} 2750 ts-broker ${cfg.connectors.authorize.group} -";

    systemd.sockets =
      lib.optionalAttrs googleEnabled googleReader.sockets
      // lib.optionalAttrs discoveryEnabled discoveryReader.sockets;

    systemd.services = {
      ts-broker = {
        description = "Credential approval broker for ts-egress";
        wantedBy = [ "multi-user.target" ];
        wants = [ "network-online.target" ];
        requires = readerSockets;
        after = [ "network-online.target" ] ++ readerSockets;
        startLimitIntervalSec = 0;
        serviceConfig = {
          ExecStartPre = prepareRuntime;
          ExecStart = start;
          LoadCredential = [
            "${authKeyCredential}:${cfg.authKeyFile}"
          ]
          ++ lib.optional connectEnabled "${connectTokenCredential}:${cfg.onepassword.tokenFile}"
          ++ lib.optional googleEnabled "${googleClientCredential}:${googleReader.socketPath}"
          ++ lib.optional discoveryEnabled "${discoveryTokenCredential}:${discoveryReader.socketPath}";
          StandardOutput = cfg.auditOutput;
          Restart = "always";
          RestartSec = 2;

          User = "ts-broker";
          Group = cfg.socketGroup;
          StateDirectory = [
            "ts-broker"
            "ts-broker-tailscale"
          ];
          StateDirectoryMode = "0700";
          RuntimeDirectory = "ts-broker";
          RuntimeDirectoryMode = "0750";
          UMask = "0077";

          CapabilityBoundingSet = "";
          NoNewPrivileges = true;
          RestrictAddressFamilies = [
            "AF_INET"
            "AF_INET6"
            "AF_UNIX"
            "AF_NETLINK"
          ];
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          PrivateDevices = true;
          ProtectKernelTunables = true;
          ProtectKernelModules = true;
          ProtectKernelLogs = true;
          ProtectControlGroups = true;
          ProtectClock = true;
          ProtectHostname = true;
          ProtectProc = "invisible";
          RestrictNamespaces = true;
          RestrictRealtime = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          MemoryDenyWriteExecute = true;
          SystemCallArchitectures = "native";
          SystemCallFilter = [
            "@system-service"
            "~@privileged"
          ];
          SystemCallErrorNumber = "EPERM";
        }
        // lib.optionalAttrs (listenerDirs != [ ]) {
          ReadWritePaths = listenerDirs;
        };
      };
    }
    // lib.optionalAttrs googleEnabled googleReader.services
    // lib.optionalAttrs discoveryEnabled discoveryReader.services;
  };
}
