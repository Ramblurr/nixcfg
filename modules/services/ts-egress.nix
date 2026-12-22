{
  config,
  lib,
  pkgs,
  ...
}:

# ts-egress (pkgs/ts-egress) is a Tailscale exit node of its own, built on
# tsnet. Every TCP and UDP flow a tenant sends through it, DNS included,
# arrives in its userspace network stack and is decided from the caller's
# grant capabilities. It needs no tailscaled, no kernel routing and no packet
# redirection: a stopped ts-egress carries nothing.
let
  cfg = config.modules.services.ts-egress;
  helperEnabled = cfg.helper.address != null;
  onepasswordEnabled = cfg.onepassword.url != null;
  brokerEnabled = cfg.broker.socket != null;
  connectorEnabled = cfg.connector.enable;
  connectorDir = dirOf cfg.connector.socket;
  authorizeDir = dirOf cfg.connector.authorizeSocket;
  brokerDir = if brokerEnabled then dirOf cfg.broker.socket else null;
  # systemd credential IDs; ts-egress reads them from $CREDENTIALS_DIRECTORY.
  credential = {
    caCert = "ca-cert";
    caKey = "ca-key";
    connectToken = "op-connect-token";
    authKey = "ts-authkey";
  };
  prepareStateDir = pkgs.writeShellScript "ts-egress-prepare-state" ''
    set -eu
    private_root=/var/lib/private
    real_dir="$private_root/ts-egress"
    link_path=/var/lib/ts-egress

    if [ -e "$link_path" ] && [ ! -L "$link_path" ]; then
      echo "ts-egress: refusing to start with non-symlink $link_path" >&2
      exit 1
    fi
    if [ -L "$link_path" ]; then
      target=$(${pkgs.coreutils}/bin/readlink "$link_path")
      if [ "$target" != "private/ts-egress" ] && [ "$target" != "$real_dir" ]; then
        echo "ts-egress: refusing unexpected state symlink $link_path -> $target" >&2
        exit 1
      fi
    fi
    if [ -L "$private_root" ] || [ -L "$real_dir" ]; then
      echo "ts-egress: refusing symlinked private state path" >&2
      exit 1
    fi
    if [ -e "$private_root" ] && [ ! -d "$private_root" ]; then
      echo "ts-egress: $private_root is not a directory" >&2
      exit 1
    fi
    if [ -e "$real_dir" ] && [ ! -d "$real_dir" ]; then
      echo "ts-egress: $real_dir is not a directory" >&2
      exit 1
    fi

    ${pkgs.coreutils}/bin/install -d -m 0700 -o root -g root "$private_root"
    ${pkgs.coreutils}/bin/install -d -m 0700 -o ts-egress -g ts-egress "$real_dir"
    ${pkgs.coreutils}/bin/chown -R --no-dereference ts-egress:ts-egress "$real_dir"
    if [ ! -L "$link_path" ]; then
      ${pkgs.coreutils}/bin/ln -s private/ts-egress "$link_path"
    fi
  '';
  configFile = (pkgs.formats.json { }).generate "ts-egress.json" (
    {
      inherit (cfg) hostname port dnsUpstream;
      stateDir = "/var/lib/ts-egress";
      authKeyCredential = credential.authKey;
      tags = [ cfg.tag ];
      self = cfg.selfAddresses;
    }
    // lib.optionalAttrs helperEnabled {
      helper.listen = "${cfg.helper.address}:${toString cfg.helper.port}";
    }
    // lib.optionalAttrs cfg.ca.enable {
      ca = {
        certCredential = credential.caCert;
        keyCredential = credential.caKey;
      };
    }
    // lib.optionalAttrs onepasswordEnabled {
      onepassword = {
        inherit (cfg.onepassword) url;
        tokenCredential = credential.connectToken;
      };
    }
    // lib.optionalAttrs brokerEnabled {
      brokerSocket = cfg.broker.socket;
    }
    // lib.optionalAttrs connectorEnabled {
      connector = {
        inherit (cfg.connector) socket authorizeSocket peerUser;
      }
      // lib.optionalAttrs (cfg.connector.authorizeTimeout != null) {
        inherit (cfg.connector) authorizeTimeout;
      }
      // lib.optionalAttrs (cfg.connector.maxConnections != null) {
        inherit (cfg.connector) maxConnections;
      };
    }
  );
  unixSocketPath = lib.types.addCheck lib.types.str (
    p: lib.hasPrefix "/" p && !lib.hasSuffix "/" p && !lib.hasPrefix builtins.storeDir p
  );
  groupName = lib.types.strMatching "[a-z][a-z0-9_-]{0,31}";
  peerUserName = lib.types.addCheck (lib.types.strMatching "[A-Za-z0-9_.-]+") (
    u: u != "." && u != ".."
  );
  # The source file of a credential, by default on the MicroVM host-secrets
  # mount. Never the Nix store, which is world-readable.
  secretPath =
    name: description:
    lib.mkOption {
      type = lib.types.addCheck lib.types.str (
        p: lib.hasPrefix "/" p && !lib.hasPrefix builtins.storeDir p
      );
      default = "/run/host-secrets/${name}";
      description = "${description} Loaded as the systemd credential ${name}.";
    };
in
{
  options.modules.services.ts-egress = {
    enable = lib.mkEnableOption "ts-egress, a Tailscale exit node that decides every flow";

    package = lib.mkPackageOption pkgs "ts-egress" { };

    authKeyFile = secretPath credential.authKey "File holding the Tailscale auth key the node logs in with once.";

    hostname = lib.mkOption {
      type = lib.types.str;
      default = "egress";
      description = "Tailscale hostname of the exit node. Tenants select it with `--exit-node`.";
    };

    tag = lib.mkOption {
      type = lib.types.str;
      default = "tag:egress";
      description = "Tag the exit node advertises. Grants route tenants through it with `via`.";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 41641;
      description = "UDP port of the node's WireGuard and peer-to-peer traffic. The firewall opens it.";
    };

    dnsUpstream = lib.mkOption {
      type = lib.types.str;
      example = "192.0.2.1:53";
      description = "Resolver, as host:port, that ts-egress forwards permitted DNS questions to.";
    };

    selfAddresses = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = ''
        Addresses of this host that ts-egress must deny besides those on its
        interfaces at startup.
      '';
    };

    helper = {
      address = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = ''
          IPv4 address for the allow-only CONNECT proxy that tenants' own
          Tailscale nodes use to reach control and DERP. Null disables it.
        '';
      };
      port = lib.mkOption {
        type = lib.types.port;
        default = 3128;
        description = "Port of the CONNECT helper.";
      };
      interface = lib.mkOption {
        type = lib.types.str;
        description = "Interface the firewall opens the helper on.";
      };
      allowFrom = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        description = "IPv4 source CIDRs the firewall lets reach the helper.";
      };
    };

    ca = {
      enable = lib.mkEnableOption ''
        decryption of flows that match an http rule, with leaves signed by a
        CA that tenants must trust. Without it those flows are denied
      '';
      certFile = secretPath credential.caCert "File holding the PEM CA certificate.";
      keyFile = secretPath credential.caKey "File holding the PEM private key of the CA.";
    };

    onepassword = {
      url = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = ''
          1Password Connect URL that http rules' op:// secrets are fetched
          from. Null leaves only literal secrets. Needs ca.enable.
        '';
      };
      tokenFile = secretPath credential.connectToken "File holding the Connect token.";
    };

    broker = {
      socket = lib.mkOption {
        type = lib.types.nullOr (lib.types.addCheck lib.types.str (lib.hasPrefix "/"));
        default = null;
        example = "/run/ts-broker/decide.sock";
        description = ''
          Unix socket of the credential broker, asked about placeholders no
          http rule lists for callers whose caps carry a broker ceiling.
          Null disables it. Needs onepassword.url.
        '';
      };
      group = lib.mkOption {
        type = lib.types.str;
        default = "ts-broker-clients";
        description = "Group that may write to the broker socket. ts-egress runs with it.";
      };
    };

    connector = {
      enable = lib.mkEnableOption ''
        the local Unix socket connector for household Swamp's Google Calendar
        requests. Runs ts-egress as the static system user ts-egress
      '';
      socket = lib.mkOption {
        type = unixSocketPath;
        default = "/run/ts-egress-connector/connector.sock";
        description = ''
          Absolute path of the local Unix socket ts-egress binds for connector
          requests. Its parent directory is created with mode 2750, owned by
          ts-egress and connector.group.
        '';
      };
      group = lib.mkOption {
        type = groupName;
        default = "ts-egress-connector";
        description = ''
          Group that owns the setgid 2750 connector directory and 0660 socket.
          Only the peerUser service unit should join this group.
        '';
      };
      authorizeSocket = lib.mkOption {
        type = unixSocketPath;
        default = "/run/ts-broker-authorize/authorize.sock";
        description = ''
          Absolute path of ts-broker's authorization Unix socket, asked for a
          per-request bearer token on each validated connector call.
        '';
      };
      authorizeGroup = lib.mkOption {
        type = groupName;
        default = "ts-broker-authorize";
        description = ''
          Group that may traverse the broker authorization socket directory.
          Appended to ts-egress's SupplementaryGroups alongside broker.group.
        '';
      };
      peerUser = lib.mkOption {
        type = peerUserName;
        default = "household-swamp";
        description = ''
          Local Unix user name admitted by SO_PEERCRED on connector.socket.
        '';
      };
      authorizeTimeout = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        example = "2s";
        description = ''
          Optional Go duration string bounding one broker authorization from
          dial to answer. Null keeps ts-egress's 2s default.
        '';
      };
      maxConnections = lib.mkOption {
        type = lib.types.nullOr lib.types.ints.positive;
        default = null;
        example = 16;
        description = ''
          Optional maximum concurrent connector connections. Null keeps
          ts-egress's default of 16.
        '';
      };
    };

    auditOutput = lib.mkOption {
      type = lib.types.str;
      default = "journal";
      example = "append:/var/log/ts-egress/audit.jsonl";
      description = "systemd StandardOutput= for the JSON audit log. Diagnostics go to stderr.";
    };
  };

  config = lib.mkIf cfg.enable {
    modules.motd.units = [ config.systemd.services.ts-egress.name ];
    assertions = [
      {
        assertion = onepasswordEnabled -> cfg.ca.enable;
        message = "modules.services.ts-egress.onepassword injects secrets only into decrypted flows and needs ca.enable.";
      }
      {
        assertion = brokerEnabled -> onepasswordEnabled;
        message = "modules.services.ts-egress.broker names op:// secrets and needs onepassword.url.";
      }
      {
        assertion =
          connectorEnabled
          -> (
            lib.hasPrefix "/run/" connectorDir
            && connectorDir != "/run/"
            && !(lib.hasInfix "/../" "${cfg.connector.socket}/")
            && !(lib.hasInfix "/./" "${cfg.connector.socket}/")
          );
        message = "modules.services.ts-egress.connector.socket must live in a dedicated directory under /run.";
      }
      {
        assertion =
          connectorEnabled
          -> (
            !(lib.hasInfix "/../" "${cfg.connector.authorizeSocket}/")
            && !(lib.hasInfix "/./" "${cfg.connector.authorizeSocket}/")
            && cfg.connector.socket != cfg.connector.authorizeSocket
            && connectorDir != authorizeDir
          );
        message = "modules.services.ts-egress.connector.socket and connector.authorizeSocket must live in distinct normalized directories.";
      }
      {
        assertion =
          (connectorEnabled && brokerEnabled)
          -> (
            cfg.connector.socket != cfg.broker.socket
            && cfg.connector.authorizeSocket != cfg.broker.socket
            && connectorDir != brokerDir
            && authorizeDir != brokerDir
          );
        message = "modules.services.ts-egress.connector sockets must be distinct from broker.socket and its directory.";
      }
      {
        assertion =
          connectorEnabled
          -> (
            cfg.connector.group != "ts-egress"
            && cfg.connector.authorizeGroup != "ts-egress"
            && cfg.connector.group != cfg.connector.authorizeGroup
          );
        message = "modules.services.ts-egress.connector.group and connector.authorizeGroup must be distinct from each other and from ts-egress.";
      }
      {
        assertion =
          (connectorEnabled && brokerEnabled)
          -> (cfg.connector.group != cfg.broker.group && cfg.connector.authorizeGroup != cfg.broker.group);
        message = "modules.services.ts-egress.connector groups must be distinct from broker.group.";
      }
      {
        assertion =
          connectorEnabled -> (cfg.connector.peerUser != "ts-egress" && cfg.connector.peerUser != "root");
        message = "modules.services.ts-egress.connector.peerUser must name a dedicated client user, not ts-egress or root.";
      }
    ];

    users.users = lib.mkIf connectorEnabled {
      ts-egress = {
        isSystemUser = true;
        group = "ts-egress";
      };
    };
    users.groups =
      lib.optionalAttrs brokerEnabled {
        ${cfg.broker.group} = { };
      }
      // lib.optionalAttrs connectorEnabled {
        ts-egress = { };
        ${cfg.connector.group} = { };
        ${cfg.connector.authorizeGroup} = { };
      };

    systemd.tmpfiles.rules = lib.mkIf connectorEnabled [
      "d ${connectorDir} 2750 ts-egress ${cfg.connector.group} -"
    ];

    networking.firewall.allowedUDPPorts = [ cfg.port ];
    networking.nftables.enable = lib.mkIf helperEnabled true;
    networking.firewall.extraInputRules = lib.mkIf helperEnabled ''
      iifname "${cfg.helper.interface}" ip saddr { ${lib.concatStringsSep ", " cfg.helper.allowFrom} } tcp dport ${toString cfg.helper.port} accept
    '';

    systemd.services.ts-egress-state = lib.mkIf connectorEnabled {
      description = "Prepare private state directory for ts-egress";
      unitConfig.RequiresMountsFor = [ "/var/lib" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = prepareStateDir;
      };
    };

    systemd.services.ts-egress = {
      description = "Tailscale exit-node egress";
      wantedBy = [ "multi-user.target" ];
      wants = [ "network-online.target" ];
      requires = lib.mkIf connectorEnabled [ "ts-egress-state.service" ];
      after = [ "network-online.target" ] ++ lib.optional connectorEnabled "ts-egress-state.service";
      startLimitIntervalSec = 0;
      unitConfig = lib.mkIf connectorEnabled {
        RequiresMountsFor = [ "/var/lib" ];
      };
      serviceConfig = {
        ExecStart = "${lib.getExe cfg.package} -config ${configFile}";
        # A missing source file keeps the unit from starting.
        LoadCredential = [
          "${credential.authKey}:${cfg.authKeyFile}"
        ]
        ++ lib.optionals cfg.ca.enable [
          "${credential.caCert}:${cfg.ca.certFile}"
          "${credential.caKey}:${cfg.ca.keyFile}"
        ]
        ++ lib.optional onepasswordEnabled "${credential.connectToken}:${cfg.onepassword.tokenFile}";
        SupplementaryGroups =
          lib.optional brokerEnabled cfg.broker.group
          ++ lib.optional connectorEnabled cfg.connector.authorizeGroup;
        StandardOutput = cfg.auditOutput;
        Restart = "always";
        RestartSec = 2;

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
        UMask = "0077";
      }
      // (
        if connectorEnabled then
          {
            User = "ts-egress";
            Group = "ts-egress";
            RemoveIPC = true;
            TemporaryFileSystem = "/var/lib/private:ro,mode=0711";
            BindPaths = [ "/var/lib/private/ts-egress" ];
            ReadWritePaths = [ connectorDir ];
          }
        else
          {
            DynamicUser = true;
            StateDirectory = "ts-egress";
          }
      );
    };
  };
}
