{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.mootLanFronts;
  inherit (import ../../config/moot-lan.nix) tag;
  authKeyCredential = "ts-authkey";

  frontModule =
    { name, config, ... }:
    {
      options = {
        hostname = lib.mkOption {
          type = lib.types.strMatching "[a-z][a-z0-9-]{0,62}";
          description = "Tailnet node name; the front serves https://<hostname>.<tailnet>.";
        };
        upstream = lib.mkOption {
          type = lib.types.str;
          example = "unix:/run/app/http.sock";
          description = "Where ts-plug sends each request: ip:port, or unix:<absolute path>.";
        };
        tag = lib.mkOption {
          type = lib.types.strMatching "tag:[a-z0-9-]+";
          default = tag;
          description = "ACL tag the front's node advertises; its auth key must allow it.";
        };
        user = lib.mkOption {
          type = lib.types.strMatching "[a-z][a-z0-9-]{0,31}";
          default = "moot-lan";
          description = ''
            User and group the front's ts-plug runs as. Its proxy's socket
            is reachable only by this group, so a front with a user of its
            own cannot be reached from another front's ts-plug.
          '';
        };
        authKey = lib.mkOption {
          type = lib.types.strMatching "op://.+";
          default = "op://home-ops-prod/moot-lan/auth-key";
          description = "1Password reference of the Tailscale auth key the node logs in with.";
        };
        ssh = lib.mkOption {
          default = null;
          description = ''
            SSH on the node's tailnet port 22. Each session from a caller
            carrying one of allowTags gets its own TCP connection to upstream as
            its stdin and stdout; every other caller is refused.
          '';
          type = lib.types.nullOr (
            lib.types.submodule {
              options = {
                upstream = lib.mkOption {
                  type = lib.types.str;
                  example = "10.0.0.5:22";
                  description = "TCP ip:port each session is piped to.";
                };
                allowTags = lib.mkOption {
                  type = lib.types.nonEmptyListOf (lib.types.strMatching "tag:[a-z0-9-]+");
                  description = "ACL tags whose nodes may open sessions.";
                };
              };
            }
          );
        };
        nodeUsers = lib.mkOption {
          default = null;
          description = ''
            Callers that reach the upstream with Tailscale-Node-User set to
            the first label of their node name: those carrying tag whose
            label is in names. Every other caller has it empty.
          '';
          type = lib.types.nullOr (
            lib.types.submodule {
              options = {
                tag = lib.mkOption {
                  type = lib.types.str;
                  example = "tag:moot-wright";
                  description = "ACL tag the caller's node must carry.";
                };
                names = lib.mkOption {
                  type = lib.types.nonEmptyListOf (lib.types.strMatching "[a-z0-9][a-z0-9-]*");
                  description = "Node name labels that may become a Tailscale-Node-User.";
                };
              };
            }
          );
        };
        proxy = lib.mkOption {
          default = null;
          description = ''
            A Caddy of the front's own as its upstream, apart from the host's
            main Caddy: its own unit with its own credentials, with the admin
            API off, listening on a Unix socket only the front's group (its
            ts-plug) can reach, so no other local process can send it
            requests.
          '';
          type = lib.types.nullOr (
            lib.types.submodule (
              { config, ... }:
              {
                options = {
                  site = lib.mkOption {
                    type = lib.types.lines;
                    description = "Caddyfile directives of the proxy's one site: its matchers and handle blocks.";
                  };
                  credentials = lib.mkOption {
                    type = lib.types.attrsOf (lib.types.strMatching "op://.+");
                    default = { };
                    description = ''
                      1Password references the proxy loads as systemd credentials,
                      by credential ID; their paths are in
                      modules.services.onepassword-systemd-credentials.creds.<unit>.
                    '';
                  };
                  unit = lib.mkOption {
                    type = lib.types.str;
                    default = "moot-${name}-proxy";
                    readOnly = true;
                    description = "The proxy's systemd service name.";
                  };
                  socket = lib.mkOption {
                    type = lib.types.str;
                    default = "/run/${config.unit}/http.sock";
                    readOnly = true;
                    description = "The Unix socket the proxy listens on.";
                  };
                };
              }
            )
          );
        };
        unit = lib.mkOption {
          type = lib.types.str;
          default = "moot-lan-${name}";
          readOnly = true;
          description = "The front's systemd service name.";
        };
      };
      config.upstream = lib.mkIf (config.proxy != null) "unix:${config.proxy.socket}";
    };

  hardening = {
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
  };

  frontService =
    front:
    let
      stateDir = "/var/lib/${front.unit}";
      start = pkgs.writeShellScript "${front.unit}-start" ''
        set -eu
        TS_AUTHKEY=$(< "$CREDENTIALS_DIRECTORY/${authKeyCredential}")
        export TS_AUTHKEY
        exec ${
          lib.escapeShellArgs (
            [
              (lib.getExe pkgs.ts-plug)
              "-hostname"
              front.hostname
              "-advertise-tags"
              front.tag
              "-dir"
              stateDir
              "-https-port"
              "443:${front.upstream}"
              "-response-header-timeout"
              "0"
            ]
            ++ lib.optionals (front.nodeUsers != null) [
              "-node-user-tag"
              front.nodeUsers.tag
              "-node-users"
              (lib.concatStringsSep "," front.nodeUsers.names)
            ]
            ++ lib.optionals (front.ssh != null) [
              "-ssh-stdio"
              front.ssh.upstream
              "-ssh-allow-tags"
              (lib.concatStringsSep "," front.ssh.allowTags)
            ]
          )
        }
      '';
    in
    {
      description = "Tailnet front ${front.hostname} for the Moot agent VMs";
      wantedBy = [ "multi-user.target" ];
      wants = [ "network-online.target" ];
      after = [ "network-online.target" ];
      startLimitIntervalSec = 0;
      serviceConfig = {
        ExecStart = start;
        Restart = "always";
        RestartSec = 5;

        User = front.user;
        Group = front.user;
        StateDirectory = front.unit;
        StateDirectoryMode = "0700";
        UMask = "0077";
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
          "AF_NETLINK"
        ];
      }
      // hardening;
    };

  proxyService =
    front:
    let
      inherit (front.proxy) unit;
      caddyfile = pkgs.writeText "${unit}.Caddyfile" ''
        {
          admin off
          persist_config off
          auto_https off
        }

        http:// {
          bind unix/${front.proxy.socket}|0222

          ${front.proxy.site}
        }
      '';
    in
    {
      description = "Proxy behind the ${front.hostname} tailnet front";
      wantedBy = [ "multi-user.target" ];
      startLimitIntervalSec = 0;
      serviceConfig = {
        ExecStart = "${lib.getExe pkgs.caddy} run --adapter caddyfile --config ${caddyfile}";
        Restart = "always";
        RestartSec = 5;

        DynamicUser = true;
        Group = front.user;
        RuntimeDirectory = unit;
        RuntimeDirectoryMode = "0750";
        Environment = [
          "XDG_CONFIG_HOME=%t/${unit}"
          "XDG_DATA_HOME=%t/${unit}"
        ];
        UMask = "0077";
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
        ];
      }
      // hardening;
    };

  proxied = lib.filterAttrs (_: front: front.proxy != null) cfg;
in
{
  options.modules.services.mootLanFronts = lib.mkOption {
    type = lib.types.attrsOf (lib.types.submodule frontModule);
    default = { };
    description = ''
      LAN services the Moot agent VMs reach over the tailnet. Each front is
      its own ts-plug node, tagged ${tag} unless it names its own tag, with a
      Tailscale HTTPS certificate. The tailnet policy decides which callers
      reach it.
    '';
  };

  config = lib.mkIf (cfg != { }) {
    users = lib.mkMerge (
      map (user: {
        users.${user} = {
          isSystemUser = true;
          group = user;
        };
        groups.${user} = { };
      }) (lib.unique (lib.mapAttrsToList (_: front: front.user) cfg))
    );

    modules.services.onepassword-systemd-credentials.consumers =
      lib.mapAttrs' (_: front: lib.nameValuePair front.unit { ${authKeyCredential} = front.authKey; }) cfg
      // lib.mapAttrs' (_: front: lib.nameValuePair front.proxy.unit front.proxy.credentials) (
        lib.filterAttrs (_: front: front.proxy.credentials != { }) proxied
      );

    environment.persistence."/persist".directories = lib.mapAttrsToList (
      _: front: "/var/lib/${front.unit}"
    ) cfg;

    systemd.services =
      lib.mapAttrs' (_: front: lib.nameValuePair front.unit (frontService front)) cfg
      // lib.mapAttrs' (_: front: lib.nameValuePair front.proxy.unit (proxyService front)) proxied;
  };
}
