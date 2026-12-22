{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.household-swamp;
  inherit (import ../../config/moot-lan.nix) nodes;
  inherit (config.repo.secrets.global.domain) tailnet;
  frontHost = "${nodes.swamp}.${tailnet}";
  operator = "Ramblurr@github";
  members = (import ../../config/moot-members.nix).homestead;
  onepassword = config.modules.services.onepassword-systemd-credentials;
  tls = import ../../configs/home-ops/onepassword-connect-tls.nix;
  swamp = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.swamp;

  unit = "household-swamp";
  syncUnit = "${unit}-sync";
  installUnit = "${unit}-install";
  installDir = "/var/lib/${installUnit}";
  installInput = "/run/${installUnit}-input";
  installInputs = {
    ".swamp.yaml" = ".swamp.yaml";
    "upstream_extensions.json" = "extensions/models/upstream_extensions.json";
  };
  inherit (cfg) secretsDir;
  frontUnit = "moot-lan-swamp";
  proxyUnit = config.modules.services.mootLanFronts.swamp.proxy.unit;
  memoryGroup = "${unit}-memory";
  memoryDir = "/run/household-hindsight";
  groupName = lib.types.strMatching "[a-z][a-z0-9_-]{0,31}";
  connectorGroups =
    lib.optional (cfg.connectors.brokerGroup != null) cfg.connectors.brokerGroup
    ++ lib.optional (cfg.connectors.egressGroup != null) cfg.connectors.egressGroup;
  serverSupplementaryGroups =
    lib.optional (cfg.memoryPeer != null) memoryGroup
    ++ lib.optionals cfg.connectors.enable connectorGroups;
  reservedConnectorGroups = [
    unit
    syncUnit
    memoryGroup
    "ts-broker"
    "ts-broker-clients"
    "ts-broker-authorize"
    "ts-egress"
  ];
  stateDir = "/var/lib/${unit}";
  syncDir = "/var/lib/${syncUnit}";
  releasesDir = "/var/lib/${unit}-releases";
  current = "${releasesDir}/current";
  staging = "${releasesDir}/.new";
  repoState = "${stateDir}/repo-swamp";
  forge = "https://git.${config.repo.secrets.global.domain.home}/sc";
  repos = [
    "household"
    "swamp-extensions"
  ];
  port = 3414;
  serveUrl = "ws://127.0.0.1:${toString port}";

  connectUrl = tls.url (builtins.head config.site.net.mgmt.hosts4.onepassword-connect);

  references = {
    ${unit}.swamp-api-key = "op://home-ops-prod/${unit}/swamp-api-key";
    ${installUnit}.swamp-api-key = "op://home-ops-prod/${unit}/swamp-api-key";
    ${syncUnit}.forgejo-token = "op://home-ops-prod/${unit}/forgejo-token";
    ${frontUnit}.ts-authkey = "op://home-ops-prod/moot-swamp/auth-key";
  };
  credentials = lib.recursiveUpdate references {
    ${unit}.op-connect-token = cfg.connectTokenFile;
  };
  shareFile = service: id: "${service}-${id}";
  shareFiles = lib.concatMapAttrs (
    service: ids: lib.mapAttrs' (id: ref: lib.nameValuePair (shareFile service id) ref) ids
  ) credentials;
  fromShare =
    service:
    lib.mapAttrsToList (
      id: _: "${id}:${cfg.hostSecrets}/${shareFile service id}"
    ) credentials.${service};
  onHost = cfg.hostSecrets == null;

  op = pkgs.writeShellScriptBin "op" ''
    OP_CONNECT_TOKEN=$(< "''${CREDENTIALS_DIRECTORY:?}/op-connect-token")
    export OP_CONNECT_TOKEN
    export OP_CONNECT_HOST=${lib.escapeShellArg connectUrl}
    ${lib.concatLines (
      lib.mapAttrsToList (k: v: "export ${k}=${lib.escapeShellArg v}") (
        tls.trustEnvironment pkgs onepassword.connectCertificate
      )
    )}
    exec ${lib.getExe onepassword.package} "$@"
  '';

  environment = {
    HOME = stateDir;
    SWAMP_NO_TELEMETRY = "1";
    SWAMP_NO_INBOX_NOTICE = "1";
    SWAMP_NO_UPDATE_CHECK = "1";
  };

  lock = "/run/${unit}-pair.lock";
  holdLock = ''
    exec 9<${lock}
    if ! flock --nonblock 9; then
      echo "A household swamp sync or activation is running; start this again when it ends." >&2
      exit 1
    fi
  '';

  sync = pkgs.writeShellScript syncUnit ''
    set -euo pipefail
    ${holdLock}
    GIT_CONFIG_VALUE_0="Authorization: token $(< "$CREDENTIALS_DIRECTORY/forgejo-token")"
    export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=http.extraHeader GIT_CONFIG_VALUE_0
    cd ${syncDir}
    pair=""
    for repo in ${lib.escapeShellArgs repos}; do
      [ -d "clones/$repo.git" ] || git clone --quiet --bare ${forge}/"$repo".git "clones/$repo.git"
      git -C "clones/$repo.git" fetch --quiet origin +main:main
      rev=$(git -C "clones/$repo.git" rev-parse main)
      pair=''${pair:+$pair-}$rev
      active=$(awk -v r="$repo" '$1 == r { print $2 }' ${current}/revisions 2>/dev/null || true)
      echo "$repo: ''${active:-none} -> $rev"
      if [ -n "$active" ]; then
        git -C "clones/$repo.git" log --oneline "$active..$rev"
      fi
    done
    echo "Review the commits above, then: systemctl start ${unit}-activate@$pair"
  '';

  uploadPack = lib.escapeShellArg "${lib.getExe' pkgs.util-linux "setpriv"} --reuid=${syncUnit} --regid=${syncUnit} --clear-groups ${lib.getExe' pkgs.git "git-upload-pack"}";

  activate = pkgs.writeShellScript "${unit}-activate" ''
    set -euo pipefail
    ${holdLock}
    install -d -m 0750 -o root -g ${unit} ${releasesDir}
    if [[ ! $1 =~ ^([0-9a-f]{40})-([0-9a-f]{40})$ ]]; then
      echo "Start ${unit}-activate@<household commit>-<swamp-extensions commit>, both full IDs." >&2
      exit 1
    fi
    household=''${BASH_REMATCH[1]} extensions=''${BASH_REMATCH[2]}
    release=${releasesDir}/''${household:0:12}-''${extensions:0:12}
    new=${staging}

    snapshot() {
      local repo=$1 rev=$2 git=$new/git/$1.git
      git init --quiet --bare "$git"
      git -C "$git" -c transfer.fsckObjects=true fetch --quiet --no-tags \
        --upload-pack=${uploadPack} ${syncDir}/clones/"$repo".git +main:main
      if ! git -C "$git" merge-base --is-ancestor "$rev" main 2>/dev/null; then
        echo "$repo $rev is not on the main the last sync fetched." >&2
        exit 1
      fi
      mkdir "$new/$repo"
      git -C "$git" archive "$rev" | tar -x -C "$new/$repo"
      echo "$repo $rev" >> "$new/revisions"
    }

    refuse_symlinks() {
      local links
      links=$(find "$new" -type l -print -quit)
      if [ -n "$links" ]; then
        echo "The pair holds a symlink; refusing it:" >&2
        find "$new" -type l >&2
        exit 1
      fi
    }

    if [ ! -e "$release" ]; then
      rm -rf "$new"
      mkdir -m 0700 "$new"
      snapshot household "$household"
      snapshot swamp-extensions "$extensions"
      rm -rf "$new/git"
      refuse_symlinks
      for input in ${lib.escapeShellArgs (lib.attrValues installInputs)}; do
        if [ ! -f "$new/household/$input" ]; then
          echo "household/$input is not a regular file; refusing the pair." >&2
          exit 1
        fi
      done
      systemctl start ${installUnit}.service
      cp -R ${installDir}/repo/.swamp/pulled-extensions "$new/pulled-extensions"
      refuse_symlinks
      mkdir "$new/household/.swamp"
      chown -R root:${unit} "$new"
      chmod -R u=rwX,g=rX,o= "$new"
      mv -T "$new" "$release"
    fi
    if [ "$(< "$release/revisions")" != "$(printf 'household %s\nswamp-extensions %s' "$household" "$extensions")" ]; then
      echo "$release holds other commits than the ones asked for." >&2
      exit 1
    fi
    switch_to() {
      ln -sfn "$1" ${current}.new
      mv -T ${current}.new ${current}
    }
    previous=$(readlink ${current} || true)
    systemctl stop ${unit}.service
    switch_to "''${release##*/}"
    if ! systemctl start ${unit}.service; then
      echo "The server did not become ready on ''${release##*/}; switching back to ''${previous:-no pair}." >&2
      systemctl stop ${unit}.service
      if [ -n "$previous" ]; then
        switch_to "$previous"
        systemctl start ${unit}.service || echo "The server did not become ready on $previous either." >&2
      else
        rm ${current}
      fi
      exit 1
    fi
    cat ${current}/revisions
  '';

  waitReady = pkgs.writeShellScript "${unit}-wait-ready" ''
    until ${lib.getExe pkgs.curl} -fs -o /dev/null http://127.0.0.1:${toString port}/ready; do
      sleep 1
    done
  '';

  installPinned = pkgs.writeShellScript installUnit ''
    set -euo pipefail
    cd ${installDir}
    rm -rf repo
    mkdir -p repo/.swamp repo/extensions/models
    cp ${installInput}/.swamp.yaml repo/
    cp ${installInput}/upstream_extensions.json repo/extensions/models/
    cd repo
    swamp extension install --json
  '';

  serve = pkgs.writeShellScript "${unit}-serve" ''
    repo=$(readlink -f ${current})/household
    exec ${
      lib.escapeShellArgs [
        (lib.getExe swamp)
        "serve"
        "--host"
        "127.0.0.1"
        "--port"
        (toString port)
        "--auth-mode"
        "token"
        "--admins"
        "user:casey"
        "--approve-requires-explicit-grant"
        "--tag-requires-explicit-grant"
        "--steps-require-explicit-grant"
        "--auto-resume"
        "--mcp"
        "--dashboard"
        "--trusted-hosts"
        frontHost
        "--dashboard-idle-timeout"
        "30d"
        "--shutdown-drain-timeout"
        "5m"
      ]
    } --repo-dir "$repo"
  '';

  admin = pkgs.writeShellScriptBin unit ''
    set -eu
    pid=$(systemctl show -P MainPID ${unit}.service)
    if [ "$(id -u)" != 0 ] || [ "$pid" = 0 ]; then
      echo "Run as root while ${unit}.service is running: sudo ${unit} <swamp arguments>" >&2
      exit 1
    fi
    if [ -s ${secretsDir}/admin-token ]; then
      SWAMP_SERVER_TOKEN=$(< ${secretsDir}/admin-token)
      export SWAMP_SERVE_URL=${serveUrl} SWAMP_SERVER_TOKEN
    else
      case "''${1:-}" in
        workflow | behavior | model)
          echo "No admin token, so this would run outside the server; see First setup in the household-swamp doc." >&2
          exit 1
          ;;
      esac
    fi
    export SWAMP_API_KEY_FILE=/run/credentials/${unit}.service/swamp-api-key ${
      lib.concatStringsSep " " (lib.mapAttrsToList (k: v: "${k}=${v}") environment)
    }
    exec ${lib.getExe' pkgs.util-linux "nsenter"} --target "$pid" --mount -- \
      ${lib.getExe' pkgs.coreutils "env"} --chdir="$(readlink -f ${current})/household" \
      ${lib.getExe' pkgs.util-linux "setpriv"} --reuid=${unit} --regid=${unit} --init-groups \
      ${lib.getExe swamp} "$@"
  '';

  endpoints =
    description:
    lib.mkOption {
      type = lib.types.nonEmptyListOf (
        lib.types.submodule {
          options = {
            address = lib.mkOption { type = lib.types.str; };
            port = lib.mkOption { type = lib.types.port; };
          };
        }
      );
      inherit description;
    };
  private4 = [
    "10.0.0.0/8"
    "172.16.0.0/12"
    "192.168.0.0/16"
    "169.254.0.0/16"
    "100.64.0.0/10"
  ];
  private6 = [
    "fc00::/7"
    "fe80::/10"
  ];
  nftSet =
    name: entries:
    let
      pairs = lib.unique (map (e: "${e.address} . ${toString e.port}") entries);
    in
    ''
      set ${name} {
        type ipv4_addr . inet_service
        elements = { ${lib.concatStringsSep ", " pairs} }
      }
    '';
  lanRoutes = lan: ''
    ${nftSet "server" lan.server}
    ${nftSet "sync" lan.sync}
    ${nftSet "guarded" (lan.server ++ lan.sync)}
    chain output {
      type filter hook output priority filter; policy accept;
      oifname "lo" accept
      meta skuid ${unit} ip daddr . tcp dport @server accept
      meta skuid ${syncUnit} ip daddr . tcp dport @sync accept
      ip daddr . th dport @guarded counter reject comment "household swamp LAN endpoints, other users"
      meta skuid ${syncUnit} counter reject comment "household swamp sync, not its forge"
      meta skuid ${unit} ip daddr { ${lib.concatStringsSep ", " private4} } counter reject comment "household swamp server, other private"
      meta skuid ${unit} ip6 daddr { ${lib.concatStringsSep ", " private6} } counter reject comment "household swamp server, other private"
    }
  '';

  hardening = {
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
    RestrictRealtime = true;
    RestrictSUIDSGID = true;
    LockPersonality = true;
    RestrictAddressFamilies = [
      "AF_INET"
      "AF_INET6"
      "AF_UNIX"
      "AF_NETLINK"
    ];
    UMask = "0077";
  };
in
{
  options.modules.services.household-swamp = {
    host = lib.mkOption {
      type = lib.types.enum [
        "debord"
        "ward"
      ];
      default = (import ../../config/household-swamp.nix).host;
      description = ''
        The one machine that runs the household swamp server, its sync,
        install and activation units, and the moot-swamp front. Set in
        config/household-swamp.nix, which every machine that runs or admits
        the server reads, so the server and its front never run on two and
        dewey admits the machine that has them.
      '';
    };
    secretsDir = lib.mkOption {
      type = lib.types.str;
      description = "Root-only directory of admin-token and one token-<member> per member.";
    };
    connectTokenFile = lib.mkOption {
      type = lib.types.str;
      default = "/persist/etc/op-connect-token-household-swamp";
      description = ''
        The server's own 1Password Connect token, a root-owned file on
        debord, placed outside Nix. The server unit loads it on debord; on a
        guest debord copies it into the share at hostSecrets.
      '';
    };
    hostSecrets = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Where a MicroVM guest mounts the share debord fills from shareFiles.
        When set, each unit loads only its own files from it, named
        <unit>-<credential ID>, in place of 1Password lookups on the host.
      '';
    };
    memoryPeer = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "moot-hindsight.example.ts.net";
      description = ''
        With a name, the server reaches household memory as the moot-swamp
        node through the front's peerHTTPS socket to that peer, mounted
        where the definitions expect household-hindsight's socket. Without
        one, the host provides household-hindsight itself.
      '';
    };
    limits = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      example = {
        MemoryMax = "1G";
        CPUQuota = "150%";
      };
      description = "systemd resource controls of household-swamp.slice, which holds the server, sync, install and activation.";
    };
    lan = lib.mkOption {
      type = lib.types.nullOr (
        lib.types.submodule {
          options = {
            server = endpoints "LAN endpoints the server's user reaches: its behaviors, its 1Password lookups and the admin CLI.";
            sync = endpoints "LAN endpoints the sync unit fetches the repositories from.";
          };
        }
      );
      default = null;
      description = ''
        With endpoints, no other user on the machine reaches the server's or
        the sync unit's endpoints, which on ward includes everything ts-egress
        relays for the steads. The server's user reaches no other private
        address, sync nothing but its endpoints, and the dynamic installer no
        private address. Null adds no rules.
      '';
    };
    shareFiles = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = shareFiles;
      readOnly = true;
      description = "Source of each file the units load from hostSecrets, by file name: a 1Password reference or a debord file.";
    };
    connectors = {
      enable = lib.mkEnableOption ''
        unit-scoped supplementary groups on the household-swamp server unit for
        local ts-broker and ts-egress connector sockets
      '';
      brokerGroup = lib.mkOption {
        type = lib.types.nullOr groupName;
        default = "ts-broker-connector";
        description = ''
          Group granting household-swamp.service traversal of ts-broker's
          connector and setup socket directory. Null omits it.
        '';
      };
      egressGroup = lib.mkOption {
        type = lib.types.nullOr groupName;
        default = "ts-egress-connector";
        description = ''
          Group granting household-swamp.service traversal of ts-egress's local
          connector socket directory. Null omits it.
        '';
      };
    };
  };

  config = lib.mkIf (cfg.host == config.networking.hostName) (
    lib.mkMerge [
      {
        assertions = [
          {
            assertion = cfg.connectors.enable -> connectorGroups != [ ];
            message = "modules.services.household-swamp.connectors.enable requires at least one of brokerGroup or egressGroup.";
          }
          {
            assertion = cfg.connectors.enable -> lib.allUnique connectorGroups;
            message = "modules.services.household-swamp.connectors brokerGroup and egressGroup must be distinct.";
          }
          {
            assertion =
              cfg.connectors.enable -> lib.all (g: !(lib.elem g reservedConnectorGroups)) connectorGroups;
            message = "modules.services.household-swamp.connectors groups must be dedicated connector groups.";
          }
        ];
        users.users.${unit} = {
          isSystemUser = true;
          group = unit;
          home = stateDir;
        };
        users.groups.${unit} = { };
        users.users.${syncUnit} = {
          isSystemUser = true;
          group = syncUnit;
          extraGroups = [ unit ];
        };
        users.groups.${syncUnit} = { };

        environment.systemPackages = [ admin ];
        systemd.tmpfiles.rules = [
          "d ${secretsDir} 0700 root root -"
          "f ${lock} 0644 root root -"
        ];

        systemd.services.${unit} = {
          description = "Household swamp server for the family assistants";
          wantedBy = [ "multi-user.target" ];
          wants = [ "network-online.target" ];
          after = [ "network-online.target" ];
          unitConfig.ConditionPathExists = "${current}/revisions";
          path = [
            op
            pkgs.deno
            pkgs.ghostscript
            pkgs.git
            pkgs.spel
            pkgs.which
          ];
          environment = environment // {
            SWAMP_API_KEY_FILE = "%d/swamp-api-key";
          };
          startLimitIntervalSec = 0;
          serviceConfig = {
            ExecStart = serve;
            ExecStartPost = waitReady;
            TimeoutStartSec = "3min";
            LoadCredential = lib.mkIf onHost [ "op-connect-token:${cfg.connectTokenFile}" ];
            Restart = "always";
            RestartSec = 10;
            TimeoutStopSec = "6m";
            KillMode = "mixed";

            User = unit;
            Group = unit;
            StateDirectory = [
              unit
              "${unit}/repo-swamp"
            ];
            StateDirectoryMode = "0700";
            BindPaths = [ "${repoState}:${current}/household/.swamp" ];
            BindReadOnlyPaths = [
              "${current}/pulled-extensions:${current}/household/.swamp/pulled-extensions"
            ];
          }
          // lib.optionalAttrs (serverSupplementaryGroups != [ ]) {
            SupplementaryGroups = serverSupplementaryGroups;
          }
          // hardening;
        };

        systemd.services.${syncUnit} = {
          description = "Stage main of both household swamp repos as one pair";
          path = [
            pkgs.git
            pkgs.gawk
            pkgs.util-linux
          ];
          serviceConfig = {
            Type = "oneshot";
            ExecStart = sync;
            User = syncUnit;
            Group = syncUnit;
            StateDirectory = syncUnit;
            StateDirectoryMode = "0700";
          }
          // hardening;
        };

        systemd.services.${installUnit} = {
          description = "Fetch the extensions a household swamp pair pins";
          path = [ swamp ];
          environment = environment // {
            HOME = installDir;
            SWAMP_API_KEY_FILE = "%d/swamp-api-key";
          };
          serviceConfig = {
            Type = "oneshot";
            ExecStart = installPinned;
            DynamicUser = true;
            StateDirectory = installUnit;
            StateDirectoryMode = "0700";
            TemporaryFileSystem = "${installInput}:ro";
            BindReadOnlyPaths = lib.mapAttrsToList (
              name: path: "${staging}/household/${path}:${installInput}/${name}"
            ) installInputs;
          }
          // hardening;
        };

        systemd.services.${proxyUnit}.serviceConfig.LoadCredential = map (
          member: "token-${member.id}:${secretsDir}/token-${member.id}"
        ) members;

        systemd.services."${unit}-activate@" = {
          description = "Switch the household swamp server to the pair %i";
          path = [
            pkgs.git
            pkgs.gnutar
            pkgs.util-linux
            config.systemd.package
          ];
          environment.HOME = "/var/empty";
          serviceConfig = {
            Type = "oneshot";
            ExecStart = "${activate} %i";
          };
        };

        modules.services.mootLanFronts.swamp = {
          hostname = nodes.swamp;
          user = "moot-swamp";
          tag = "tag:moot-swamp";
          authKey = credentials.${frontUnit}.ts-authkey;
          nodeUsers = {
            tag = "tag:moot-homestead";
            names = map (member: member.name) members;
          };
          proxy.site = ''
            @encoded expression `{http.request.uri}.matches('(?i)%2e|%2f|%5c|\\.\\.')`
            @operator header Tailscale-User-Login ${operator}
            @origin header Origin *

            handle @operator {
              reverse_proxy 127.0.0.1:${toString port}
            }
            handle @encoded {
              respond 403
            }
            handle @origin {
              respond 403
            }
            ${lib.concatMapStrings (
              member:
              let
                memberProxy = ''
                  reverse_proxy 127.0.0.1:${toString port} {
                    header_up Host {upstream_hostport}
                    header_up Authorization "Bearer {file./run/credentials/${proxyUnit}.service/token-${member.id}}"
                    header_up -Cookie
                    header_up -X-Forwarded-For
                    header_up -X-Forwarded-Proto
                    header_up -X-Forwarded-Host
                    header_down -Set-Cookie
                    flush_interval -1
                  }
                '';
              in
              ''
                @${member.id} {
                  header Tailscale-Node-User ${member.name}
                  method POST
                  path /mcp
                }
                handle @${member.id} {
                  ${memberProxy}
                }
                @${member.id}-ws {
                  header Tailscale-Node-User ${member.name}
                  method GET
                  path /
                  header Connection *Upgrade*
                  header_regexp Upgrade (?i)^websocket$
                }
                handle @${member.id}-ws {
                  ${memberProxy}
                }
                @${member.id}-stream {
                  header Tailscale-Node-User ${member.name}
                  path /mcp
                }
                handle @${member.id}-stream {
                  header Allow POST
                  respond 405
                }
              ''
            ) members}
            handle {
              respond 403
            }
          '';
        };
      }
      (lib.mkIf config.modules.impermanence.enable {
        environment.persistence."/persist".directories = [
          stateDir
          syncDir
          {
            directory = releasesDir;
            mode = "0750";
          }
        ];
      })
      (lib.mkIf onHost {
        modules.services.onepassword-systemd-credentials.consumers = removeAttrs references [ frontUnit ];
      })
      (lib.mkIf (!onHost) {
        systemd.services = lib.mapAttrs (service: _: {
          unitConfig.RequiresMountsFor = [ cfg.hostSecrets ];
          serviceConfig.LoadCredential = fromShare service;
        }) credentials;
      })
      (lib.mkIf (cfg.memoryPeer != null) {
        users.groups.${memoryGroup} = { };
        modules.services.mootLanFronts.swamp.peerHTTPS = {
          peer = cfg.memoryPeer;
          group = memoryGroup;
        };
        systemd.services.${unit}.serviceConfig = {
          BindReadOnlyPaths = [
            "${dirOf config.modules.services.mootLanFronts.swamp.peerHTTPS.socket}:${memoryDir}"
          ];
        };
      })
      (lib.mkIf cfg.connectors.enable {
        users.groups = lib.genAttrs connectorGroups (_: { });
      })
      (lib.mkIf (cfg.limits != { }) {
        systemd.slices.${unit} = {
          description = "Household swamp server, its sync, install and activation";
          sliceConfig = cfg.limits;
        };
        systemd.services =
          lib.genAttrs
            [
              unit
              syncUnit
              installUnit
              "${unit}-activate@"
            ]
            (_: {
              serviceConfig.Slice = "${unit}.slice";
            });
      })
      (lib.mkIf (cfg.lan != null) {
        networking.nftables = {
          enable = true;
          tables.${unit} = {
            family = "inet";
            content = lanRoutes cfg.lan;
          };
          preCheckRuleset = ''
            sed -i -e 's/skuid ${unit} /skuid nobody /' -e 's/skuid ${syncUnit} /skuid nobody /' ruleset.conf
          '';
        };
        systemd.services.${installUnit}.serviceConfig.IPAddressDeny = private4 ++ private6;
      })
    ]
  );
}
