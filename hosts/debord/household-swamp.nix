{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  members = (import ../../config/moot-members.nix).homestead;
  onepassword = config.modules.services.onepassword-systemd-credentials;
  tls = import ../../configs/home-ops/onepassword-connect-tls.nix;
  swamp = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.swamp;

  unit = "household-swamp";
  syncUnit = "${unit}-sync";
  stateDir = "/var/lib/${unit}";
  syncDir = "/var/lib/${syncUnit}";
  releasesDir = "/var/lib/${unit}-releases";
  current = "${releasesDir}/current";
  repoState = "${stateDir}/repo-swamp";
  forge = "https://git.${config.repo.secrets.global.domain.home}/sc";
  repos = [
    "household"
    "swamp-extensions"
  ];
  port = 3414;
  serveUrl = "ws://127.0.0.1:${toString port}";

  connect = {
    tokenFile = "/persist/etc/op-connect-token-household-swamp";
    url = tls.url (builtins.head config.site.net.mgmt.hosts4.onepassword-connect);
  };

  op = pkgs.writeShellScriptBin "op" ''
    OP_CONNECT_TOKEN=$(< "''${OP_CONNECT_TOKEN_FILE:-''${CREDENTIALS_DIRECTORY:?}/op-connect-token}")
    export OP_CONNECT_TOKEN
    export OP_CONNECT_HOST=${lib.escapeShellArg connect.url}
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

  sync = pkgs.writeShellScript syncUnit ''
    set -euo pipefail
    GIT_CONFIG_VALUE_0="Authorization: token $(< "$CREDENTIALS_DIRECTORY/forgejo-token")"
    export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=http.extraHeader GIT_CONFIG_VALUE_0
    cd ${syncDir}
    revs=""
    for repo in ${lib.escapeShellArgs repos}; do
      [ -d "clones/$repo.git" ] || git clone --quiet --bare ${forge}/"$repo".git "clones/$repo.git"
      git -C "clones/$repo.git" fetch --quiet origin +main:main
      revs="$revs $repo:$(git -C "clones/$repo.git" rev-parse main)"
    done
    rm -rf staged.new
    mkdir staged.new
    for pair in $revs; do
      repo=''${pair%%:*} rev=''${pair#*:}
      mkdir "staged.new/$repo"
      git -C "clones/$repo.git" archive "$rev" | tar -x -C "staged.new/$repo"
      echo "$repo $rev" >> staged.new/revisions
      active=$(awk -v r="$repo" '$1 == r { print $2 }' ${current}/revisions 2>/dev/null || true)
      echo "$repo: ''${active:-none} -> $rev"
      if [ -n "$active" ]; then
        git -C "clones/$repo.git" log --oneline "$active..$rev"
      fi
    done
    mkdir staged.new/household/.swamp
    rm -rf staged
    mv staged.new staged
    echo "Staged. Review the commits above, then: systemctl start ${unit}-activate"
  '';

  activate = pkgs.writeShellScript "${unit}-activate" ''
    set -eu
    staged=${syncDir}/staged
    if [ ! -f "$staged/revisions" ]; then
      echo "Nothing staged: run systemctl start ${syncUnit} first." >&2
      exit 1
    fi
    id=$(awk '{ printf "%s%s", sep, substr($2, 1, 12); sep = "-" }' "$staged/revisions")
    case "$id" in
      *[!0-9a-f-]* | "") echo "Bad revisions in $staged/revisions" >&2; exit 1 ;;
    esac
    if [ ! -e "${releasesDir}/$id" ]; then
      rm -rf ${releasesDir}/.new
      cp -R "$staged" ${releasesDir}/.new
      chown -R root:${unit} ${releasesDir}/.new
      chmod -R u=rwX,g=rX,o= ${releasesDir}/.new
      mv -T ${releasesDir}/.new "${releasesDir}/$id"
    fi
    rm -rf "$staged"
    systemctl stop ${unit}.service
    ln -sfn "$id" ${current}.new
    mv -T ${current}.new ${current}
    systemctl start ${unit}.service
    cat ${current}/revisions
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
    if token=$(OP_CONNECT_TOKEN_FILE=${connect.tokenFile} ${lib.getExe op} read op://home-ops-prod/${unit}/admin-token); then
      export SWAMP_SERVE_URL=${serveUrl} SWAMP_SERVER_TOKEN="$token"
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
  environment.persistence."/persist".directories = [
    stateDir
    syncDir
    {
      directory = releasesDir;
      user = "root";
      group = unit;
      mode = "0750";
    }
  ];
  systemd.tmpfiles.rules = [ "d ${releasesDir} 0750 root ${unit} -" ];

  modules.services.onepassword-systemd-credentials.consumers = {
    ${unit}.swamp-api-key = "op://home-ops-prod/${unit}/swamp-api-key";
    ${syncUnit}.forgejo-token = "op://home-ops-prod/${unit}/forgejo-token";
  };

  systemd.services.${unit} = {
    description = "Household swamp server for the family assistants";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    unitConfig.ConditionPathExists = "${current}/revisions";
    path = [
      op
      pkgs.git
      pkgs.spel
    ];
    environment = environment // {
      SWAMP_API_KEY_FILE = "%d/swamp-api-key";
    };
    startLimitIntervalSec = 0;
    serviceConfig = {
      ExecStart = serve;
      LoadCredential = [ "op-connect-token:${connect.tokenFile}" ];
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
    }
    // hardening;
  };

  systemd.services.${syncUnit} = {
    description = "Stage main of both household swamp repos as one pair";
    path = [
      pkgs.git
      pkgs.gnutar
      pkgs.gawk
    ];
    conflicts = [ "${unit}-activate.service" ];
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

  systemd.services."${unit}-activate" = {
    description = "Switch the household swamp server to the staged pair";
    path = [
      pkgs.gawk
      config.systemd.package
    ];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = activate;
    };
  };

  modules.services.mootLanFronts.swamp = {
    hostname = nodes.swamp;
    tag = "tag:moot-swamp";
    authKey = "op://home-ops-prod/moot-swamp/auth-key";
    nodeUsers = {
      tag = "tag:moot-homestead";
      names = map (member: member.name) members;
    };
    proxy =
      let
        creds = onepassword.creds.${config.modules.services.mootLanFronts.swamp.proxy.unit};
      in
      {
        credentials = lib.listToAttrs (
          map (
            member: lib.nameValuePair "token-${member.id}" "op://home-ops-prod/moot-swamp/token-${member.id}"
          ) members
        );
        site = ''
          @encoded expression `{http.request.uri}.matches('(?i)%2e|%2f|%5c|\\.\\.')`
          @origin header Origin *

          handle @encoded {
            respond 403
          }
          handle @origin {
            respond 403
          }
          ${lib.concatMapStrings (member: ''
            @${member.id} {
              header Tailscale-Node-User ${member.name}
              path / /health /ready /api/v1/*
            }
            handle @${member.id} {
              reverse_proxy 127.0.0.1:${toString port} {
                header_up Host {upstream_hostport}
                header_up Authorization "Bearer {file.${creds."token-${member.id}"}}"
                header_up -Cookie
                header_up -X-Forwarded-For
                header_up -X-Forwarded-Proto
                header_up -X-Forwarded-Host
                header_down -Set-Cookie
                flush_interval -1
              }
            }
          '') members}
          handle {
            respond 403
          }
        '';
      };
  };
}
