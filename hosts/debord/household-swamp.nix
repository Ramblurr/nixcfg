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
  stateDir = "/var/lib/${unit}";
  repoDir = "${stateDir}/household";
  forge = "https://git.${config.repo.secrets.global.domain.home}/sc";
  repos = [
    "household"
    "swamp-extensions"
  ];
  port = 3414;

  connect = {
    tokenFile = "/persist/etc/op-connect-token-household-swamp";
    url = tls.url (builtins.head config.site.net.mgmt.hosts4.onepassword-connect);
  };

  op = pkgs.writeShellScriptBin "op" ''
    OP_CONNECT_TOKEN=$(< "''${CREDENTIALS_DIRECTORY:?}/op-connect-token")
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

  sync = pkgs.writeShellScript "${unit}-sync" ''
    set -eu
    GIT_CONFIG_VALUE_0="Authorization: token $(< "$CREDENTIALS_DIRECTORY/forgejo-token")"
    export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=http.extraHeader GIT_CONFIG_VALUE_0
    for repo in ${lib.escapeShellArgs repos}; do
      dir=${stateDir}/$repo
      if [ ! -d "$dir/.git" ]; then
        git clone --quiet --branch main ${forge}/"$repo".git "$dir"
        echo "$repo: cloned at $(git -C "$dir" rev-parse HEAD)"
        continue
      fi
      old=$(git -C "$dir" rev-parse HEAD)
      git -C "$dir" fetch --quiet origin main
      git -C "$dir" merge --quiet --ff-only FETCH_HEAD
      echo "$repo: $old -> $(git -C "$dir" rev-parse HEAD)"
      git -C "$dir" log --oneline "$old..HEAD"
    done
  '';

  admin = pkgs.writeShellScriptBin unit ''
    set -eu
    key=/run/credentials/${unit}.service/swamp-api-key
    if [ "$(id -u)" != 0 ] || [ ! -r "$key" ]; then
      echo "Run as root while ${unit}.service is running: sudo ${unit} <swamp arguments>" >&2
      exit 1
    fi
    SWAMP_API_KEY=$(< "$key")
    export SWAMP_API_KEY ${
      lib.concatStringsSep " " (lib.mapAttrsToList (k: v: "${k}=${v}") environment)
    }
    cd ${repoDir}
    exec ${lib.getExe' pkgs.util-linux "setpriv"} --reuid=${unit} --regid=${unit} --init-groups \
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

  environment.systemPackages = [ admin ];
  environment.persistence."/persist".directories = [ stateDir ];

  modules.services.onepassword-systemd-credentials.consumers = {
    ${unit}.swamp-api-key = "op://home-ops-prod/household-swamp/swamp-api-key";
    "${unit}-sync".forgejo-token = "op://home-ops-prod/household-swamp/forgejo-token";
  };

  systemd.services.${unit} = {
    description = "Household swamp server for the family assistants";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    unitConfig.ConditionPathExists = map (repo: "${stateDir}/${repo}/.git") repos;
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
      ExecStart = lib.escapeShellArgs [
        (lib.getExe swamp)
        "serve"
        "--repo-dir"
        repoDir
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
        "--shutdown-drain-timeout"
        "5m"
      ];
      LoadCredential = [ "op-connect-token:${connect.tokenFile}" ];
      Restart = "always";
      RestartSec = 10;
      TimeoutStopSec = "6m";
      KillMode = "mixed";

      User = unit;
      Group = unit;
      WorkingDirectory = repoDir;
      StateDirectory = unit;
      StateDirectoryMode = "0700";
    }
    // hardening;
  };

  systemd.services."${unit}-sync" = {
    description = "Clone or fast-forward the household swamp checkouts to main";
    path = [ pkgs.git ];
    inherit environment;
    serviceConfig = {
      Type = "oneshot";
      ExecStart = sync;
      User = unit;
      Group = unit;
      StateDirectory = unit;
      StateDirectoryMode = "0700";
    }
    // hardening;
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
