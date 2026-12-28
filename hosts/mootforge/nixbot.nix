{
  config,
  inputs,
  pkgs,
  lib,
  self,
  ...
}:
# nixbot CI service (github.com/Mic92/nixbot)
#
# The service listens on a plain TCP port. Dewey Caddy terminates TLS and
# James HAProxy selects ci.<work> for James public exposure, then Dewey
# proxies the request over the mgmt VLAN to this host.
let
  inherit (self.inputs.nixbot.lib) interpolate;

  nixbotPort = config.repo.secrets.home-ops.ports.nixbot;
  backupRole = "databasus_nixbot";
  databaseName = "nixbot";
  nixbotDataset = "rpool/encrypted/safe/svc/nixbot";
  postgresqlDataset = "rpool/encrypted/safe/svc/postgresql";
  maliMgmtAddress = builtins.head config.site.net.mgmt.hosts4.mali;
  hostMgmtAddress = builtins.head config.site.net.mgmt.hosts4.${config.networking.hostName};
  workDomain = config.repo.secrets.global.domain.work;
  forgejoItem = "op://home-ops-prod/nixbot git.outskirtslabs.com ";
  credentialSocket = config.modules.services.onepassword-systemd-credentials.socketPath;
  activationMarker = "/persist/etc/nixbot-activated";
  localAtticSubstituter = config.repo.secrets.global.localAtticSubstituter;
  atticServer = "mali";
  atticCacheName = builtins.baseNameOf localAtticSubstituter;
  atticEndpoint = lib.removeSuffix "/${atticCacheName}" localAtticSubstituter;
  atticCache = "${atticServer}:${atticCacheName}";

  atticPush = pkgs.writeShellScript "nixbot-attic-push" ''
    set -euo pipefail

    if [ "$#" -ne 1 ]; then
      echo "usage: nixbot-attic-push OUT_LINK" >&2
      exit 64
    fi

    out_link=$1
    token_file="$CREDENTIALS_DIRECTORY/attic-nixbot-token"
    attic_config_home=$(mktemp -d)
    trap 'rm -rf "$attic_config_home"' EXIT
    attic_config_dir="$attic_config_home/attic"
    attic_config="$attic_config_dir/config.toml"

    install -d -m 0700 "$attic_config_dir"
    token=$(cat "$token_file")
    {
      printf 'default-server = "%s"\n\n' ${lib.escapeShellArg atticServer}
      printf '[servers.%s]\n' ${lib.escapeShellArg atticServer}
      printf 'endpoint = "%s"\n' ${lib.escapeShellArg atticEndpoint}
      printf 'token = "%s"\n' "$token"
    } > "$attic_config"
    chmod 0600 "$attic_config"

    XDG_CONFIG_HOME="$attic_config_home" ${lib.getExe pkgs.attic-client} push --jobs 4 ${lib.escapeShellArg atticCache} "$out_link"
  '';

  nixbotEvalCachePrune = pkgs.writeShellApplication {
    name = "nixbot-eval-cache-prune";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.findutils
      pkgs.procps
    ];
    text = ''
      cache_root="/var/lib/nixbot/cache/eval"
      max_bytes=$((2 * 1024 * 1024 * 1024))
      idle_days=30

      if [ ! -d "$cache_root" ]; then
        exit 0
      fi

      if pgrep -u nixbot -x nix-eval-jobs >/dev/null 2>&1 || pgrep -u nixbot -x bwrap >/dev/null 2>&1; then
        echo "nixbot eval is active; skipping eval cache prune"
        exit 0
      fi

      for dir in "$cache_root"/*; do
        [ -d "$dir" ] || continue
        if [ -z "$(find "$dir" -type f -mtime "-$idle_days" -print -quit)" ]; then
          echo "pruning idle eval cache $dir (>''${idle_days}d)"
          rm -rf -- "$dir"
        fi
      done

      total_bytes=$(du -sB1 "$cache_root" | cut -f1)
      if [ "$total_bytes" -gt "$max_bytes" ]; then
        echo "eval cache size ''${total_bytes}B exceeds ''${max_bytes}B; clearing $cache_root"
        find "$cache_root" -mindepth 1 -maxdepth 1 -exec rm -rf -- {} +
      fi
    '';
  };
in
{
  # Keep persistent state ownership stable when impermanent root rebuilds accounts.
  users.users.nixbot.uid = 993;
  users.groups.nixbot.gid = 992;

  assertions = [
    {
      assertion = config.modules.services.onepassword-systemd-credentials.enable;
      message = "Nixbot database backup credentials require the systemd credential provider.";
    }
    {
      assertion = !(builtins.elem 5432 config.networking.firewall.allowedTCPPorts);
      message = "Nixbot PostgreSQL must not be exposed through globally allowed TCP port 5432.";
    }
  ];
  imports = [ inputs.nix-tarmac.nixosModules.default ];

  # The provider delivers the Forgejo credentials directly as systemd
  # credentials; the IDs match the nixbot module's LoadCredential names.
  modules.services.onepassword-systemd-credentials.consumers.nixbot = {
    gitea-token = "${forgejoItem}/api-token";
    gitea-oauth-secret = "${forgejoItem}/oauth-client-secret";
  };

  modules.services.onepassword-systemd-credentials.consumers.databasus-nixbot-role = {
    POSTGRES_PASSWORD = "op://home-ops-prod/databasus-nixbot/password";
  };

  services.postgresql = {
    enableTCPIP = true;
    settings.listen_addresses = lib.mkForce hostMgmtAddress;
    authentication = lib.mkAfter ''
      host ${databaseName} ${backupRole} ${maliMgmtAddress}/32 scram-sha-256
      host all ${backupRole} ${maliMgmtAddress}/32 reject
    '';
  };

  services.nixbot = {
    enable = true;
    packages.nix-eval-jobs = pkgs.nix-eval-jobs.overrideAttrs (old: {
      passthru = old.passthru // {
        nix = pkgs.nix-eval-jobs.nixComponents.nix-cli;
      };
    });
    packages.nixbot =
      (config.services.nixbot.packages.python.pkgs.callPackage "${self.inputs.nixbot}/packages/nixbot.nix"
        {
          inherit (config.services.nixbot.packages) nix-eval-jobs;
        }
      ).overridePythonAttrs
        (old: {
          patches = (old.patches or [ ]) ++ [ ./nixbot-eval-cache.patch ];
        });
    domain = "ci.${workDomain}";
    port = nixbotPort;
    # TLS is terminated by dewey's ingress; generate https:// URLs.
    useHTTPS = true;
    nginx.enable = false;
    admins = [
      "github:Ramblurr"
      "gitea:casey"
    ];
    buildSystems = [ "x86_64-linux" ];
    buildConcurrency = 2;
    evalWorkerCount = 6;
    evalMaxMemorySize = 8192;
    github = {
      enable = true;
      appId = config.repo.secrets.local.nixbot.appId;
      appSecretKeyFile = config.sops.secrets."nixbot-github-app-key".path;
      webhookSecretFile = config.sops.secrets."nixbot-github-webhook-secret".path;
      oauthId = config.repo.secrets.local.nixbot.oauthId;
      oauthSecretFile = config.sops.secrets."nixbot-github-oauth-secret".path;
      # Repositories with this topic are enabled on first startup with an
      # empty database; afterwards projects are managed in the web UI.
      topic = "nixbot";
    };
    # Forgejo speaks the Gitea API; nixbot uses its gitea forge for it.
    gitea = {
      enable = true;
      instanceUrl = "https://git.${workDomain}";
      tokenFile = credentialSocket;
      oauthId = "2b4e904c-ccf0-4660-968a-9688a4cf7da2";
      oauthSecretFile = credentialSocket;
      # Enable repositories explicitly after discovery, not by topic import.
      topic = null;
    };
    postBuildSteps = [
      {
        name = "Upload to Mali Attic";
        command = [
          "${atticPush}"
          (interpolate "%(prop:out_link)s")
        ];
        # Cache upload is part of CI's success criteria: a build that
        # cannot be pushed should not be reported as a successful cached build.
        warnOnly = false;
      }
    ];
  };

  sops.secrets."nixbot-github-app-key" = {
    sopsFile = ./nixbot.sops.yaml;
  };
  sops.secrets."nixbot-github-webhook-secret" = {
    sopsFile = ./nixbot.sops.yaml;
  };
  sops.secrets."nixbot-github-oauth-secret" = {
    sopsFile = ./nixbot.sops.yaml;
  };
  sops.secrets."attic-nixbot-token" = {
    sopsFile = ./nixbot.sops.yaml;
  };

  systemd.services.nixbot.serviceConfig.LoadCredential = [
    "attic-nixbot-token:${config.sops.secrets."attic-nixbot-token".path}"
  ];
  # Never start without the verified migrated state: on an empty database
  # nixbot re-imports projects by topic and reconciles their heads as new builds.
  systemd.services.nixbot.unitConfig.ConditionPathExists = activationMarker;
  systemd.sockets.nixbot.unitConfig.ConditionPathExists = activationMarker;

  systemd.services.databasus-nixbot-role = {
    description = "Provision the Databasus read-only role for Nixbot";
    wantedBy = [ "multi-user.target" ];
    requires = [ "postgresql.service" ];
    after = [ "postgresql.service" ];
    script = ''
      ${config.services.postgresql.package}/bin/psql \
        --no-psqlrc \
        --quiet \
        --set ON_ERROR_STOP=1 \
        --dbname postgres <<'SQL'
      \set password `cat "$CREDENTIALS_DIRECTORY/POSTGRES_PASSWORD"`
      SELECT 'CREATE ROLE ${backupRole} LOGIN'
      WHERE NOT EXISTS (SELECT FROM pg_roles WHERE rolname = '${backupRole}') \gexec
      ALTER ROLE ${backupRole}
        WITH LOGIN NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS;
      SELECT format('ALTER ROLE %I PASSWORD %L', '${backupRole}', :'password') \gexec
      REVOKE ALL PRIVILEGES ON DATABASE ${databaseName} FROM ${backupRole};
      GRANT CONNECT ON DATABASE ${databaseName} TO ${backupRole};
      SQL

      ${config.services.postgresql.package}/bin/psql \
        --no-psqlrc \
        --quiet \
        --set ON_ERROR_STOP=1 \
        --dbname ${databaseName} <<'SQL'
      REVOKE ALL PRIVILEGES ON SCHEMA public FROM ${backupRole};
      GRANT USAGE ON SCHEMA public TO ${backupRole};
      REVOKE ALL PRIVILEGES ON ALL TABLES IN SCHEMA public FROM ${backupRole};
      GRANT SELECT ON ALL TABLES IN SCHEMA public TO ${backupRole};
      REVOKE ALL PRIVILEGES ON ALL SEQUENCES IN SCHEMA public FROM ${backupRole};
      GRANT SELECT ON ALL SEQUENCES IN SCHEMA public TO ${backupRole};
      ALTER DEFAULT PRIVILEGES FOR ROLE nixbot IN SCHEMA public
        REVOKE ALL PRIVILEGES ON TABLES FROM ${backupRole};
      ALTER DEFAULT PRIVILEGES FOR ROLE nixbot IN SCHEMA public
        GRANT SELECT ON TABLES TO ${backupRole};
      ALTER DEFAULT PRIVILEGES FOR ROLE nixbot IN SCHEMA public
        REVOKE ALL PRIVILEGES ON SEQUENCES FROM ${backupRole};
      ALTER DEFAULT PRIVILEGES FOR ROLE nixbot IN SCHEMA public
        GRANT SELECT ON SEQUENCES TO ${backupRole};
      SQL
    '';
    serviceConfig = {
      Type = "oneshot";
      User = "postgres";
      Group = "postgres";
      RemainAfterExit = true;
      Restart = "on-failure";
      RestartSec = "30s";
      ExecStartPre = "${pkgs.coreutils}/bin/test -S /run/postgresql/.s.PGSQL.5432";
    };
  };

  # Root is impermanent; keep service state and the CI database on safe
  # datasets. The postgresql dataset is already declared in disk-config.nix;
  # declaring it here as well lets zfs-datasets create it if it is missing.
  modules.zfs.datasets.properties = {
    ${nixbotDataset} = {
      mountpoint = "/var/lib/nixbot";
      "com.sun:auto-snapshot" = "false";
    };
    ${postgresqlDataset} = {
      mountpoint = "/var/lib/postgresql";
      "com.sun:auto-snapshot" = "false";
    };
  };
  modules.zfs.datasets.services = {
    ${nixbotDataset} = [
      "nixbot"
      "nixbot-ssh-keygen"
    ];
    ${postgresqlDataset} = [ "postgresql" ];
  };

  systemd.services.postgresql = {
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
  };

  networking.firewall.allowedTCPPorts = [ nixbotPort ];
  networking.firewall.extraInputRules = ''
    iifname "mgmt" ip saddr ${maliMgmtAddress}/32 ip daddr ${hostMgmtAddress} tcp dport 5432 accept comment "Databasus Nixbot logical backup"
  '';
  nix.settings = {
    max-jobs = 3;
    cores = 4;
  };

  # Generate the nixbot user's SSH keypair on first boot if absent.
  systemd.services.nixbot-ssh-keygen = {
    description = "Generate nixbot SSH keypair for remote builders";
    before = [ "nixbot.service" ];
    requiredBy = [ "nixbot.service" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      User = "nixbot";
      StateDirectory = "nixbot";
      StateDirectoryMode = "0700";
      ExecStart = pkgs.writeShellScript "nixbot-ssh-keygen" ''
        if [ ! -f /var/lib/nixbot/.ssh/id_ed25519 ]; then
          mkdir -p /var/lib/nixbot/.ssh
          chmod 700 /var/lib/nixbot/.ssh
          ${lib.getExe' pkgs.openssh "ssh-keygen"} -t ed25519 \
            -f /var/lib/nixbot/.ssh/id_ed25519 -N "" -C "nixbot@${config.networking.hostName}"
        fi
      '';
    };
  };

  systemd.services.nixbot-eval-cache-prune = {
    description = "Prune oversized or idle Nixbot eval caches (workaround for Mic92/nixbot#324)";
    unitConfig.ConditionPathExists = "/var/lib/nixbot/cache/eval";
    serviceConfig = {
      Type = "oneshot";
      User = "nixbot";
      Group = "nixbot";
      ExecStart = lib.getExe nixbotEvalCachePrune;
    };
  };

  systemd.timers.nixbot-eval-cache-prune = {
    description = "Prune oversized or idle Nixbot eval caches (workaround for Mic92/nixbot#324)";
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnCalendar = "*-*-* 04:30:00";
      RandomizedDelaySec = "15m";
      Persistent = true;
    };
  };
}
