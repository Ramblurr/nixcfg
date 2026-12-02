{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  secretFile = pkgs.writeText "debord-monitoring-test-secrets.yaml" "{}\n";
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      inputs.sops-nix.nixosModules.sops
      ../modules/zfs-attrs.nix
      ../modules/motd.nix
      ../modules/telemetry/prometheus.nix
      ../modules/telemetry/thanos.nix
      ../modules/site/gatus.nix
      ../hosts/debord/prometheus.nix
      {
        options.repo.secrets = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
        options.modules.services.caddy = {
          edge.certificateHosts = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
          };
          routes = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
        };
        options.modules.services.hindsight.ports.api = lib.mkOption {
          type = lib.types.port;
          default = 8888;
        };
      }
      {
        nixpkgs.pkgs = pkgs;
        networking.hostName = "debord";
        repo.secrets = {
          global.domain.home = "example.test";
          home-ops.ports.zrepl-metrics = 9811;
        };
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        modules.zfs.datasets.enable = true;
        sops.defaultSopsFile = secretFile;
        sops.age.keyFile = "/tmp/age-key.txt";
      }
    ];
  };
  cfg = evaluated.config;
  alertmanagerCfg = cfg.services.prometheus.alertmanager;
  backupRules = ../hosts/debord/backup-alerts.rules.yml;
  backupRulesTest = ./debord-backup-alerts.test.yml;
  alertmanagerConfig =
    (pkgs.formats.yaml { }).generate "alertmanager-null.yml"
      alertmanagerCfg.configuration;
  pipelinePrometheusConfig = (pkgs.formats.yaml { }).generate "alertmanager-pipeline-prometheus.yml" {
    global = {
      evaluation_interval = "100ms";
      scrape_interval = "1s";
    };
    rule_files = [ ./alertmanager-pipeline.rules.yml ];
    alerting.alertmanagers = cfg.services.prometheus.alertmanagers;
    scrape_configs = dropNulls cfg.services.prometheus.scrapeConfigs;
  };
  dropNulls =
    value:
    if builtins.isAttrs value then
      lib.mapAttrs (_: dropNulls) (lib.filterAttrs (_: field: field != null) value)
    else if builtins.isList value then
      map dropNulls value
    else
      value;
  backupRuleText = builtins.readFile backupRules;
  ruleMatches =
    regex: map builtins.head (builtins.filter builtins.isList (builtins.split regex backupRuleText));
  scrapedSelectors = lib.unique (
    map (job: ''up{job="${job}"}'') (
      lib.concatMap (lib.splitString "|") (ruleMatches ''[{, ]job=~?"([^"]+)"'')
    )
    ++ ruleMatches "(up[{][^}]*[}])"
  );
  failedAssertions = map (entry: entry.message) (lib.filter (entry: !entry.assertion) cfg.assertions);
in
assert
  failedAssertions == [ ]
  || throw "failed monitoring assertions: ${lib.concatStringsSep "; " failedAssertions}";
assert cfg.services.prometheus.ruleFiles == [ backupRules ];
assert
  cfg.systemd.services.prometheus.unitConfig.AssertPathIsMountPoint == [
    "/var/lib/${cfg.services.prometheus.stateDir}"
  ];
pkgs.runCommand "debord-monitoring-test"
  {
    nativeBuildInputs = [
      alertmanagerCfg.package
      cfg.services.prometheus.package
      cfg.services.prometheus.package.cli
      pkgs.curl
      pkgs.jq
    ];
  }
  ''
    set -euo pipefail

    alertmanager_pid=""
    prometheus_pid=""
    cleanup() {
      for pid in "$prometheus_pid" "$alertmanager_pid"; do
        if [ -n "$pid" ]; then
          kill "$pid" 2>/dev/null || true
          wait "$pid" 2>/dev/null || true
        fi
      done
    }
    trap cleanup EXIT

    wait_for_url() {
      url="$1"
      attempts=0
      until curl --fail --silent --output /dev/null "$url"; do
        attempts=$((attempts + 1))
        if [ "$attempts" -ge 300 ]; then
          cat "$TMPDIR/alertmanager.log" "$TMPDIR/prometheus.log" >&2
          return 1
        fi
        sleep 0.1
      done
    }

    amtool check-config ${alertmanagerConfig}
    promtool check config ${pipelinePrometheusConfig}
    promtool check rules ${backupRules}
    substitute ${backupRulesTest} "$TMPDIR/debord-backup-alerts.test.yml" \
      --replace-fail '@BACKUP_RULES@' '${backupRules}'
    promtool test rules "$TMPDIR/debord-backup-alerts.test.yml"

    mkdir -p "$TMPDIR/alertmanager" "$TMPDIR/prometheus"
    alertmanager \
      --config.file=${alertmanagerConfig} \
      --web.listen-address=127.0.0.1:9093 \
      --cluster.listen-address= \
      --storage.path="$TMPDIR/alertmanager" \
      >"$TMPDIR/alertmanager.log" 2>&1 &
    alertmanager_pid=$!
    wait_for_url http://127.0.0.1:9093/-/ready

    prometheus \
      --config.file=${pipelinePrometheusConfig} \
      --web.listen-address=127.0.0.1:9090 \
      --storage.tsdb.path="$TMPDIR/prometheus" \
      --rules.alert.resend-delay=1s \
      >"$TMPDIR/prometheus.log" 2>&1 &
    prometheus_pid=$!
    wait_for_url http://127.0.0.1:9090/-/ready

    attempts=0
    until
      curl --fail --silent http://127.0.0.1:9090/api/v1/alerts >"$TMPDIR/prometheus-alerts.json"
      jq --exit-status \
        'any(.data.alerts[]?; .labels.alertname == "MonitoringPipelineTest" and .state == "firing")' \
        "$TMPDIR/prometheus-alerts.json" >/dev/null
    do
      attempts=$((attempts + 1))
      if [ "$attempts" -ge 300 ]; then
        cat "$TMPDIR/alertmanager.log" "$TMPDIR/prometheus.log" >&2
        exit 1
      fi
      sleep 0.1
    done

    # Every series the backup alerts select must come from a configured scrape target.
    for selector in ${lib.escapeShellArgs scrapedSelectors}; do
      attempts=0
      until
        curl --fail --silent --get --data-urlencode "query=$selector" \
          http://127.0.0.1:9090/api/v1/query >"$TMPDIR/up.json"
        jq --exit-status '.data.result | length > 0' "$TMPDIR/up.json" >/dev/null
      do
        attempts=$((attempts + 1))
        if [ "$attempts" -ge 100 ]; then
          echo "no scrape target matches $selector" >&2
          exit 1
        fi
        sleep 0.1
      done
    done

    attempts=0
    until
      curl --fail --silent http://127.0.0.1:9093/api/v2/alerts >"$TMPDIR/alertmanager-alerts.json"
      jq --exit-status \
        'any(.[]?; .labels.alertname == "MonitoringPipelineTest" and .status.state == "active")' \
        "$TMPDIR/alertmanager-alerts.json" >/dev/null
    do
      attempts=$((attempts + 1))
      if [ "$attempts" -ge 300 ]; then
        cat "$TMPDIR/alertmanager.log" "$TMPDIR/prometheus.log" >&2
        exit 1
      fi
      sleep 0.1
    done

    mkdir -p "$out"
    jq \
      '[.data.alerts[] | select(.labels.alertname == "MonitoringPipelineTest")]' \
      "$TMPDIR/prometheus-alerts.json" >"$out/prometheus-alerts.json"
    jq \
      '[.[] | select(.labels.alertname == "MonitoringPipelineTest")]' \
      "$TMPDIR/alertmanager-alerts.json" >"$out/alertmanager-alerts.json"
  ''
