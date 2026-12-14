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
        options.site.net = lib.mkOption {
          type = lib.types.attrs;
          default = { };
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
          global.domain = {
            home = "example.test";
            tailnet = "tailnet.example.test";
          };
          home-ops.ports.zrepl-metrics = 9811;
        };
        site.net = {
          mgmt.hosts4 = lib.genAttrs [
            "addams"
            "debord"
            "dewey"
            "mali"
            "mootforge"
            "thingstead"
          ] (_: [ "192.0.2.1" ]);
          prim.hosts4.peirce = [ peircePrimAddress ];
          svc.hosts4.quine = [ "198.51.100.2" ];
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
  labelMatchers =
    selector:
    lib.listToAttrs (
      map (match: lib.nameValuePair (builtins.head match) (builtins.elemAt match 1)) (
        builtins.filter builtins.isList (builtins.split ''([a-z_]+)="([^"]+)"'' selector)
      )
    );
  exporters = cfg.services.prometheus.exporters;
  maliMgmtAddress = "192.0.2.3";
  peircePrimAddress = "198.51.100.24";
  rsyncnetRelayPort =
    let
      tunnel = import ../hosts/mali/zrepl-metrics-tunnel.nix {
        inherit lib pkgs;
        config = {
          services.rsyncnet-zrepl-reconcile = {
            enable = true;
            metricsTunnel.enable = true;
            receiverHost = "rsyncnet.invalid";
            identityReference = "";
            knownHostsReference = "";
          };
          site.net.mgmt.hosts4 = {
            mali = [ maliMgmtAddress ];
            debord = [ "192.0.2.2" ];
          };
        };
      };
      forward = builtins.match ".*-L '?${lib.escapeRegex maliMgmtAddress}:([0-9]+):.*" tunnel.config.content.systemd.services.rsyncnet-zrepl-metrics-tunnel.serviceConfig.ExecStart;
    in
    assert lib.assertMsg (
      forward != null
    ) "Mali's rsync.net metrics tunnel must listen on Mali's mgmt address";
    lib.toInt (builtins.head forward);
  homeDomain = cfg.repo.secrets.global.domain.home;
  targetRequirements = builtins.toJSON {
    jobs = map (job: job.job_name) cfg.services.prometheus.scrapeConfigs;
    hostJobs = [
      "node"
      "smartd"
      "zfs"
    ];
    hostEndpoints =
      lib.genAttrs [
        "addams"
        "debord"
        "dewey"
        "mali"
        "mootforge"
      ] (host: "${host}.mgmt.${homeDomain}")
      // {
        peirce = peircePrimAddress;
      };
    nodeOnlyEndpoints = [
      "thingstead.mgmt.${homeDomain}"
      "198.51.100.2"
      "octoprint.iot.${homeDomain}"
      "james.tailnet.example.test"
      "ludwig.tailnet.example.test"
      "witt.tailnet.example.test"
    ];
    zreplSources = [
      "debord"
      "dewey"
      "mali"
      "peirce"
      "thingstead"
    ];
    zreplEndpoints = {
      thingstead = "thingstead.mgmt.${homeDomain}";
    };
    rsyncnetRelay = "mali.mgmt.${homeDomain}:${toString rsyncnetRelayPort}";
    upsAndBmcHost = {
      nut = "mali";
      ipmi = "mali";
    };
    exporterPorts = {
      node = exporters.node.port;
      smartd = exporters.smartctl.port;
      zfs = exporters.zfs.port;
      nut = exporters.nut.port;
      ipmi = exporters.ipmi.port;
    };
    zreplPort = cfg.repo.secrets.home-ops.ports.zrepl-metrics;
    jobAddresses = {
      prometheus = "127.0.0.1:${toString cfg.services.prometheus.port}";
      alertmanager = "127.0.0.1:${toString alertmanagerCfg.port}";
      thanos-sidecar = cfg.services.thanos.sidecar.http-address;
      thanos-store = cfg.services.thanos.store.http-address;
      thanos-query = cfg.services.thanos.query.http-address;
      thanos-compact = cfg.services.thanos.compact.http-address;
      hindsight = "127.0.0.1:${toString cfg.modules.services.hindsight.ports.api}";
      nvidia_gpu = "198.51.100.2:9835";
      hindsight_decision = "198.51.100.2:4085";
    };
    selectors = lib.unique (
      map (job: { inherit job; }) (
        lib.concatMap (lib.splitString "|") (ruleMatches ''[{, ]job=~?"([^"]+)"'')
      )
      ++ map labelMatchers (ruleMatches "up([{][^}]*[}])")
    );
  };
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
    inherit targetRequirements;
    passAsFile = [ "targetRequirements" ];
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

    attempts=0
    until
      curl --fail --silent http://127.0.0.1:9090/api/v1/targets >"$TMPDIR/targets.json"
      jq --exit-status --slurpfile want "$targetRequirementsPath" \
        '([.data.activeTargets[].labels.job] | unique) == ($want[0].jobs | unique)' \
        "$TMPDIR/targets.json" >/dev/null
    do
      attempts=$((attempts + 1))
      if [ "$attempts" -ge 300 ]; then
        echo "Prometheus did not activate a target for every scrape job" >&2
        jq -c '[.data.activeTargets[].labels.job] | unique' "$TMPDIR/targets.json" >&2
        exit 1
      fi
      sleep 0.1
    done
    jq --slurpfile want "$targetRequirementsPath" -f ${./debord-monitoring-targets.jq} \
      "$TMPDIR/targets.json" >"$TMPDIR/target-failures.json"
    if ! jq --exit-status 'length == 0' "$TMPDIR/target-failures.json" >/dev/null; then
      jq -r '.[]' "$TMPDIR/target-failures.json" >&2
      exit 1
    fi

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
