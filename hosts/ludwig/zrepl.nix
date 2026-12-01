{
  config,
  lib,
  pkgs,
  ...
}:
#
# ludwig is mali's offsite replica: it pulls mali's mali_source job over TLS.
let
  inherit (config.repo.secrets.local) ludwig;
  inherit (import ./site.nix) snapshotPrefix;
  receiveRoot = "tank/replication/mali";
  maliPrefix = "zrepl_";
  secret = name: config.sops.secrets."zrepl/${name}".path;
  snapshotAge = pkgs.callPackage ../../pkgs/zfs-snapshot-age.nix { zfs = config.boot.zfs.package; };
  attemptErrors = ''
    .Jobs.pull_mali.pull.Replication.Attempts[-1]? // empty
    | (select(.State | test("error")) | "attempt: \(.State)"),
      (.Filesystems[]? | select(.State | test("error")) | "\(.Info.Name): \(.State)")
  '';
  keepNonPrefixed = prefix: {
    type = "regex";
    negate = true;
    regex = "^${prefix}";
  };
in
{
  sops.secrets."zrepl/ludwigCert" = { };
  sops.secrets."zrepl/ludwigKey" = { };
  sops.secrets."zrepl/maliCert" = { };

  services.zrepl = {
    enable = true;
    settings = {
      global = {
        logging = [
          {
            type = "syslog";
            level = "info";
            format = "human";
          }
        ];
        monitoring = [
          {
            type = "prometheus";
            listen = ":9811";
            listen_freebind = true;
          }
        ];
      };
      jobs = [
        {
          # Mali's replication cursors and step holds are keyed by this name.
          name = "pull_mali";
          type = "pull";
          connect = {
            type = "tls";
            address = "${config.site.hosts.mali.tailscaleIPv4}:3478";
            ca = secret "maliCert";
            cert = secret "ludwigCert";
            key = secret "ludwigKey";
            server_cn = "mali";
          };
          root_fs = receiveRoot;
          interval = "10m";
          recv = {
            properties = {
              "inherit" = [
                "mountpoint"
                "canmount"
                "overlay"
              ];
              override.readonly = "on";
            };
            placeholder.encryption = "inherit";
          };
          pruning = {
            # mali prunes its own snapshots.
            keep_sender = [
              {
                type = "regex";
                regex = ".*";
              }
            ];
            keep_receiver = [
              {
                type = "grid";
                grid = "1x24h(keep=all) | 7x1d(keep=1) | 30x1d(keep=1) | 6x30d(keep=1)";
                regex = "^${maliPrefix}";
              }
              (keepNonPrefixed maliPrefix)
            ];
          };
          replication.concurrency = {
            steps = 1;
            size_estimates = 4;
          };
        }
        {
          name = "ludwig_snap";
          type = "snap";
          filesystems = ludwig.snapshotFilesystems;
          snapshotting = {
            type = "cron";
            cron = "0 0 * * *";
            prefix = snapshotPrefix;
            # Samba's shadow:format in samba.nix parses this.
            timestamp_format = "2006-01-02_15-04";
            timestamp_location = config.time.timeZone;
          };
          pruning.keep = [
            {
              type = "grid";
              grid = "1x1d(keep=all) | 30x1d";
              regex = "^${snapshotPrefix}";
            }
            (keepNonPrefixed snapshotPrefix)
          ];
        }
      ];
    };
  };

  systemd.services.zrepl-mali-received = {
    description = "Report whether recent mali snapshots arrived";
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    serviceConfig.Type = "oneshot";
    script = ''
      set -o pipefail
      url=${lib.escapeShellArg ludwig.zreplHealthcheckUrl}
      if ! ${lib.getExe snapshotAge} ${receiveRoot}/tank2 "1 day ago"; then
        url="$url/fail"
      fi
      if ! errors=$(${lib.getExe' config.services.zrepl.package "zrepl"} status --mode raw | ${lib.getExe pkgs.jq} -r ${lib.escapeShellArg attemptErrors}); then
        errors="zrepl status unavailable"
      fi
      if [[ -n "$errors" ]]; then
        echo "$errors" >&2
        url="''${url%/fail}/fail"
      fi
      ${lib.getExe pkgs.curl} -fsS -m 10 --retry 5 -o /dev/null "$url"
    '';
  };
  systemd.timers.zrepl-mali-received = {
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnCalendar = "*-*-* 13:00:00";
      Persistent = true;
    };
  };
}
