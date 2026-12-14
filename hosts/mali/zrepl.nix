{
  config,
  lib,
  ...
}:
#
# ZFS Replication with zrepl (https://github.com/zrepl_zrepl)
#
# My NAS runs pull jobs for local nodes (they have corresponding source jobs)
# These are unencrypted and run over my local 10gbe data vlan.
#
# My NAS also has local source job which is pulled by another offsite NAS (not managed here)
#
# When creating the zfs replication root (tank2/replication) create it with:
#     sudo zfs create tank2/replication -o compression=zstd -o mountpoint=none -o canmount=off
let
  cidrToIp = ip: builtins.head (builtins.split "/" ip);
in
{
  networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ 3478 ];
  networking.firewall.allowedTCPPorts = [
    9811
    3479
    config.repo.secrets.home-ops.ports.zrepl-metrics
  ];
  modules.services.zfs-backup-check = {
    enable = true;
    # Keep evaluation-time dataset data private; legacy ping URLs are not consumed.
    healthchecks = map (hc: { inherit (hc) dataset time; }) config.repo.secrets.local.zfsHealthchecks;
  };
  sops.secrets."zrepl/ludwigCert" = { };
  sops.secrets."zrepl/rsyncnetCert" = { };
  sops.secrets."zrepl/maliCert" = { };
  sops.secrets."zrepl/maliKey" = { };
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
            listen = ":${toString config.repo.secrets.home-ops.ports.zrepl-metrics}";
            listen_freebind = true;
          }
        ];
      };

      jobs =
        let
          nodesWithZReplSources = lib.filterAttrs (
            _name: node: node ? zreplSource && node.zreplSource
          ) config.repo.secrets.global.nodes;
          mkNodePullJob = name: address: {
            name = "${name}";
            type = "pull";
            interval = "1h";
            root_fs = "tank2/replication/${name}";
            connect = {
              type = "tcp";
              address = "${address}:${toString config.repo.secrets.home-ops.ports.zrepl-source}";
              dial_timeout = "10s";
            };
            recv = {
              properties = {
                override = {
                  readonly = "on";
                  # these have been added to the parent dataset
                  # because this job will include some zvols and you cant set these props on them directly
                  #mountpoint = "none";
                  #canmount = "off";
                };
              };

              "placeholder" = {
                encryption = "inherit";
              };
            };
            pruning = {
              keep_sender = [
                { type = "not_replicated"; }
                {
                  type = "last_n";
                  count = 7;
                }
                {
                  type = "grid";
                  # of the last 24 hours keep all snapshots
                  # of the last 7 days keep 1 snapshot each day
                  # of the last 30 days keep 1 snapshot each day
                  # of the last 6 months keep 1 snapshot each month
                  # of the last 1 year keep 1 snapshot each year
                  # discard the rest
                  # details see: https://zrepl.github.io/configuration/prune.html#policy-grid
                  grid = "1x24h(keep=all) | 7x1d(keep=1) | 30x1d(keep=1) | 6x30d(keep=1) | 1x365d(keep=1)";
                  regex = "^zrepl_.*";
                }
                # !! keep snapshots not created by zrepl
                {
                  type = "regex";
                  negate = true;
                  regex = "^zrepl_.*";
                }
              ];
              # Received snapshots are the durable offsite queue until pull_mali copies them.
              keep_receiver = [
                {
                  type = "regex";
                  regex = ".*";
                }
              ];
            };
            replication = {
              concurrency = {
                steps = 1;
                size_estimates = 4;
              };
            };
          };
          nodeJobs =
            lib.mapAttrsToList (name: node: mkNodePullJob name (cidrToIp node.dataCIDR)) (
              builtins.removeAttrs nodesWithZReplSources [
                "peirce"
                "thingstead"
              ]
            )
            # Peirce has no data-network interface; use encrypted Tailscale transport.
            ++ [
              (mkNodePullJob "peirce" config.site.hosts.peirce.tailscaleIPv4)
              (mkNodePullJob "thingstead" (builtins.head config.site.net.mgmt.hosts4.thingstead))
            ];
        in
        nodeJobs
        ++ [
          {
            name = "mali_snap";
            type = "snap";
            filesystems = {
              "fast<" = false;
              "fast/services/garage/metadata" = true;
              "rpool<" = false;
              "rpool2<" = false;
              "tank/backup<" = false;
              "tank2<" = true;
              "tank2/services/garage<" = true;
              "tank2/iocage<" = false;
              "tank2/media<" = false;
              "tank2/media/music/mine" = true;
              "tank2/replication<" = false;
              "tank2/backups/gamsjaegers<" = false;
            };
            # "send.compressed" = true;
            snapshotting = {
              type = "periodic";
              prefix = "zrepl_";
              interval = "6h";
            };
            pruning = {
              # pull_mali is the sole deleting authority for exported Mali snapshots.
              keep = [
                {
                  type = "regex";
                  regex = ".*";
                }
              ];
            };
          }
          {
            name = "mali_source";
            type = "source";
            serve = {
              type = "tls";
              listen = "${config.site.hosts.mali.tailscaleIPv4}:3478";
              listen_freebind = true;
              ca = config.sops.secrets."zrepl/ludwigCert".path;
              cert = config.sops.secrets."zrepl/maliCert".path;
              key = config.sops.secrets."zrepl/maliKey".path;
              client_cns = [ "ludwig" ];
            };
            filesystems = {
              "fast<" = false;
              "fast/services/garage/metadata" = true;
              "rpool<" = false;
              "rpool2<" = false;
              "rpool/encrypted/safe<" = true;
              "rpool2/encrypted/safe<" = true;
              "tank/backup<" = false;
              "tank2<" = true;
              "tank2/services/garage<" = true;
              "tank2/media<" = false;
              "tank2/media/music/mine" = true;
              "tank2/replication/dewey<" = false;
              "tank2/replication/dewey/rpool/encrypted/safe/extra/atuin<" = true;
              "tank2/replication/dewey/rpool/encrypted/safe/persist<" = true;
              "tank2/replication/dewey/rpool/encrypted/safe/svc<" = true;
              "tank2/replication/dewey/rpool/encrypted/safe/vms<" = true;
              "tank2/replication/peirce<" = false;
              "tank2/replication/peirce/rpool/encrypted/safe<" = true;
              "tank2/replication/thingstead<" = false;
              "tank2/replication/thingstead/rpool/encrypted/safe<" = true;
              "tank2/backups/gamsjaegers<" = false;
            };
            # "send.compressed" = true;
            snapshotting = {
              type = "manual";
            };
          }
          {
            name = "mali_rsyncnet";
            type = "source";
            serve = {
              type = "tls";
              listen = "10.9.10.10:3479";
              listen_freebind = true;
              ca = config.sops.secrets."zrepl/rsyncnetCert".path;
              cert = config.sops.secrets."zrepl/maliCert".path;
              key = config.sops.secrets."zrepl/maliKey".path;
              client_cns = [ "rsyncnet" ];
            };
            filesystems = {
              "fast<" = false;
              "fast/services/garage/metadata" = true;
              "rpool<" = false;
              "rpool2<" = false;
              "tank/backup<" = false;
              "tank2<" = true;
              "tank2/services/garage<" = true;
              "tank2/media<" = false;
              "tank2/media/music/mine" = true;
              "tank2/replication<" = true;
              "tank2/replication/dewey<" = false;
              "tank2/replication/dewey/rpool/encrypted/safe/extra/atuin<" = true;
              "tank2/replication/dewey/rpool/encrypted/safe/persist<" = true;
              "tank2/replication/dewey/rpool/encrypted/safe/svc<" = true;
              "tank2/replication/dewey/rpool/encrypted/safe/vms<" = true;
              # The receive root has no snapshots; export its backed-up descendants only.
              "tank2/replication/peirce<" = false;
              "tank2/replication/peirce/rpool/encrypted/safe<" = true;
              "tank2/replication/thingstead<" = false;
              "tank2/replication/thingstead/rpool/encrypted/safe<" = true;
              "tank2/backups/gamsjaegers<" = false;
            };
            # "send.compressed" = true;
            snapshotting = {
              type = "manual";
            };
          }
        ];
    };
  };
}
