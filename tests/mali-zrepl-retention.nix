{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  keepAll = [
    {
      type = "regex";
      regex = ".*";
    }
  ];
  senderRetention = [
    { type = "not_replicated"; }
    {
      type = "last_n";
      count = 7;
    }
    {
      type = "grid";
      grid = "1x24h(keep=all) | 7x1d(keep=1) | 30x1d(keep=1) | 6x30d(keep=1) | 1x365d(keep=1)";
      regex = "^zrepl_.*";
    }
    {
      type = "regex";
      negate = true;
      regex = "^zrepl_.*";
    }
  ];
  secretFile = pkgs.writeText "mali-zrepl-retention-test-secrets.yaml" "{}\n";
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      inputs.sops-nix.nixosModules.sops
      ../hosts/mali/zrepl.nix
      (
        { lib, ... }:
        {
          options.repo.secrets = lib.mkOption { type = lib.types.attrs; };
          options.site = lib.mkOption { type = lib.types.attrs; };
          options.modules.services.zfs-backup-check = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
        }
      )
      {
        nixpkgs.pkgs = pkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        networking.hostName = "mali";
        site = {
          hosts = {
            mali.tailscaleIPv4 = "100.64.0.1";
            peirce.tailscaleIPv4 = "100.64.0.2";
          };
          net.mgmt.hosts4.thingstead = [ "192.0.2.18" ];
        };
        repo.secrets = {
          global.nodes = {
            debord = {
              dataCIDR = "192.0.2.10/24";
              zreplSource = true;
            };
            dewey = {
              dataCIDR = "192.0.2.11/24";
              zreplSource = true;
            };
            ignored = {
              dataCIDR = "192.0.2.12/24";
              zreplSource = false;
            };
          };
          home-ops.ports = {
            zrepl-metrics = 9811;
            zrepl-source = 9812;
          };
          local.zfsHealthchecks = [ ];
        };
        sops.defaultSopsFile = secretFile;
        sops.age.keyFile = "/tmp/age-key.txt";
      }
    ];
  };
  jobs = lib.listToAttrs (
    map (job: lib.nameValuePair job.name job) evaluated.config.services.zrepl.settings.jobs
  );
  pullJobs = lib.filter (job: job.type == "pull") evaluated.config.services.zrepl.settings.jobs;
  filterConfig = (pkgs.formats.yaml { }).generate "mali-filter-test.yml" {
    jobs = [
      jobs.mali_snap
      jobs.mali_source
      jobs.mali_rsyncnet
    ];
  };
in
# Fixture sources must be pulled, but unrelated jobs may be added independently.
assert lib.all (name: builtins.any (job: job.name == name) pullJobs) [
  "debord"
  "dewey"
  "peirce"
  "thingstead"
];
assert jobs.thingstead.connect.address == "192.0.2.18:9812";
assert jobs.thingstead.root_fs == "tank2/replication/thingstead";
assert !(jobs ? ignored);
# Every pull must preserve the offsite queue and protect unreplicated snapshots.
assert lib.assertMsg (lib.all
  (job: job.pruning.keep_receiver == keepAll && job.pruning.keep_sender == senderRetention)
  pullJobs
) "Mali pull jobs must retain all received snapshots and apply the sender retention policy";
pkgs.runCommand "mali-zrepl-retention-test" { nativeBuildInputs = [ pkgs.zrepl ]; } ''
  check_filter() {
    job=$1
    expected=$2
    dataset=$3
    actual=$(zrepl --config ${filterConfig} test filesystems --job "$job" --input "$dataset" | cut -f1)
    if [ "$actual" != "$expected" ]; then
      echo "$job: $dataset: expected $expected, got $actual" >&2
      exit 1
    fi
  }

  # Mali's own data: the offsite exports send only zrepl_ snapshots that mali_snap
  # takes, so all three jobs must select the same datasets.
  for job in mali_snap mali_source mali_rsyncnet; do
    for dataset in fast/services/garage/metadata tank2/services/garage/data tank2/documents \
      tank2/media/music/mine; do
      check_filter "$job" ACCEPT "$dataset"
    done
    for dataset in fast/scratch rpool/root rpool2/root tank/backup/old tank2/media/movies \
      tank2/backups/gamsjaegers/data; do
      check_filter "$job" REJECT "$dataset"
    done
  done
  for dataset in tank2/iocage tank2/iocage/jails; do
    check_filter mali_snap REJECT "$dataset"
  done

  # Ludwig also pulls Mali's own system datasets.
  for dataset in rpool/encrypted/safe rpool/encrypted/safe/persist rpool2/encrypted/safe \
    rpool2/encrypted/safe/persist; do
    check_filter mali_source ACCEPT "$dataset"
  done

  # Received datasets carry the source's snapshots; Mali must not snapshot them,
  # but both offsite exports must carry the backed-up descendants.
  for root in ${lib.concatMapStringsSep " " (job: job.root_fs) pullJobs}; do
    check_filter mali_snap REJECT "$root/rpool/encrypted/safe/svc"
  done
  for job in mali_source mali_rsyncnet; do
    for host in dewey peirce thingstead; do
      root=tank2/replication/$host
      for dataset in "$root" "$root/rpool" "$root/rpool/encrypted" "$root/rpool/other"; do
        check_filter "$job" REJECT "$dataset"
      done
      for suffix in persist svc svc/forgejo svc/new-service vms; do
        check_filter "$job" ACCEPT "$root/rpool/encrypted/safe/$suffix"
      done
    done
    check_filter "$job" ACCEPT tank2/replication/dewey/rpool/encrypted/safe/extra/atuin
    for suffix in microvms/homestead/home microvms/homestead/var_lib; do
      check_filter "$job" ACCEPT "tank2/replication/thingstead/rpool/encrypted/safe/$suffix"
    done
  done
  touch "$out"
''
