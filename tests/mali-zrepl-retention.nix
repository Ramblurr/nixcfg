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
  offsiteConfig = (pkgs.formats.yaml { }).generate "mali-offsite-filter-test.yml" {
    jobs = [ jobs.mali_rsyncnet ];
  };
in
# Fixture sources must be pulled, but unrelated jobs may be added independently.
assert lib.all (name: builtins.any (job: job.name == name) pullJobs) [
  "debord"
  "dewey"
];
assert !(jobs ? ignored);
# Every pull must preserve the offsite queue and protect unreplicated snapshots.
assert lib.assertMsg (lib.all
  (job: job.pruning.keep_receiver == keepAll && job.pruning.keep_sender == senderRetention)
  pullJobs
) "Mali pull jobs must retain all received snapshots and apply the sender retention policy";
pkgs.runCommand "mali-zrepl-retention-test" { nativeBuildInputs = [ pkgs.zrepl ]; } ''
  check_filter() {
    expected=$1
    dataset=$2
    actual=$(zrepl --config ${offsiteConfig} test filesystems --job mali_rsyncnet --input "$dataset" | cut -f1)
    if [ "$actual" != "$expected" ]; then
      echo "$dataset: expected $expected, got $actual" >&2
      exit 1
    fi
  }

  # Test real filter behavior, not the spelling or number of filter rules.
  root=tank2/replication/peirce
  for dataset in "$root" "$root/rpool" "$root/rpool/encrypted" "$root/rpool/other"; do
    check_filter REJECT "$dataset"
  done
  for suffix in persist svc svc/forgejo svc/dependency-mirror svc/new-service vms; do
    check_filter ACCEPT "$root/rpool/encrypted/safe/$suffix"
  done
  touch "$out"
''
