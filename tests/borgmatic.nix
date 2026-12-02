{ inputs, pkgs }:
let
  lib = inputs.nixpkgs.lib;
  secretFile = pkgs.writeText "borgmatic-test-secrets.yaml" "{}\n";
  evaluate =
    {
      enable,
      impermanence ? false,
      persistHomes ? false,
    }:
    lib.nixosSystem {
      modules = [
        inputs.sops-nix.nixosModules.sops
        inputs.impermanence.nixosModules.impermanence
        ../modules/impermanence/default.nix
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/site/gatus.nix
        ../modules/site/gatus-heartbeats.nix
        ../modules/site/gatus-heartbeats-onepassword.nix
        ../modules/motd.nix
        ../modules/services/borgmatic.nix
        {
          options.repo.secrets = lib.mkOption { type = lib.types.attrs; };
          options.modules.users.primaryUser.username = lib.mkOption {
            type = lib.types.str;
            default = "testuser";
          };
        }
        {
          nixpkgs.pkgs = pkgs;
          networking.hostName = "quine";
          system.stateVersion = "26.05";
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          sops.defaultSopsFile = secretFile;
          sops.age.keyFile = "/tmp/age-key.txt";
          repo.secrets.global.domain.home = "example.test";
          modules.impermanence = {
            enable = impermanence;
            inherit persistHomes;
          };
          modules.services.borgmatic = lib.mkIf enable {
            enable = true;
            name = "test-backup";
            repositories = [
              {
                label = "test";
                path = "/backup";
              }
            ];
          };
        }
      ];
    };
  enabled = (evaluate { enable = true; }).config;
  impermanentSplitHome =
    (evaluate {
      enable = true;
      impermanence = true;
      persistHomes = false;
    }).config;
  impermanentFullHome =
    (evaluate {
      enable = true;
      impermanence = true;
      persistHomes = true;
    }).config;
  persistedDirs =
    cfg: map (entry: entry.directory) (cfg.environment.persistence."/persist".directories or [ ]);
  splitHomeDirs = persistedDirs impermanentSplitHome;
  fullHomeDirs = persistedDirs impermanentFullHome;
  rootConfigBorgEntry = lib.findFirst (entry: entry.directory == "/root/.config/borg") null (
    impermanentSplitHome.environment.persistence."/persist".directories or [ ]
  );
  matchArchives = enabled.services.borgmatic.settings.match_archives;
  archiveNameFormat = enabled.services.borgmatic.settings.archive_name_format;
  pruneConfig = (pkgs.formats.yaml { }).generate "borgmatic-prune-test.yaml" {
    repositories = [
      {
        label = "local";
        path = "__REPO__";
      }
    ];
    source_directories = [ "__SRC__" ];
    archive_name_format = archiveNameFormat;
    match_archives = matchArchives;
    keep_daily = 1;
  };
in
assert !(enabled.environment.persistence ? "/persist");
assert builtins.elem "/var/lib/borgmatic" splitHomeDirs;
assert builtins.elem "/root/.config/borg" splitHomeDirs;
assert rootConfigBorgEntry != null && rootConfigBorgEntry.mode == "0700";
assert !(builtins.elem "/root/.cache/borg" splitHomeDirs);
assert builtins.elem "/var/lib/borgmatic" fullHomeDirs;
assert !(builtins.elem "/root/.config/borg" fullHomeDirs);
assert !(builtins.elem "/root/.cache/borg" fullHomeDirs);
pkgs.runCommand "borgmatic-test"
  {
    nativeBuildInputs = [
      pkgs.borgbackup
      pkgs.borgmatic
    ];
  }
  ''
    export HOME="$TMPDIR/home"
    mkdir -p "$HOME" "$TMPDIR/src" "$TMPDIR/repo"
    echo "hello" > "$TMPDIR/src/data.txt"

    sed \
      -e "s|__REPO__|$TMPDIR/repo|g" \
      -e "s|__SRC__|$TMPDIR/src|g" \
      ${pruneConfig} > "$TMPDIR/config.yaml"

    borg init --encryption=none "$TMPDIR/repo"
    borg create --timestamp 2026-01-01T04:00:00 "$TMPDIR/repo::test-backup-2026-01-01T04:00:00.000000" "$TMPDIR/src"
    borg create --timestamp 2026-01-02T04:00:00 "$TMPDIR/repo::test-backup-2026-01-02T04:00:00.000000" "$TMPDIR/src"

    borgmatic --config "$TMPDIR/config.yaml" config validate
    borgmatic --config "$TMPDIR/config.yaml" prune --verbosity 1

    remaining="$(borg list --short "$TMPDIR/repo")"
    if [ "$remaining" != "test-backup-2026-01-02T04:00:00.000000" ]; then
      echo "Expected prune to keep only the latest archive, got:" >&2
      printf '%s\n' "$remaining" >&2
      exit 1
    fi

    touch "$out"
  ''
