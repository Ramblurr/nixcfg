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
  onCalendar = map (lib.removePrefix "OnCalendar=") (
    builtins.filter (lib.hasPrefix "OnCalendar=") (
      lib.splitString "\n" enabled.systemd.units."borgmatic.timer".text
    )
  );
  effectiveSchedules = builtins.foldl' (
    schedules: entry: if entry == "" then [ ] else schedules ++ [ entry ]
  ) [ ] onCalendar;
  heartbeatExe = lib.getExe (pkgs.callPackage ../pkgs/gatus-heartbeat.nix { });
  hookCommands = map (
    command:
    command
    // {
      run = map (lib.replaceStrings
        [ heartbeatExe "/run/borgmatic/" ]
        [
          "__HEARTBEAT__"
          "__RUNTIME__/"
        ]
      ) command.run;
    }
  ) enabled.services.borgmatic.settings.commands;
  hookConfig = (pkgs.formats.yaml { }).generate "borgmatic-hooks-test.yaml" {
    repositories = [
      {
        label = "local";
        path = "__REPO__";
      }
    ];
    source_directories = [ "__SRC__" ];
    archive_name_format = archiveNameFormat;
    commands = hookCommands;
  };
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
assert lib.assertMsg (
  builtins.elem "" onCalendar && builtins.length effectiveSchedules == 1
) "borgmatic.timer must reset the packaged schedule and run on exactly one: ${toString onCalendar}";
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

    # The completion hooks report each create's outcome to Gatus.
    mkdir -p "$TMPDIR/bin" "$TMPDIR/run" "$TMPDIR/hooks-repo"
    printf '#!%s\necho "$*" >> %s\n' "$BASH" "$TMPDIR/heartbeats" > "$TMPDIR/bin/heartbeat"
    chmod +x "$TMPDIR/bin/heartbeat"
    hook_config() {
      sed \
        -e "s|__REPO__|$1|g" \
        -e "s|__SRC__|$TMPDIR/src|g" \
        -e "s|__HEARTBEAT__|$TMPDIR/bin/heartbeat|g" \
        -e "s|__RUNTIME__|$TMPDIR/run|g" \
        ${hookConfig} > "$2"
    }
    borg init --encryption=none "$TMPDIR/hooks-repo"
    hook_config "$TMPDIR/hooks-repo" "$TMPDIR/hooks.yaml"
    borgmatic --config "$TMPDIR/hooks.yaml" create
    grep -q -- '--success true --duration [0-9]*s$' "$TMPDIR/heartbeats"
    rm "$TMPDIR/heartbeats"

    hook_config "$TMPDIR/missing-repo" "$TMPDIR/failing.yaml"
    if borgmatic --config "$TMPDIR/failing.yaml" create; then
      echo "create against a missing repository succeeded" >&2
      exit 1
    fi
    grep -q -- '--success false --error ' "$TMPDIR/heartbeats"
    if grep -q -- '--success true' "$TMPDIR/heartbeats"; then
      echo "a failed create reported success" >&2
      exit 1
    fi

    touch "$out"
  ''
