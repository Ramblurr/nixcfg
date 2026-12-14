{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.modules.nix.pruneAgedGcroots;
in
{
  options.modules.nix.pruneAgedGcroots = {
    enable = lib.mkEnableOption "age-based cleanup of automatic and per-user Nix GC roots";
    maxAgeDays = lib.mkOption {
      type = lib.types.ints.positive;
      default = 90;
      description = "Delete automatic and per-user GC root symlinks older than this many days.";
    };
    dates = lib.mkOption {
      type = lib.types.str;
      default = "Sun *-*-* 03:30:00";
      description = "systemd OnCalendar schedule for pruning aged Nix GC roots.";
    };
    heartbeatInterval = lib.mkOption {
      type = lib.types.str;
      default = "192h";
      description = "Gatus heartbeat interval for the GC-root pruning job.";
    };
  };

  config = lib.mkIf cfg.enable {
    site.gatus.heartbeats.nix-prune-aged-gcroots = lib.mkIf config.site.gatus.heartbeatToken.available {
      service = "nix-prune-aged-gcroots";
      name = "Aged Nix GC-root Pruning";
      group = config.site.gatus.groups.infrastructure;
      interval = cfg.heartbeatInterval;
    };

    systemd.services.nix-prune-aged-gcroots = {
      description = "Prune aged Nix GC roots";
      before = [ "nix-gc.service" ];
      serviceConfig.Type = "oneshot";
      script = ''
        set -eu
        for root in /nix/var/nix/gcroots/auto /nix/var/nix/gcroots/per-user; do
          # Nix creates these optional directories on first use.
          if [ -d "$root" ]; then
            ${pkgs.findutils}/bin/find "$root" -type l -mtime +${toString cfg.maxAgeDays} -delete
          fi
        done
      '';
    };

    systemd.timers.nix-prune-aged-gcroots = {
      description = "Timer for nix-prune-aged-gcroots";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnCalendar = cfg.dates;
        Persistent = true;
      };
    };
  };
}
