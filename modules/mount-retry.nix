{
  config,
  lib,
  utils,
  ...
}:
let
  mountPoints = config.modules.mount-retry.mountPoints;
  unitName = path: "${utils.escapeSystemdPath path}.mount";
in
{
  options.modules.mount-retry = {
    mountPoints = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "nofail mounts whose mount and unmount give up after timeoutSec and whose failed start is retried every retryInterval until it succeeds, for servers that may be away while this host boots.";
    };
    timeoutSec = lib.mkOption {
      type = lib.types.str;
      default = "30s";
      description = "Mount and unmount timeout applied to each managed mount unit.";
    };
    retryInterval = lib.mkOption {
      type = lib.types.str;
      default = "30s";
      description = "Delay between mount-retry attempts after a failed mount.";
    };
  };
  config = lib.mkIf (mountPoints != [ ]) {
    assertions = map (path: {
      assertion = lib.elem "nofail" (config.fileSystems.${path}.options or [ ]);
      message = "modules.mount-retry: ${path} must be a fileSystems entry with nofail, so boot does not wait for it.";
    }) mountPoints;
    systemd.units = lib.listToAttrs (
      map (
        path:
        lib.nameValuePair (unitName path) {
          overrideStrategy = "asDropin";
          text = ''
            [Unit]
            OnFailure=mount-retry@${unitName path}.service
            [Mount]
            TimeoutSec=${config.modules.mount-retry.timeoutSec}
          '';
        }
      ) mountPoints
    );
    systemd.services."mount-retry@" = {
      description = "Retry %i until it mounts";
      unitConfig.StartLimitIntervalSec = 0;
      serviceConfig = {
        ExecStart = "${config.systemd.package}/bin/systemctl start %i";
        Restart = "on-failure";
        RestartSec = config.modules.mount-retry.retryInterval;
      };
    };
  };
}
