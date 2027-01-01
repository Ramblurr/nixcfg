{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.dev.aven;
  aven = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.aven;
in
{
  options.modules.dev.aven = {
    enable = lib.mkEnableOption "the aven task manager, with its daemon syncing in the background";
    user = lib.mkOption {
      type = lib.types.str;
      default = config.modules.users.primaryUser.username;
      defaultText = lib.literalExpression "config.modules.users.primaryUser.username";
      description = "User whose tasks the daemon syncs. Needs lingering to sync while logged out.";
    };
    server = {
      enable = lib.mkEnableOption "the aven sync server, run as `user`";
      address = lib.mkOption {
        type = lib.types.str;
        example = "100.64.0.1";
        description = "Tailnet address the server listens on. The server speaks plain HTTP.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [ aven ];

    systemd.user.services.aven-daemon = {
      description = "aven background sync";
      wantedBy = [ "default.target" ];
      unitConfig.ConditionUser = cfg.user;
      serviceConfig = {
        ExecStartPre = "${lib.getExe aven} config set sync.enabled true";
        ExecStart = "${lib.getExe aven} daemon";
        Restart = "on-failure";
        RestartSec = 5;
      };
    };

    systemd.user.services.aven-server = lib.mkIf cfg.server.enable {
      description = "aven sync server";
      wantedBy = [ "default.target" ];
      startLimitIntervalSec = 0;
      unitConfig.ConditionUser = cfg.user;
      serviceConfig = {
        ExecStart = "${lib.getExe aven} server --bind ${cfg.server.address}:3746";
        Restart = "on-failure";
        RestartSec = 5;
      };
    };
  };
}
