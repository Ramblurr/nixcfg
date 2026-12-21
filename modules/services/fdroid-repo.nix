{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.fdroid-repo;
  group = config.users.users.${cfg.owner}.group;
in
{
  options.modules.services.fdroid-repo = {
    enable = lib.mkEnableOption "a static private F-Droid repository";
    domain = lib.mkOption {
      type = lib.types.nonEmptyStr;
      description = "Hostname that serves the repository under /repo";
    };
    allowedRemoteIPs = lib.mkOption {
      type = lib.types.nonEmptyListOf lib.types.nonEmptyStr;
      description = "Peer addresses or CIDRs allowed to read the repository";
    };
    owner = lib.mkOption {
      type = lib.types.nonEmptyStr;
      description = "Existing SSH user that uploads and promotes releases";
    };
    dataDir = lib.mkOption {
      type = lib.types.nonEmptyStr;
      default = "/var/lib/fdroid";
      description = "Directory holding staging, releases and the current release link";
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [ pkgs.rsync ];
    environment.persistence."/persist".directories = [
      {
        directory = cfg.dataDir;
        user = cfg.owner;
        inherit group;
        mode = "0755";
      }
    ];
    systemd.tmpfiles.rules = [ "d ${cfg.dataDir} 0755 ${cfg.owner} ${group} - -" ];
    modules.services.caddy.routes.fdroid-repo = {
      publicHost = cfg.domain;
      inherit (cfg) allowedRemoteIPs;
      handlerConfig = ''
        redir / /repo/
        redir /repo /repo/
        handle /repo/* {
          root * ${cfg.dataDir}/current
          file_server
        }
        handle {
          respond 404
        }
      '';
    };
  };
}
