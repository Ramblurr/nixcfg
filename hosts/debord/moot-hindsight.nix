{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  inherit (config.repo.secrets.global.domain) tailnet;
  swampHere = config.modules.services.household-swamp.host == config.networking.hostName;
  members = (import ../../config/moot-members.nix).homestead;
  proxyUnit = config.modules.services.mootLanFronts.hindsight.proxy.unit;
  api = "127.0.0.1:${toString config.modules.services.hindsight.ports.api}";
  householdUnit = "household-hindsight";
  banks = lib.concatMapStringsSep "|" (member: member.bank) members;
  memoryCalls = "^/v1/default/banks/(${banks})/(memories(/recall)?|reflect)$";
  socketGroup = "${householdUnit}-socket";
  inherit (import ../../modules/services/moot-proxy.nix { inherit lib pkgs; }) proxyService;
  credential = "api-key:${config.sops.secrets."hindsight/api-key".path}";
  proxy = unit: ''
    reverse_proxy ${api} {
      header_up Host {upstream_hostport}
      header_up Authorization "Bearer {file./run/credentials/${unit}.service/api-key}"
      header_up -Cookie
      header_up -X-Forwarded-For
      header_up -X-Forwarded-Proto
      header_up -X-Forwarded-Host
      header_down -Set-Cookie
    }
  '';
in
{
  users.groups.${socketGroup} = { };
  systemd.services.household-swamp = lib.mkIf swampHere {
    serviceConfig.SupplementaryGroups = [ socketGroup ];
  };

  systemd.services.${householdUnit} = lib.mkMerge [
    (proxyService {
      unit = householdUnit;
      group = socketGroup;
      description = "Mycroft memory access for the household swamp server";
      site = ''
        @memory {
          method POST
          expression `{http.request.uri}.matches('${memoryCalls}')`
        }
        handle @memory {
          ${proxy householdUnit}
        }
        handle {
          respond 403
        }
      '';
    })
    { serviceConfig.LoadCredential = [ credential ]; }
  ];

  systemd.services.${proxyUnit}.serviceConfig.LoadCredential = [ credential ];

  modules.services.mootLanFronts.hindsight = {
    hostname = nodes.hindsight;
    user = "moot-hindsight";
    tag = "tag:moot-hindsight";
    authKey = "op://home-ops-prod/moot-hindsight/auth-key";
    nodeUsers = {
      tag = "tag:moot-homestead";
      names = map (member: member.name) members;
    };
    proxy.site = ''
      @unclean expression `{http.request.uri}.matches('^[^?]*(%|//|/\\.)')`
      @origin header Origin *

      handle @unclean {
        respond 403
      }
      handle @origin {
        respond 403
      }
      ${
        lib.optionalString (!swampHere) ''
          @swamp-memory {
            header Tailscale-Node-Tags tag:moot-swamp
            header Tailscale-Node-Name ${nodes.swamp}.${tailnet}
            method POST
            expression `{http.request.uri}.matches('${memoryCalls}')`
          }
          handle @swamp-memory {
            ${proxy proxyUnit}
          }
        ''
      }${
        lib.concatMapStrings (member: ''
          @${member.id}-read {
            header Tailscale-Node-User ${member.name}
            method GET
            path_regexp ^/(health|version|v1/version|v1/default/banks/${member.bank}/(config|pages/tree|operations/[^/]+))$
          }
          handle @${member.id}-read {
            ${proxy proxyUnit}
          }
          @${member.id}-write {
            header Tailscale-Node-User ${member.name}
            method POST
            path_regexp ^/v1/default/banks/${member.bank}/memories(/recall)?$
          }
          handle @${member.id}-write {
            ${proxy proxyUnit}
          }
        '') members
      }
      handle {
        respond 403
      }
    '';
  };
}
