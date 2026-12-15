{ config, lib, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  members = (import ../../config/moot-members.nix).homestead;
  proxyUnit = config.modules.services.mootLanFronts.hindsight.proxy.unit;
  api = "127.0.0.1:${toString config.modules.services.hindsight.ports.api}";
  proxy = ''
    reverse_proxy ${api} {
      header_up Host {upstream_hostport}
      header_up Authorization "Bearer {file./run/credentials/${proxyUnit}.service/api-key}"
      header_up -Cookie
      header_up -X-Forwarded-For
      header_up -X-Forwarded-Proto
      header_up -X-Forwarded-Host
      header_down -Set-Cookie
    }
  '';
in
{
  systemd.services.${proxyUnit}.serviceConfig.LoadCredential = [
    "api-key:${config.sops.secrets."hindsight/api-key".path}"
  ];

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
      ${lib.concatMapStrings (member: ''
        @${member.id}-read {
          header Tailscale-Node-User ${member.name}
          method GET
          path_regexp ^/(health|version|v1/version|v1/default/banks/${member.bank}/(config|pages/tree|operations/[^/]+))$
        }
        handle @${member.id}-read {
          ${proxy}
        }
        @${member.id}-write {
          header Tailscale-Node-User ${member.name}
          method POST
          path_regexp ^/v1/default/banks/${member.bank}/memories(/recall)?$
        }
        handle @${member.id}-write {
          ${proxy}
        }
      '') members}
      handle {
        respond 403
      }
    '';
  };
}
