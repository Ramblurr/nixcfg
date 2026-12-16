{ config, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  nixbot = config.services.nixbot;
  proxyUnit = config.modules.services.mootLanFronts.ci.proxy.unit;
  proxyNixbot = authorization: ''
    reverse_proxy 127.0.0.1:${toString nixbot.port} {
      header_up Host ${nixbot.domain}
      header_up -Cookie
      header_up -Tailscale-Node-User
      ${authorization}
      header_down -Set-Cookie
      flush_interval -1
    }
  '';
in
{
  modules.services.mootLanFronts.ci = {
    hostname = nodes.ci;
    nodeUsers = {
      tag = "tag:moot-wright";
      names = [ "workstead" ];
    };
    proxy = {
      credentials.nixbot-token = "op://home-ops-prod/nixbot moot-ci workstead/credential";
      site = ''
        @closed path /login /login/* /logout /auth/* /settings /settings/* /metrics /api/v1/* /webhooks/*
        @encoded_write {
          method POST
          expression `{http.request.uri}.matches('(?i)^[^?]*(%2f|%5c|\\.\\.)')`
        }
        @read method GET HEAD
        @write {
          method POST
          header Tailscale-Node-User workstead
          path_regexp ^/api/repos/[^/]+/[^/]+/[^/]+/(enable|disable|builds/[0-9]+/(restart|cancel|effects/(restart|cancel)|attrs/.+/(restart|cancel)))$
        }

        handle @closed {
          respond 403
        }
        handle @encoded_write {
          respond 403
        }
        handle @read {
          ${proxyNixbot "header_up -Authorization"}
        }
        handle @write {
          ${proxyNixbot ''header_up Authorization "Bearer {file./run/credentials/${proxyUnit}.service/nixbot-token}"''}
        }
        handle {
          respond 403
        }
      '';
    };
  };
}
