{ config, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  nixbot = config.services.nixbot;
in
{
  modules.services.mootLanFronts.ci = {
    hostname = nodes.ci;
    proxy = {
      port = 3412;
      site = ''
        @closed path /login /login/* /logout /auth/* /settings /settings/* /metrics /api/v1/* /webhooks/*
        @read method GET HEAD

        handle @closed {
          respond 403
        }
        handle @read {
          reverse_proxy 127.0.0.1:${toString nixbot.port} {
            header_up Host ${nixbot.domain}
            header_up -Authorization
            header_up -Cookie
            header_down -Set-Cookie
            flush_interval -1
          }
        }
        handle {
          respond 403
        }
      '';
    };
  };
}
