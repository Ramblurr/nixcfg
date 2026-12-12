{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.services.mootGitFront;
  forgejo = config.modules.services.forgejo;
  socketDir = "/run/moot-lan-git";
  proxyForgejo = ''
    uri query -token
    uri query -access_token
    reverse_proxy unix/${config.services.forgejo.settings.server.HTTP_ADDR} {
      header_up Host ${forgejo.domain}
      header_up -Authorization
      header_up -Cookie
      header_up -Signature
      header_up -X-Ssh-Certificate
      header_down -Set-Cookie
      flush_interval -1
    }
  '';
in
{
  options.modules.services.mootGitFront.enable = lib.mkEnableOption ''
    the allowlist behind the tailnet front mootLanFronts.git for this host's
    Forgejo: git smart HTTP and GETs on a short list of repo API routes, signed
    in as the caller's Tailscale-Node-User. The host sets the front's hostname
    and nodeUsers
  '';

  config = lib.mkIf cfg.enable {
    modules.services.forgejo.proxyAuthHeader = "Tailscale-Node-User";
    modules.services.mootLanFronts.git.upstream = "unix:${socketDir}/http.sock";

    modules.services.caddy.adminSocket = true;
    systemd.services.caddy.serviceConfig = {
      ExecStartPre = [
        "+${lib.getExe' pkgs.coreutils "install"} -d -o ${config.services.caddy.user} -g moot-lan -m 0750 ${socketDir}"
      ];
      ReadWritePaths = [ "-${socketDir}" ];
    };

    services.caddy.virtualHosts."http://:3410" = {
      listenAddresses = [ "unix/${socketDir}/http.sock|0222" ];
      logFormat = null;
      extraConfig = ''
        @git_refs {
          method GET
          path_regexp ^/[^/]+/[^/]+/info/refs$
          expression `{http.request.uri.query}.matches('^service=git-(upload|receive)-pack$')`
        }
        @git_rpc {
          method POST
          path_regexp ^/[^/]+/[^/]+/git-(upload|receive)-pack$
          header_regexp Content-Type ^application/x-git-(upload|receive)-pack-request$
        }
        @encoded expression `{http.request.uri}.matches('(?i)%2f|%5c|\\.\\.')`
        @api_read {
          method GET
          path_regexp ^/api/v1/repos/[^/]+/[^/]+(/(branches(/[^/]+)?|commits(/[^/]+(/(status|statuses))?)?|statuses/[^/]+|contents(/.*)?|raw/.+|issues(/[0-9]+(/comments)?)?|pulls(/[0-9]+(/(files|commits|reviews))?)?))?$
        }

        handle @encoded {
          respond 403
        }
        handle @git_refs {
          ${proxyForgejo}
        }
        handle @git_rpc {
          request_body {
            max_size 1GB
          }
          ${proxyForgejo}
        }
        handle @api_read {
          ${proxyForgejo}
        }
        handle {
          respond 403
        }
      '';
    };
  };
}
