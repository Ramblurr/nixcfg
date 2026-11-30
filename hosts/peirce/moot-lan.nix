{ config, lib, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  inherit (config.repo.secrets.home-ops) workDomain;
  forgejo = config.modules.services.forgejo;
  mirror = config.modules.services.dependency-mirror;
  neogrok = config.modules.services.neogrok;
  codeSearch = config.modules.services.code-search-mcp;
  nixbot = "http://${lib.head config.site.net.mgmt.hosts4.mootforge}:${toString config.repo.secrets.home-ops.ports.nixbot}";
  ports = {
    src = 3411;
    ci = 3412;
  };
  loopback = port: "http://:${toString port}";
  proxyAs = host: upstream: ''
    reverse_proxy ${upstream} {
      header_up Host ${host}
      header_up -Authorization
      header_up -Cookie
      flush_interval -1
    }
  '';
in
{
  modules.services.forgejo.proxyAuthHeader = "Tailscale-Node-User";

  modules.services.mootLanFronts = {
    git = {
      hostname = nodes.git;
      upstream = "unix:${config.services.forgejo.settings.server.HTTP_ADDR}";
      nodeUserTag = "tag:moot-wright";
      supplementaryGroups = [ forgejo.httpGroup ];
    };
    src = {
      hostname = nodes.src;
      upstream = "127.0.0.1:${toString ports.src}";
    };
    ci = {
      hostname = nodes.ci;
      upstream = "127.0.0.1:${toString ports.ci}";
    };
  };

  services.caddy.virtualHosts.${loopback ports.src} = {
    listenAddresses = [ "127.0.0.1" ];
    logFormat = null;
    extraConfig = ''
      @git_refs {
        method GET HEAD
        path_regexp ^/.+/info/refs$
        query service=git-upload-pack
      }
      @git_upload {
        method POST
        path_regexp ^/.+/git-upload-pack$
      }
      @git_other path_regexp /(info/refs|git-upload-pack|git-receive-pack)$
      @mcp_read {
        method POST DELETE
        path /mcp/read
      }
      @search {
        method GET HEAD POST
        path /search /search/*
      }
      @closed path /edit /edit/* /mcp /mcp/* /search /search/*
      @browse method GET HEAD

      handle @git_refs {
        ${proxyAs mirror.domain "${mirror.listenAddress}:${toString mirror.cgitPort}"}
      }
      handle @git_upload {
        ${proxyAs mirror.domain "${mirror.listenAddress}:${toString mirror.cgitPort}"}
      }
      handle @git_other {
        respond 403
      }
      handle @mcp_read {
        request_body {
          max_size 65536
        }
        ${proxyAs mirror.domain "127.0.0.1:${toString codeSearch.port}"}
      }
      handle @search {
        ${proxyAs mirror.domain "${neogrok.listenAddress}:${toString neogrok.port}"}
      }
      handle @closed {
        respond 403
      }
      handle @browse {
        ${proxyAs mirror.domain "${mirror.listenAddress}:${toString mirror.cgitPort}"}
      }
      handle {
        respond 403
      }
    '';
  };

  services.caddy.virtualHosts.${loopback ports.ci} = {
    listenAddresses = [ "127.0.0.1" ];
    logFormat = null;
    extraConfig = ''
      @closed path /login /login/* /logout /auth/* /settings /settings/* /metrics /api/v1/* /webhooks/*
      @read method GET HEAD

      handle @closed {
        respond 403
      }
      handle @read {
        ${proxyAs "ci.${workDomain}" nixbot}
      }
      handle {
        respond 403
      }
    '';
  };
}
