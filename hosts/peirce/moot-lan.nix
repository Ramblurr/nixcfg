{ config, ... }:
let
  inherit (import ../../config/moot-lan.nix) nodes;
  mirror = config.modules.services.dependency-mirror;
  neogrok = config.modules.services.neogrok;
  codeSearch = config.modules.services.code-search-mcp;
  ports.src = 3411;
  loopback = port: "http://:${toString port}";
  proxyAs = host: upstream: ''
    reverse_proxy ${upstream} {
      header_up Host ${host}
      header_up -Authorization
      header_up -Cookie
      header_down -Set-Cookie
      flush_interval -1
    }
  '';
in
{
  services.forgejo.settings.repository.ENABLE_PUSH_CREATE_USER = true;

  modules.services.mootGitFront.enable = true;
  modules.services.mootLanFronts = {
    git = {
      hostname = nodes.git;
      nodeUsers = {
        tag = "tag:moot-wright";
        names = import ../../config/moot-wrights.nix;
      };
    };
    src = {
      hostname = nodes.src;
      upstream = "127.0.0.1:${toString ports.src}";
    };
  };

  modules.services.caddy.adminSocket = true;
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
      @mcp_read path /mcp/read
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
}
