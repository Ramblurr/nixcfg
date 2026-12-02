{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config.repo.secrets.global) code codeWork email;
  inherit (config.repo.secrets.global.domain)
    be
    caseylink
    et
    home
    ov
    partner
    work
    work2
    ;
  caseyLink = config.repo.secrets.global.domain."casey.link";
  ingressRoutes = import ./ingress-routes.nix { inherit config; };
  docsDeployUser = "docs.${work}";
  inherit (config.repo.secrets.local) atprotoDid;

  socketAddress = "unix//run/caddy/james-ingress.sock|0660";
  accessLog = "/var/log/caddy/access.log";
  reportDir = "/var/lib/goaccess";
  workRoot = "/var/lib/static-web/${work}/www";
  docsBackendSocket = "unix//var/lib/static-web/${work}/docs/.run/docs-site.sock";
  docsHookSocket = "unix//var/lib/static-web/${work}/docs/.run/github-docs-hook.sock";
  workHookSocket = "unix//var/lib/static-web/${work}/.run/github-work-site-deploy-${work}.sock";
  caseyLinkSocket = "unix//var/lib/${caseyLink}/.run/site.sock";

  tlsAlpn = ''
    tls {
      issuer acme {
        dir https://acme-v02.api.letsencrypt.org/directory
        email ${email.acme}
        disable_http_challenge
        alt_tlsalpn_port 8443
      }
    }
  '';

  canonicalRedirect = ''
    redir https://${work}{http.request.uri} 301
  '';
  davRedirects = ''
    handle /.well-known/carddav {
      redir https://dav.${home}/dav/ 301
    }
    handle /.well-known/caldav {
      redir https://dav.${home}/dav/ 301
    }
  '';
  atprotoResponse = ''
    handle /.well-known/atproto-did {
      header Content-Type text/plain
      respond ${builtins.toJSON atprotoDid} 200
    }
  '';

  docsHandler = ''
    handle /_deploy* {
      reverse_proxy ${docsHookSocket}
    }
    handle {
      reverse_proxy ${docsBackendSocket}
    }
  '';

  workHandler = ''
    handle /_deploy* {
      reverse_proxy ${workHookSocket}
    }
    ${davRedirects}
    handle /.well-known/matrix/server {
      header Content-Type application/json
      respond ${builtins.toJSON (builtins.toJSON { "m.server" = "matrix.${work}:443"; })} 200
    }
    handle /.well-known/matrix/client {
      header Content-Type application/json
      header Access-Control-Allow-Origin *
      respond ${
        builtins.toJSON (
          builtins.toJSON {
            "m.homeserver"."base_url" = "https://matrix.${work}";
          }
        )
      } 200
    }
    root * ${workRoot}
    file_server
  '';

  t3HookErrorLogger = "t3_hooks";
  t3HooksHandler = ''
    log_skip
    log_name ${t3HookErrorLogger}
    request_body {
      max_size 1MB
    }
    @hook_not_post not method POST
    ${lib.concatMapAttrsStringSep "\n" (name: upstream: ''
      handle_path /t3/${name}/* {
        @t3_scheduled_task_hook path_regexp ^/scheduled-task:[^/]+/[A-Za-z0-9_-]+$
        handle @t3_scheduled_task_hook {
          respond @hook_not_post 405
          rewrite * /api/hooks{path}
          reverse_proxy https://${upstream}
        }
        respond 404
      }
    '') ingressRoutes.t3HookHosts}
    @hook_upgrade expression `{http.request.header.Upgrade} != "" || {http.request.header.Connection}.matches("(?i)upgrade")`
    ${lib.concatMapAttrsStringSep "\n" (name: upstream: ''
      @swamp_${name}_github expression `{http.request.orig_uri} == "/swamp/${name}/github"`
      handle @swamp_${name}_github {
        respond @hook_upgrade 400
        respond @hook_not_post 405
        rewrite * /hooks/github
        reverse_proxy https://${upstream}
      }
    '') ingressRoutes.swampHookHosts}
    handle {
      respond 404
    }
  '';
  baseRoutes = {
    data-star-guide = {
      hosts = [ "data-star.guide" ];
      bind = "127.0.0.1";
      port = ":8443";
      tlsConfig = tlsAlpn;
      handler = ''
        handle / {
          redir https://data-star.dev/ 301
        }
        handle {
          respond 404
        }
      '';
    };
    stardustdb-guide = {
      hosts = [ "stardustdb.guide" ];
      bind = "127.0.0.1";
      port = ":8443";
      tlsConfig = tlsAlpn;
      handler = "redir https://guide.stardustdb.com/ 301";
    };
    home = {
      hosts = [ home ];
      handler = "redir https://id.${home}/ 302";
    };
    binary-elysium = {
      hosts = [
        be
        "www.${be}"
      ];
      handler = canonicalRedirect;
    };
    casey-link = {
      hosts = [
        caseyLink
        "www.${caseyLink}"
      ];
      handler = ''
        ${davRedirects}
        ${atprotoResponse}
        reverse_proxy ${caseyLinkSocket}
      '';
    };
    casey-link-code = {
      hosts = [ "code.${caseyLink}" ];
      handler = "redir ${code} 302";
    };
    caseylink = {
      hosts = [
        caseylink
        "www.${caseylink}"
      ];
      handler = ''
        ${davRedirects}
        ${canonicalRedirect}
      '';
    };
    caseylink-code = {
      hosts = [ "code.${caseylink}" ];
      handler = "redir ${code} 302";
    };
    work-code = {
      hosts = [ "code.${work}" ];
      handler = "redir ${codeWork} 302";
    };
    work-docs = {
      hosts = [ "docs.${work}" ];
      handler = docsHandler;
    };
    t3-hooks = {
      hosts = [ "hooks.${work}" ];
      handler = t3HooksHandler;
    };
    elusive-truth = {
      hosts = [
        et
        "www.${et}"
      ];
      handler = canonicalRedirect;
    };
    pocket-id-work = {
      hosts = [ "id.${work}" ];
      handler = "reverse_proxy http://127.0.0.1:1412";
    };
    pocket-id-home = {
      hosts = [ "id.${home}" ];
      handler = "reverse_proxy http://127.0.0.1:1411";
    };
    goaccess = {
      hosts = [ "logs.${work}" ];
      handler = ''
        @plain_goaccess_allowed remote_ip 100.64.0.0/10
        handle @plain_goaccess_allowed {
          root * ${reportDir}
          file_server
        }
        respond 403
      '';
    };
    on-vagrancy = {
      hosts = [
        ov
        "www.${ov}"
      ];
      handler = canonicalRedirect;
    };
    work-legacy = {
      hosts = [
        work2
        "www.${work2}"
      ];
      handler = canonicalRedirect;
    };
    work = {
      hosts = [
        work
        "www.${work}"
      ];
      handler = workHandler;
    };
    partner = {
      hosts = [
        partner
        "www.${partner}"
      ];
      handler = ''
        ${davRedirects}
        root * /var/lib/static-web/${partner}
        file_server
      '';
    };
  };

  staticHandlers = config.modules.services.staticSites.handlersByDomain;
  staticDomains = builtins.attrNames staticHandlers;
  baseHosts = lib.concatMap (route: route.hosts) (builtins.attrValues baseRoutes);
  routes =
    lib.filterAttrs (_: route: route.hosts != [ ]) (
      lib.mapAttrs (
        _: route:
        route
        // {
          hosts = lib.filter (host: !builtins.elem host staticDomains) route.hosts;
        }
      ) baseRoutes
    )
    // lib.mapAttrs' (
      domain: handler:
      let
        existing = lib.findFirst (route: builtins.elem domain route.hosts) { handler = "respond 404"; } (
          builtins.attrValues baseRoutes
        );
      in
      lib.nameValuePair "static-${domain}" (
        existing
        // {
          hosts = [ domain ];
          bind = "127.0.0.1";
          port = ":8443";
          tlsConfig = tlsAlpn;
          handler = ''
            ${handler}
            handle {
              ${existing.handler}
            }
          '';
        }
      )
    ) staticHandlers;

  routeId = name: lib.replaceStrings [ "-" "." ] [ "_" "_" ] name;
  certificateHosts = lib.concatMap (route: route.hosts) (builtins.attrValues routes);
  mkAccessLog = ''
    log {
      output file ${accessLog} {
        mode 0660
        roll_size 100MiB
        roll_keep 10
        roll_keep_for 720h
      }
      format json
    }
  '';
  mkSite =
    name: route:
    let
      matcher = "@plain_${routeId name}";
      addresses = lib.concatStringsSep ", " (
        map (host: "https://${host}${route.port or ""}") route.hosts
      );
    in
    ''
      ${addresses} {
        bind ${route.bind or socketAddress}
        ${route.tlsConfig or ""}
        ${mkAccessLog}
        route {
          ${matcher} host ${lib.concatStringsSep " " route.hosts}
          handle ${matcher} {
            ${route.handler}
          }
          respond 421
        }
        ${lib.optionalString (route ? errorHandler) ''
          handle_errors {
            ${route.errorHandler}
          }
        ''}
      }
    '';
in
{
  config = {
    assertions = [
      {
        assertion = lib.all (
          site: !site.enable || site.path != "/" || !builtins.elem site.domain baseHosts
        ) (builtins.attrValues config.modules.services.staticSites.sites);
        message = "A static root mount must not replace an existing James route; use a subpath or a new hostname";
      }
      {
        assertion = builtins.length (lib.unique certificateHosts) == builtins.length certificateHosts;
        message = "James Caddy certificate hosts must be unique";
      }
      {
        assertion = config.modules.services.caddy.routes == { };
        message = "James direct Caddy configuration does not consume shared route registrations";
      }
      {
        assertion = config.modules.services.caddy.protectedRoutes == { };
        message = "James direct Caddy configuration does not consume protected route registrations";
      }
    ];

    sops.secrets.desec_api_token = { };
    sops.templates.james-caddy-env = {
      owner = "caddy";
      group = "caddy";
      mode = "0400";
      restartUnits = [ "caddy.service" ];
      content = "DESEC_API_TOKEN=${config.sops.placeholder.desec_api_token}";
    };

    environment.persistence."/persist".directories = [ "/var/lib/caddy" ];

    services.caddy = {
      enable = true;
      package = pkgs.caddy-with-security;
      environmentFile = config.sops.templates.james-caddy-env.path;
      openFirewall = false;
      globalConfig = ''
        auto_https disable_redirects
        email ${email.acme}
        cert_issuer acme {
          dir https://acme-v02.api.letsencrypt.org/directory
          email ${email.acme}
          dns desec {
            token {env.DESEC_API_TOKEN}
          }
          propagation_delay 5m
          propagation_timeout 12m
          resolvers ns.desec.ch:53 ns.desec.cz:53 ns.desec.li:53 ns1.desec.io:53 ns2.desec.org:53
        }
        admin 127.0.0.1:2019
        servers {
          protocols h1 h2
          strict_sni_host on
          listener_wrappers {
            proxy_protocol {
              timeout 5s
              fallback_policy require
            }
            tls
          }
        }
        log t3_hook_errors {
          include http.log.error.${t3HookErrorLogger}
          level ERROR
          format filter {
            wrap json
            request>uri delete
            request>headers delete
          }
        }
        log t3_hook_proxy_errors {
          include http.handlers.reverse_proxy
          level ERROR
          format filter {
            wrap json
            request>uri regexp "^/+api/+hooks(/.*)?$" "/api/hooks/REDACTED"
            request>headers delete
          }
        }
      '';
      extraConfig = lib.concatStringsSep "\n" (lib.mapAttrsToList mkSite routes);
    };

    users.users.caddy.extraGroups = [
      caseyLink
      docsDeployUser
    ];

    systemd.services.caddy = {
      requires = [ "sops-install-secrets.service" ];
      after = [ "sops-install-secrets.service" ];
      unitConfig.RequiresMountsFor = [
        "/var/lib/caddy"
        "/var/lib/goaccess"
        "/var/lib/static-web"
        "/var/lib/${caseyLink}"
      ];
      serviceConfig = {
        CapabilityBoundingSet = [ ];
        AmbientCapabilities = [ ];
        RuntimeDirectory = "caddy";
        RuntimeDirectoryMode = "0750";
        LockPersonality = true;
        MemoryDenyWriteExecute = true;
        PrivateTmp = true;
        ProtectClock = true;
        ProtectControlGroups = true;
        ProtectHostname = true;
        ProtectKernelLogs = true;
        ProtectKernelModules = true;
        ProtectKernelTunables = true;
        ProtectSystem = "strict";
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
          "AF_INET6"
          "AF_NETLINK"
        ];
        RestrictNamespaces = true;
        RestrictRealtime = true;
        RestrictSUIDSGID = true;
      };
    };
  };
}
