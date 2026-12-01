{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  site = {
    domain = "static.example.test";
    authorizedKeys = [ "ssh-ed25519 AAAATEST" ];
  };
  evaluate =
    patch:
    (lib.evalModules {
      modules = [
        (inputs.nixpkgs + "/nixos/modules/misc/assertions.nix")
        ../modules/services/static-sites.nix
        ../hosts/james/caddy.nix
        ../hosts/james/ingress-haproxy.nix
        (
          { lib, ... }:
          {
            options.modules.services.caddy = {
              routes = lib.mkOption { default = { }; };
              protectedRoutes = lib.mkOption { default = { }; };
            };
          }
        )
        {
          _module.freeformType = lib.types.lazyAttrsOf lib.types.anything;
          _module.args.pkgs = pkgs;
          repo.secrets.global.domain = {
            be = "binary.example.test";
            caseylink = "caseylink.example.test";
            "casey.link" = "casey.example.test";
            et = "truth.example.test";
            family = "family.example.test";
            home = "home.example.test";
            moot = "moot.example.test";
            ov = "vagrancy.example.test";
            partner = "partner.example.test";
            work = "work.example.test";
            work2 = "legacy-work.example.test";
          };
          modules.services.staticSites.sites.primary = site // {
            path = "/docs/";
          };
        }
        patch
      ];
    }).config;
  failures =
    patch:
    map (entry: entry.message) (lib.filter (entry: !entry.assertion) (evaluate patch).assertions);
  rejects = patch: message: lib.any (lib.hasInfix message) (failures patch);
  sameUser = {
    modules.services.staticSites.sites = {
      first = site // {
        path = "/first/";
        deployUser = "shared-deploy";
      };
      second = site // {
        path = "/second/";
        deployUser = "shared-deploy";
        enable = false;
      };
    };
  };
  sharedHost = {
    modules.services.staticSites.sites = {
      first = site // {
        path = "/first/";
      };
      second = site // {
        path = "/second/";
        deployUser = "custom-publisher";
      };
    };
  };
  disabled = evaluate {
    modules.services.staticSites.sites.primary.enable = false;
  };
in
assert failures sharedHost == [ ];
assert rejects sameUser "different deployment user";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    path = "/missing-slash";
  };
} "normalized URL mount";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    path = "/../escape/";
  };
} "normalized URL mount";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    domain = "*.example.test";
  };
} "exact lowercase DNS";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    deployUser = "root";
  };
} "reserved service accounts";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    authorizedKeys = [ ];
  };
} "public key";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    directory = "/var/lib/static-sites";
  };
} "directory beneath";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    directory = "/var/lib/static-sites/primary/child";
  };
} "directories must not overlap";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    path = "/docs/child/";
  };
} "URL mounts";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    domain = "data-star.guide";
  };
} "existing James route";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    domain = "books.home.example.test";
  };
} "shadow a Dewey";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    cacheControlByPath."/assets/*.js" = "no-cache";
  };
} "cache overrides";
assert rejects {
  modules.services.staticSites.sites.bad = site // {
    cacheControlByMimeType."*/javascript" = "no-cache";
  };
} "cache overrides";
assert disabled.modules.services.staticSites.handlersByDomain == { };
assert disabled.users.users.primary-deploy.openssh.authorizedKeys.keys == [ ];
assert lib.hasInfix (builtins.unsafeDiscardStringContext "ForceCommand ${pkgs.coreutils}/bin/false")
  disabled.services.openssh.extraConfig;
assert builtins.elem "d /var/lib/static-sites/primary 0755 primary-deploy primary-deploy - -"
  disabled.systemd.tmpfiles.rules;
pkgs.runCommand "static-sites-eval-test" { } "touch $out"
