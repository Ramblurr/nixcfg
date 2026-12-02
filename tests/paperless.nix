{
  inputs,
  pkgs,
}:
let
  lib = inputs.nixpkgs.lib;

  secretFile = pkgs.writeText "paperless-caddy-secrets.yaml" "{}\n";
  testOptions =
    { lib, ... }:
    {
      options = {
        repo.secrets = lib.mkOption { type = lib.types.attrs; };
        modules.zfs.datasets.properties = lib.mkOption {
          type = lib.types.attrsOf (lib.types.attrsOf lib.types.str);
          default = { };
        };
        site.net.svc.hosts4 = lib.mkOption { type = lib.types.attrsOf (lib.types.listOf lib.types.str); };
      };
    };

  mkSystem =
    oidc:
    lib.nixosSystem {
      modules = [
        inputs.sops-nix.nixosModules.sops
        inputs.impermanence.nixosModules.impermanence
        ../modules/motd.nix
        ../modules/services/caddy.nix
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/site/gatus.nix
        ../modules/services/paperless.nix
        ../modules/services/paperless-gpt.nix
        testOptions
        {
          nixpkgs.pkgs = pkgs;
          sops.defaultSopsFile = secretFile;
          sops.age.keyFile = "/tmp/age-key.txt";
          modules.services.onepassword-systemd-credentials = {
            enable = true;
            connectHosts = [ "https://127.0.0.1:9443" ];
          };
          boot.loader.grub.devices = [ "nodev" ];
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          modules.services.caddy.edge = {
            certificateDomains = [ "example.test" ];
            acmeEmail = "admin@example.test";
          };
          system.stateVersion = "26.05";
          repo.secrets.global.nodes.mali.dataCIDR = "192.0.2.1";
          site.net.svc.hosts4.quine = [ "192.0.2.2" ];
          modules.services.paperless = {
            enable = true;
            domain = "paperless.example.test";
            ports.http = 28981;
            nfsShare = "paperless";
            user = {
              name = "paperless";
              uid = 991;
            };
            group = {
              name = "paperless";
              gid = 991;
            };
            inherit oidc;
          };
        }
      ];
    };

  disabled = (mkSystem { enable = false; }).config;
  compatibility =
    (mkSystem {
      enable = true;
      mode = "compatibility";
    }).config;
  enforced =
    (mkSystem {
      enable = true;
      mode = "enforced";
    }).config;
  sidecar =
    ((mkSystem { enable = false; }).extendModules {
      modules = [
        {
          modules.services.paperless-gpt = {
            enable = true;
            domain = "paperless-gpt.example.test";
          };
          modules.services.caddy.auth.issuerURL = "https://id.example.test";
        }
      ];
    }).config;
  sidecarService = sidecar.systemd.services.paperless-gpt;

  compatibilitySettings = compatibility.services.paperless.settings;
  enforcedSettings = enforced.services.paperless.settings;
  consumersOf = cfg: cfg.modules.services.onepassword-systemd-credentials.consumers;
in
assert !(builtins.hasAttr "PAPERLESS_APPS" disabled.services.paperless.settings);
assert
  (consumersOf disabled).paperless-secrets-setup == {
    admin-password = "op://home-ops-prod/paperless/admin-password";
    mistral-api-key = "op://home-ops-prod/paperless/mistral-api-key";
  };
assert compatibilitySettings.PAPERLESS_APPS == "allauth.socialaccount.providers.openid_connect";
assert
  (consumersOf compatibility).paperless-secrets-setup == {
    admin-password = "op://home-ops-prod/paperless/admin-password";
    mistral-api-key = "op://home-ops-prod/paperless/mistral-api-key";
    oidc-provider = "op://home-ops-prod/paperless/oidc-provider";
  };
assert !compatibilitySettings.PAPERLESS_DISABLE_REGULAR_LOGIN;
assert !compatibilitySettings.PAPERLESS_REDIRECT_LOGIN_TO_SSO;
assert enforcedSettings.PAPERLESS_DISABLE_REGULAR_LOGIN;
assert enforcedSettings.PAPERLESS_REDIRECT_LOGIN_TO_SSO;
assert !(builtins.hasAttr "PAPERLESS_AI_LLM_API_KEY" compatibilitySettings);
assert !(builtins.hasAttr "MISTRAL_API_KEY" sidecarService.environment);
assert !(builtins.hasAttr "PAPERLESS_API_TOKEN" sidecarService.environment);
assert sidecarService.environment.PAPERLESS_BASE_URL == "http://127.0.0.1:28981";
assert
  sidecar.modules.services.caddy.protectedRoutes.paperless-gpt.upstream
  == "unix/${sidecarService.environment.LISTEN_SOCKET}";
assert lib.assertMsg (builtins.elem sidecarService.serviceConfig.Group
  sidecar.users.users.${sidecar.services.caddy.user}.extraGroups
) "Caddy must be in the group that owns the paperless-gpt socket";
assert builtins.all (assertion: assertion.assertion) sidecar.assertions;
pkgs.runCommand "paperless-oidc-module-test" { } ''
  touch "$out"
''
