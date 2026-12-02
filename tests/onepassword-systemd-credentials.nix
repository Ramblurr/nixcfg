{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  virtualAddress = "192.0.2.22";
  tokenSopsFile = pkgs.writeText "onepassword-provider-test-secrets.yaml" "{}\n";
  testOp = pkgs.writeShellScriptBin "op" "exit 1";
  evaluate =
    {
      name,
      consumerService ? "example",
      reference ? "op://home-ops-prod/Example/password",
      bootstrapTokenFile ? null,
      microvmSecrets ? { },
      connectReplica ? false,
    }:
    (inputs.nixpkgs.lib.nixosSystem {
      system = pkgs.stdenv.hostPlatform.system;
      modules = [
        { nixpkgs.pkgs = pkgs; }
        inputs.sops-nix.nixosModules.sops
        ../modules/services/onepassword-systemd-credentials.nix
        {
          options.site = lib.mkOption {
            type = lib.types.attrs;
            default = { };
          };
        }
        {
          boot.isContainer = true;
          networking.hostName = name;
          system.stateVersion = "26.05";
          site.net.mgmt.hosts4.onepassword-connect = [ virtualAddress ];
          sops.defaultSopsFile = tokenSopsFile;
          modules.services.onepassword-systemd-credentials = {
            package = testOp;
            consumers.${consumerService}.password = reference;
            inherit microvmSecrets;
          }
          // lib.optionalAttrs (bootstrapTokenFile != null) { inherit bootstrapTokenFile; };
          systemd.services = lib.optionalAttrs (consumerService == "example") {
            example.script = "true";
          };
        }
      ]
      ++ lib.optional connectReplica {
        options.modules.services.onepassword-connect.enable = lib.mkOption {
          type = lib.types.bool;
          default = true;
        };
      };
    }).config;
  failedAssertions = cfg: map (a: a.message) (lib.filter (a: !a.assertion) cfg.assertions);
  consumersEvaluate =
    cfg:
    let
      inherit (cfg.modules.services.onepassword-systemd-credentials) consumers;
    in
    (builtins.tryEval (builtins.deepSeq consumers consumers)).success;

  replica = evaluate {
    name = "debord";
    connectReplica = true;
    microvmSecrets.demo.API_TOKEN = "op://home-ops-prod/Example/token";
  };
  withoutReplica = evaluate { name = "debord"; };
  quine = evaluate { name = "quine"; };
  invalidReference = evaluate {
    name = "debord";
    reference = "https://example.invalid/secret";
  };
  storeBootstrapToken = failedAssertions (evaluate {
    name = "debord";
    bootstrapTokenFile = "/nix/store/example-token";
  });
  bootstrapConsumer = failedAssertions (evaluate {
    name = "debord";
    consumerService = "sops-install-secrets";
  });

  provider = replica.modules.services.onepassword-systemd-credentials;
  consumer = replica.systemd.services.example;
  microvmSecretService = replica.systemd.services."microvm-secrets-demo";
  authorizationMapFile = lib.removePrefix "credential-map:" (
    builtins.elemAt
      replica.systemd.services."onepassword-credential-provider@".serviceConfig.LoadCredential
      0
  );
  expectedAuthorizationMap = builtins.toJSON {
    "example.service".password = "op://home-ops-prod/Example/password";
    "microvm-secrets-demo.service".API_TOKEN = "op://home-ops-prod/Example/token";
  };
in
assert provider.enable;
assert !quine.modules.services.onepassword-systemd-credentials.enable;
assert failedAssertions replica == [ ];
assert failedAssertions withoutReplica == [ ];

assert
  provider.connectHosts == [
    "https://127.0.0.1:9443"
    "https://${virtualAddress}:9443"
  ];
assert
  withoutReplica.modules.services.onepassword-systemd-credentials.connectHosts == [
    "https://${virtualAddress}:9443"
  ];

assert consumersEvaluate replica;
assert !consumersEvaluate invalidReference;
assert
  storeBootstrapToken
  == [ "The 1Password provider bootstrap token must not come from the Nix store." ];
assert
  bootstrapConsumer
  == [ "Bootstrap-critical services cannot use the 1Password credential provider." ];

assert builtins.elem "onepassword-credential-provider.socket" consumer.requires;
assert builtins.elem "password:${provider.socketPath}" consumer.serviceConfig.LoadCredential;
assert builtins.elem "${pkgs.coreutils}/bin/test -s %d/password"
  consumer.serviceConfig.ExecStartPre;
assert provider.creds.example.password == "/run/credentials/example.service/password";

assert microvmSecretService.serviceConfig.LoadCredential == [ "API_TOKEN:${provider.socketPath}" ];
assert builtins.elem "microvm-secrets-demo.service" replica.systemd.services."microvm@demo".wants;
assert
  replica.systemd.services."microvm-virtiofsd@demo".unitConfig.AssertPathIsDirectory
  == "/run/microvms/secrets/demo";
pkgs.runCommand "onepassword-systemd-credentials-evaluation" { } ''
  printf %s ${lib.escapeShellArg expectedAuthorizationMap} > expected-map.json
  cmp expected-map.json ${authorizationMapFile}
  touch $out
''
