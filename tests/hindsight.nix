{ inputs, pkgs }:

let
  testSecrets = ./fixtures/hindsight.sops.yaml;
  testCaddyOptions = { lib, ... }: {
    options.modules.services.caddy.routes = lib.mkOption {
      type = lib.types.attrsOf lib.types.attrs;
      default = { };
    };
  };
  latencyEnvironment = {
    HINDSIGHT_API_CONSOLIDATION_LLM_MAX_CONCURRENT = "1";
    HINDSIGHT_API_CONSOLIDATION_LLM_PARALLELISM = "1";
    HINDSIGHT_API_RERANKER_LOCAL_BUCKET_BATCHING = "true";
    HINDSIGHT_API_RERANKER_LOCAL_MAX_CONCURRENT = "1";
    HINDSIGHT_API_RETAIN_LLM_MAX_CONCURRENT = "2";
    HINDSIGHT_API_WORKER_MAX_SLOTS = "4";
  };
  expectedLatencyEnvironment = [
    "HINDSIGHT_API_CONSOLIDATION_LLM_MAX_CONCURRENT=1"
    "HINDSIGHT_API_CONSOLIDATION_LLM_PARALLELISM=1"
    "HINDSIGHT_API_RERANKER_LOCAL_BUCKET_BATCHING=true"
    "HINDSIGHT_API_RERANKER_LOCAL_MAX_CONCURRENT=1"
    "HINDSIGHT_API_RETAIN_LLM_MAX_CONCURRENT=2"
    "HINDSIGHT_API_WORKER_MAX_SLOTS=4"
  ];
  testHindsightServer = pkgs.writeShellApplication {
    name = "hindsight-test-server";
    runtimeInputs = [ pkgs.busybox ];
    text = ''
      mkdir -p \
        /tmp/hindsight-test/api/cgi-bin \
        /tmp/hindsight-test/api/v1/default \
        /tmp/hindsight-test/control-plane/api
      cat > /tmp/hindsight-test/api/cgi-bin/consume <<'EOF'
      #!/bin/sh
      dd of=/dev/null bs=65536 2>/dev/null
      printf 'Content-Type: text/plain\r\n\r\nconsumed\n'
      EOF
      chmod +x /tmp/hindsight-test/api/cgi-bin/consume
      printf '%s\n' healthy > /tmp/hindsight-test/api/health
      printf '%s\n' '{"api_version":"test"}' > /tmp/hindsight-test/api/version
      printf '%s\n' '{"banks":[]}' > /tmp/hindsight-test/api/v1/default/banks
      printf '%s\n' hindsight-control-plane > /tmp/hindsight-test/control-plane/index.html
      printf '%s\n' control-plane-api > /tmp/hindsight-test/control-plane/api/health
      httpd -f -p 8888 -h /tmp/hindsight-test/api &
      httpd -f -p 9999 -h /tmp/hindsight-test/control-plane &
      wait
    '';
  };

  testHindsightImage = pkgs.dockerTools.buildLayeredImage {
    name = "hindsight-test";
    tag = "latest";
    contents = [
      pkgs.busybox
      pkgs.python3
      testHindsightServer
    ];
    config = {
      Entrypoint = [ "${testHindsightServer}/bin/hindsight-test-server" ];
      Env = [
        "PATH=${
          pkgs.lib.makeBinPath [
            pkgs.busybox
            pkgs.python3
          ]
        }"
      ];
    };
  };

  testPostgresServer = pkgs.writeShellApplication {
    name = "hindsight-test-postgres";
    runtimeInputs = [
      pkgs.busybox
      pkgs.gnugrep
    ];
    text = ''
      test "$POSTGRES_USER" = hindsight
      test "$POSTGRES_DB" = hindsight
      test "$POSTGRES_PASSWORD" = test-postgres-password
      grep -Fxq 'CREATE EXTENSION IF NOT EXISTS vector;' \
        /docker-entrypoint-initdb.d/10-hindsight.sql
      mkdir -p /var/lib/postgresql/18/docker
      printf '%s\n' initialized > /var/lib/postgresql/18/docker/hindsight-test
      exec sleep infinity
    '';
  };

  testPgReady = pkgs.writeShellApplication {
    name = "pg_isready";
    text = "exit 0";
  };

  testPostgresImage = pkgs.dockerTools.buildLayeredImage {
    name = "hindsight-postgres-test";
    tag = "latest";
    contents = [
      pkgs.busybox
      pkgs.gnugrep
      testPgReady
      testPostgresServer
    ];
    config = {
      Entrypoint = [ "${testPostgresServer}/bin/hindsight-test-postgres" ];
      Env = [
        "PATH=${
          pkgs.lib.makeBinPath [
            pkgs.busybox
            pkgs.gnugrep
            testPgReady
          ]
        }"
      ];
    };
  };

  hindsightModule = {
    imports = [
      inputs.impermanence.nixosModules.impermanence
      (import ../modules/quadlet-nix.nix inputs)
      inputs.sops-nix.nixosModules.sops
      ../modules/zfs-attrs.nix
      testCaddyOptions
      ../modules/site/gatus.nix
      ../modules/services/hindsight.nix
    ];

    networking.hostName = "debord";
    system.stateVersion = "26.05";

    fileSystems."/persist" = {
      device = "tmpfs";
      fsType = "tmpfs";
      neededForBoot = true;
    };

    sops = {
      defaultSopsFile = testSecrets;
      age.keyFile = "/etc/sops/age/keys.txt";
    };
  };

  mixed =
    (inputs.nixpkgs.lib.nixosSystem {
      system = pkgs.stdenv.hostPlatform.system;
      modules = [
        hindsightModule
        {
          modules.services.hindsight = {
            enable = true;
            domain = "hindsight.example.test";
            acmeHost = "example.test";
            llm = {
              retain.profile = "openai-gpt-4.1-nano";
              consolidation.profile = "cerebras-gemma-4-31b";
              reflect.profile = "openai-codex-gpt-5.4-mini";
            };
            embeddings.profile = "openai-large";
            decisionModel = {
              provider = "hindsight";
              apiKeySecret = "hindsight/decision-model-api-key";
            };
          };
        }
      ];
    }).config;
  mixedApp = mixed.virtualisation.quadlet.containers.hindsight.containerConfig;
  mixedSecretLines = lib.splitString "\n" mixed.sops.templates."hindsight-app.env".content;
  secretLine = variable: secret: "${variable}=${mixed.sops.placeholder.${secret}}";
  inherit (pkgs) lib;
in
assert lib.assertMsg (lib.all (entry: lib.elem entry mixedApp.Environment) [
  "HINDSIGHT_API_RETAIN_LLM_PROVIDER=openai"
  "HINDSIGHT_API_RETAIN_LLM_MODEL=gpt-4.1-nano"
  "HINDSIGHT_API_CONSOLIDATION_LLM_PROVIDER=openai"
  "HINDSIGHT_API_CONSOLIDATION_LLM_MODEL=gemma-4-31b"
  "HINDSIGHT_API_CONSOLIDATION_LLM_BASE_URL=https://api.cerebras.ai/v1"
  "HINDSIGHT_API_REFLECT_LLM_PROVIDER=openai-codex"
  "HINDSIGHT_API_REFLECT_LLM_MODEL=gpt-5.4-mini"
  "HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL=text-embedding-3-large"
  "HINDSIGHT_API_DECISION_MODEL_PROVIDER=hindsight"
]) "Retain, consolidation and reflect must each run on their own selected provider and model.";
assert lib.assertMsg (lib.all (line: lib.elem line mixedSecretLines) [
  (secretLine "HINDSIGHT_API_RETAIN_LLM_API_KEY" "hindsight/openai-api-key")
  (secretLine "HINDSIGHT_API_CONSOLIDATION_LLM_API_KEY" "hindsight/cerebras-api-key")
  (secretLine "HINDSIGHT_API_EMBEDDINGS_OPENAI_API_KEY" "hindsight/openai-api-key")
  (secretLine "HINDSIGHT_API_DECISION_MODEL_API_KEY" "hindsight/decision-model-api-key")
]) "Each SOPS-keyed operation must receive its own provider's secret through the environment file.";
assert lib.assertMsg (
  !(lib.any (lib.hasPrefix "HINDSIGHT_API_REFLECT_LLM_API_KEY=") (
    mixedSecretLines ++ mixedApp.Environment
  ))
  && lib.elem "CODEX_HOME=/var/lib/hindsight/codex" mixedApp.Environment
  && lib.any (lib.hasSuffix ":/var/lib/hindsight/codex:U") mixedApp.Volume
) "Codex OAuth reflect must get its mounted OAuth state and no API key.";
assert lib.assertMsg (
  !(lib.any (lib.hasPrefix "HINDSIGHT_API_DECISION_MODEL_API_KEY=") mixedApp.Environment)
) "A SOPS decision-model key must not appear in the unit environment.";
assert lib.assertMsg (lib.elem mixed.sops.templates."hindsight-app.env".path
  mixedApp.EnvironmentFile
) "The Hindsight container must read the rendered environment file that carries the provider keys.";
pkgs.testers.runNixOSTest {
  name = "hindsight-rootless";

  nodes.machine = {
    imports = [
      hindsightModule
    ];

    modules.services.hindsight = {
      enable = true;
      domain = "hindsight.example.test";
      acmeHost = "example.test";
      image = "docker-archive:${testHindsightImage}";
      postgresImage = "docker-archive:${testPostgresImage}";
      llm = {
        retain.profile = "openai-gpt-5-mini";
        reflect.profile = "openai-gpt-5-mini";
      };
      embeddings.profile = "openai-small";
      extraEnvironment = latencyEnvironment;
    };

    environment.etc."sops/age/keys.txt".text =
      "AGE-SECRET-" + "KEY-17234342FN8EHCK6G4REV520TDFALHLTWDV9YHYLK72XEY3VY2XRS4JWM6A\n";

    systemd.user.services.podman-user-wait-network-online.serviceConfig.TimeoutStartSec = "5s";
  };

  testScript = ''
    import json

    user = "hindsight"

    machine.start()
    machine.wait_for_unit("multi-user.target")
    machine.wait_for_unit("default.target", user=user)
    machine.succeed(
        "systemctl --user --machine=hindsight@ show -p Result --value "
        "podman-user-wait-network-online.service | grep -Fxq timeout"
    )
    machine.succeed(
        "systemctl show -p Result --value sops-install-secrets.service | grep -Fxq success"
    )
    machine.succeed(
        "test $(stat -c '%U:%G:%a' /run/secrets/rendered/hindsight-app.env) = hindsight:hindsight:400"
    )
    machine.succeed("grep -Eq '^hindsight:[0-9]+:65536$' /etc/subuid")
    machine.succeed("grep -Eq '^hindsight:[0-9]+:65536$' /etc/subgid")
    machine.wait_for_unit("hindsight-db.service", user=user, timeout=120)
    machine.wait_for_unit("hindsight.service", user=user, timeout=120)
    machine.wait_for_open_port(8888)
    machine.wait_for_open_port(9999)


    machine.succeed("ss -ltn | grep -q '127.0.0.1:8888'")
    machine.succeed("ss -ltn | grep -q '127.0.0.1:9999'")
    machine.fail("ss -ltn | grep -Eq '0\\.0\\.0\\.0:(8888|9999)'")

    root_containers = json.loads(machine.succeed("podman ps --format json"))
    assert root_containers == [], f"Expected no root-owned containers, got: {root_containers}"

    rootless_containers = json.loads(
        machine.succeed("sudo -u hindsight -- podman ps --format json")
    )
    names = sorted(container["Names"][0] for container in rootless_containers)
    assert names == ["hindsight", "hindsight-db"], f"Unexpected rootless containers: {names}"

    environment = machine.succeed(
        "sudo -u hindsight -- podman inspect hindsight "
        "--format '{{range .Config.Env}}{{println .}}{{end}}'"
    )
    for expected in [
        "HINDSIGHT_API_LLM_PROVIDER=openai",
        "HINDSIGHT_API_LLM_MODEL=gpt-5-mini",
        "HINDSIGHT_API_EMBEDDINGS_PROVIDER=openai",
        "HINDSIGHT_API_EMBEDDINGS_OPENAI_MODEL=text-embedding-3-small",
        "HINDSIGHT_API_LLM_API_KEY=test-openai-key",
        "HINDSIGHT_API_RETAIN_LLM_API_KEY=test-openai-key",
        "HINDSIGHT_API_CONSOLIDATION_LLM_API_KEY=test-openai-key",
        "HINDSIGHT_API_REFLECT_LLM_API_KEY=test-openai-key",
        "HINDSIGHT_API_EMBEDDINGS_OPENAI_API_KEY=test-openai-key",
        "HINDSIGHT_API_VECTOR_EXTENSION=pgvector",
        "HINDSIGHT_API_TENANT_EXTENSION=hindsight_api.extensions.builtin.tenant:ApiKeyTenantExtension",
        "HINDSIGHT_API_TENANT_API_KEY=test-api-key",
        "HINDSIGHT_CP_DATAPLANE_API_KEY=test-api-key",
        "HINDSIGHT_CP_ACCESS_KEY=test-control-plane-key",
    ]:
        assert expected in environment, f"Missing Hindsight environment setting: {expected}"

    for expected in ${builtins.toJSON expectedLatencyEnvironment}:
        assert expected in environment, f"Missing Hindsight latency setting: {expected}"

    machine.succeed(
        "sudo -u hindsight -- podman exec hindsight-db "
        "grep -Fxq initialized /var/lib/postgresql/18/docker/hindsight-test"
    )

    volume = json.loads(
        machine.succeed("sudo -u hindsight -- podman volume inspect hindsight-db-data")
    )[0]
    assert volume["Mountpoint"].startswith("/var/lib/hindsight/"), volume["Mountpoint"]
  '';
}
