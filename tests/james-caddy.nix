{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  domains = {
    be = "binary.example.test";
    caseylink = "caseylink.example.test";
    "casey.link" = "casey.example.test";
    et = "truth.example.test";
    family = "family.example.test";
    home = "home.example.test";
    moot = "moot.example.test";
    ov = "vagrancy.example.test";
    partner = "partner.example.test";
    tailnet = "tailnet.example.test";
    work = "work.example.test";
    work2 = "legacy-work.example.test";
  };
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      ../modules/motd.nix
      ../modules/services/caddy.nix
      ../modules/services/static-sites.nix
      ../modules/services/onepassword-systemd-credentials.nix
      ../hosts/james/caddy.nix
      ../hosts/james/web.nix
      ../hosts/james/ingress-haproxy.nix
      ../hosts/james/goaccess.nix
      inputs.impermanence.nixosModules.impermanence
      inputs.sops-nix.nixosModules.sops
      (
        { lib, ... }:
        {
          options.repo.secrets = lib.mkOption { type = lib.types.attrs; };
          options.modules.zfs.datasets.properties = lib.mkOption { type = lib.types.attrs; };
        }
      )
      {
        nixpkgs.pkgs = pkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        networking.hostName = "james";
        repo.secrets = {
          global = {
            code = "https://code.example.test/personal";
            codeWork = "https://code.example.test/work";
            domain = domains;
            email.acme = "admin@example.test";
          };
          local = {
            atprotoDid = "did:plc:example";
          };
        };
        sops = {
          age.keyFile = "/tmp/age-key.txt";
          defaultSopsFile = ../hosts/james/secrets.sops.yaml;
        };
      }
    ];
  };
  cfg = evaluated.config;
  caddy = cfg.services.caddy;
  caddyConfig = caddy.configFile;
  expectedCertificateHosts = [
    "data-star.guide"
    "stardustdb.guide"
    domains.be
    "www.${domains.be}"
    domains."casey.link"
    "www.${domains."casey.link"}"
    "code.${domains."casey.link"}"
    domains.caseylink
    "www.${domains.caseylink}"
    "code.${domains.caseylink}"
    "code.${domains.work}"
    "docs.${domains.work}"
    "hooks.${domains.work}"
    domains.et
    "www.${domains.et}"
    "id.${domains.work}"
    "id.${domains.home}"
    domains.home
    "logs.${domains.work}"
    domains.ov
    "www.${domains.ov}"
    domains.work2
    "www.${domains.work2}"
    domains.work
    "www.${domains.work}"
    domains.partner
    "www.${domains.partner}"
  ];
  caddyLines = lib.splitString "\n" caddy.extraConfig;
  docsMatcherIndex = lib.lists.findFirstIndex (
    line: lib.hasInfix "@plain_work_docs host docs.${domains.work}" line
  ) (builtins.length caddyLines) caddyLines;
  docsRouteLines = lib.drop docsMatcherIndex caddyLines;
  docsLineIndex =
    predicate: lib.lists.findFirstIndex predicate (builtins.length docsRouteLines) docsRouteLines;
  docsHandleIndex = docsLineIndex (line: lib.hasInfix "handle @plain_work_docs" line);
  docsWebhookIndex = docsLineIndex (line: lib.trim line == "handle /_deploy* {");
  docsHookIndex = docsLineIndex (line: lib.hasInfix "github-docs-hook.sock" line);
  docsCatchAllIndex = docsLineIndex (line: lib.trim line == "handle {");
  docsBackendIndex = docsLineIndex (line: lib.hasInfix "docs-site.sock" line);
  docsEndIndex = docsLineIndex (line: lib.trim line == "respond 421");
  failedAssertions = map (entry: entry.message) (lib.filter (entry: !entry.assertion) cfg.assertions);
in
assert lib.assertMsg (
  failedAssertions == [ ]
) "failed NixOS assertions: ${lib.concatStringsSep "; " failedAssertions}";
assert docsMatcherIndex < builtins.length caddyLines;
assert docsHandleIndex < docsWebhookIndex;
assert docsWebhookIndex < docsHookIndex;
assert docsHookIndex < docsCatchAllIndex;
assert docsCatchAllIndex < docsBackendIndex;
assert docsBackendIndex < docsEndIndex;
assert lib.hasPrefix "/run/" caddy.environmentFile;
pkgs.runCommand "james-caddy-source-test"
  {
    passthru = {
      config = cfg;
      inherit evaluated;
    };
    nativeBuildInputs = [
      pkgs.caddy-with-security
      pkgs.jq
      pkgs.goaccess
    ];
  }
  ''
    set -euo pipefail
    refute() {
      status=0
      grep "$@" || status=$?
      if [ "$status" -ne 1 ]; then
        echo "grep $* exited $status, expected 1 (no match in a readable file)" >&2
        exit 1
      fi
    }

    export DESEC_API_TOKEN=test-desec-token
    caddy adapt --adapter caddyfile --config ${caddyConfig} > "$TMPDIR/caddy.json"

    jq -e '.admin.listen == "127.0.0.1:2019"' "$TMPDIR/caddy.json"
    jq -e '
      [.apps.http.servers[].listen[]] | sort == ["127.0.0.1:8443", "unix//run/caddy/james-ingress.sock|0660"]
    ' "$TMPDIR/caddy.json"
    jq -e '
      .apps.http.servers | all([.listener_wrappers[].wrapper] == ["proxy_protocol", "tls"])
    ' "$TMPDIR/caddy.json"
    jq -e --argjson expected '${builtins.toJSON expectedCertificateHosts}' '
      [.. | objects | .host? // empty | .[]] | unique == ($expected | sort)
    ' "$TMPDIR/caddy.json"
    jq -e '
      .apps.http.servers | all(
        .protocols == ["h1", "h2"]
        and .strict_sni_host == true
        and (.listener_wrappers | any(.wrapper == "proxy_protocol" and .fallback_policy == "REQUIRE"))
      )
    ' "$TMPDIR/caddy.json"
    jq -e '
      [.apps.tls.automation.policies[]
        | select(.subjects | index("data-star.guide") or index("stardustdb.guide"))] as $policies
      | ([$policies[].subjects[]] | sort) == ["data-star.guide", "stardustdb.guide"]
        and ($policies | all(.issuers | all(
          .module == "acme"
          and .challenges.bind_host == "127.0.0.1"
          and .challenges["tls-alpn"].alternate_port == 8443
          and .challenges.http.disabled == true
          and (.challenges.dns // null) == null
          and (.challenges["tls-alpn"].disabled // false) == false
        )))
    ' "$TMPDIR/caddy.json"
    jq -e '
      [.apps.http.servers[].routes[]
        | select(.match | any(.host | index("hooks.work.example.test")))] as $sites
      | ($sites | length) == 1
      and ($sites[0] as $site
        | [$site | .. | objects | select(.handler == "vars" and .log_skip == true)] != []
        and [$site | .. | objects | select(.handler == "vars" and .access_logger_names == ["t3_hooks"])] != []
        and [$site | .. | objects | select(.handler == "request_body" and .max_size == 1000000)] != []
        and [$site | .. | objects | select(.handler == "static_response" and .status_code == 404)] != []
        and ([$site | .. | objects | select(.match // [] | any(.path == ["/t3/quine/*"]))] as $hooks
          | ($hooks | length) == 1
          and ($hooks[0] as $hook
            | [$hook | .. | objects | .handler? // empty]
              == ["subroute", "rewrite", "subroute", "rewrite", "static_response", "reverse_proxy", "static_response"]
            and [$hook | .. | objects | .path_regexp? // empty | .pattern]
              == ["^/scheduled-task:[^/]+/[A-Za-z0-9_-]+$"]
            and [$hook | .. | objects | select(.handler == "static_response") | .status_code]
              == [405, 404]
            and [$hook | .. | objects | select(.handler == "rewrite") | .strip_path_prefix // .uri]
              == ["/t3/quine", "/api/hooks{http.request.uri.path}"]
            and [$hook | .. | objects | select(.handle? | arrays | any(.status_code == 405))]
              == [{
                handle: [{handler: "static_response", status_code: 405}],
                match: [{not: [{method: ["POST"]}]}]
              }]
            and [$hook | .. | objects | select(.handler == "reverse_proxy")
                | select(.upstreams == [{dial: "quine.tailnet.example.test:8443"}]
                  and .transport.tls == {})]
              != []))
        and ([$site | .. | objects | select(.match // [] | any(.path == ["/swamp/quine/*"]))] as $swamp
          | ($swamp | length) == 1
          and ($swamp[0] as $hook
            | [$hook | .. | objects | .handler? // empty]
              == ["subroute", "rewrite", "subroute", "rewrite", "static_response", "reverse_proxy", "static_response"]
            and [$hook | .. | objects | .path? // empty] == [["/github"], ["/swamp/quine/*"]]
            and [$hook | .. | objects | select(.handler == "static_response") | .status_code]
              == [405, 404]
            and [$hook | .. | objects | select(.handler == "rewrite") | .strip_path_prefix // .uri]
              == ["/swamp/quine", "/hooks/github"]
            and [$hook | .. | objects | select(.handle? | arrays | any(.status_code == 405))]
              == [{
                handle: [{handler: "static_response", status_code: 405}],
                match: [{not: [{method: ["POST"]}]}]
              }]
            and [$hook | .. | objects | select(.handler == "reverse_proxy")
                | select(.upstreams == [{dial: "quine.tailnet.example.test:8446"}]
                  and .transport.tls == {})]
              != [])))
    ' "$TMPDIR/caddy.json"
    jq -e '
      .logging.logs as $logs
      | [$logs[] | select(.include == ["http.log.error.t3_hooks"])] as $site
      | [$logs[] | select(.include == ["http.handlers.reverse_proxy"])] as $proxy
      | $logs.default.level == "ERROR"
      and ($logs.default.exclude | index("http.log.error.t3_hooks")) != null
      and ($logs.default.exclude | index("http.handlers.reverse_proxy")) != null
      and ($site | length) == 1
      and $site[0].level == "ERROR"
      and $site[0].encoder.fields == {
        "request>uri": {filter: "delete"},
        "request>headers": {filter: "delete"}
      }
      and ($proxy | length) == 1
      and $proxy[0].level == "ERROR"
      and $proxy[0].encoder.fields == {
        "request>uri": {filter: "regexp", regexp: "^/+api/+hooks(/.*)?$", value: "/api/hooks/REDACTED"},
        "request>headers": {filter: "delete"}
      }
    ' "$TMPDIR/caddy.json"
    grep -Fq '"token":"{env.DESEC_API_TOKEN}"' "$TMPDIR/caddy.json"
    refute -Fq 'test-desec-token' "$TMPDIR/caddy.json"

    cat > "$TMPDIR/caddy-access.json" <<'JSON'
    {"level":"info","ts":1786816800.0,"logger":"http.log.access","msg":"handled request","request":{"remote_ip":"198.51.100.25","remote_port":"4242","client_ip":"198.51.100.25","proto":"HTTP/2.0","method":"GET","host":"work.example.test","uri":"/login","headers":{"User-Agent":["representative-agent"]}},"bytes_read":0,"duration":0.001,"size":123,"status":404}
    JSON
    goaccess --no-global-config --log-format=CADDY --output="$TMPDIR/goaccess.json" \
      --json-pretty-print --no-progress "$TMPDIR/caddy-access.json"
    jq -e '.general.valid_requests == 1 and .general.failed_requests == 0' \
      "$TMPDIR/goaccess.json"

    touch "$out"
  ''
