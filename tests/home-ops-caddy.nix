{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  secretFile = pkgs.writeText "caddy-test-secrets.yaml" "{}\n";
  evaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      inputs.impermanence.nixosModules.impermanence
      inputs.sops-nix.nixosModules.sops
      ../modules/site/gatus.nix
      ../modules/services/ingress-home-assistant.nix
      ../modules/services/ingress-octoprint.nix
      ../modules/services/ingress-phoniebox.nix
      ../modules/services/calibre-web.nix
      ../modules/motd.nix
      ../modules/services/caddy.nix
      ../modules/services/onepassword-systemd-credentials.nix
      {
        options.repo.secrets = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
        options.modules.zfs.datasets.properties = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
      }
      {
        repo.secrets.home-ops.homeDomain = "example.test";
        modules.services.ingress-home-assistant.enable = true;
        modules.services.ingress-octoprint.enable = true;
        modules.services.ingress-phoniebox.enable = true;
        repo.secrets.global.nodes.mali.dataCIDR = "192.0.2.1";
        repo.secrets.home-ops.calibreWebPocketIdClientId = "calibre-client-id";
        modules.services.calibre-web = {
          enable = true;
          domain = "books.example.test";
          domainKobo = "kobo.example.test";
          ports.http = 8083;
          mediaNfsShare = "books";
          user = {
            name = "books";
            uid = 991;
          };
          group = {
            name = "books";
            gid = 991;
          };
        };
        nixpkgs.pkgs = pkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        sops.defaultSopsFile = secretFile;
        sops.age.keyFile = "/tmp/age-key.txt";
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        modules.services.caddy = {
          defaultRequestBodyMaxSize = "100MB";
          edge = {
            certificateDomains = [ "example.test" ];
            acmeEmail = "admin@example.test";
            directWan = {
              enable = true;
              listenAddress = "192.0.2.1";
            };
          };
          auth.issuerURL = "https://id.example.test";
          routes = {
            forgejo = {
              publicHost = "git.example.test";
              upstream = "http://127.0.0.1:3000";
              requestBodyMaxSize = "1GB";
            };
            jellyfin = {
              publicHost = "jelly.example.test";
              aliases = [ "media.example.test" ];
              upstream = "http://127.0.0.1:8096";
              requestBodyMaxSize = "10MB";
              flushInterval = "-1";
              directWan = true;
            };
            static = {
              publicHost = "static.example.test";
              root = "/srv/static";
              webSockets = false;
            };
          };
          protectedRoutes.alpha = {
            publicHost = "alpha.example.test";
            upstream = "http://127.0.0.1:8001";
            clientID = "alpha-client-id";
            requiredGroups = [ "books" ];
            bypassPathPrefixes = [ "/opds" ];
            healthCheckPath = "/ping?full=true";
            identityHeaders = {
              Remote-User = "userinfo|preferred_username";
            };
          };
        };
      }
    ];
  };
  maliEvaluated = inputs.nixpkgs.lib.nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      inputs.impermanence.nixosModules.impermanence
      inputs.sops-nix.nixosModules.sops
      ../modules/motd.nix
      ../modules/services/caddy.nix
      ../modules/services/onepassword-systemd-credentials.nix
      ../modules/site/gatus.nix
      ../hosts/mali/caddy.nix
      ../hosts/mali/atticd.nix
      ../hosts/mali/ncps.nix
      ../hosts/mali/moot-cache.nix
      {
        options.repo.secrets = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
      }
      {
        nixpkgs.pkgs = pkgs;
        system.stateVersion = "26.05";
        boot.loader.grub.devices = [ "nodev" ];
        fileSystems."/" = {
          device = "none";
          fsType = "tmpfs";
        };
        sops.defaultSopsFile = secretFile;
        sops.age.keyFile = "/tmp/age-key.txt";
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        repo.secrets.global = {
          domain.home = "example.test";
          email.acme = "admin@example.test";
        };
        _module.args.unstable = pkgs;
        _module.args.inputs = inputs;
        repo.secrets.global.localAtticSubstituter = "https://attic.example.test";
        repo.secrets.global.localAtticPublicKey = "attic-public-key";
        repo.secrets.global.nixCacheSubstituter = "https://cache.example.test";
        repo.secrets.global.nixCachePublicKey = "cache-public-key";
        repo.secrets.home-ops.ports.ncps = 3400;
      }
    ];
  };
  maliCfg = maliEvaluated.config;
  maliCaddy = maliCfg.services.caddy;
  cfg = evaluated.config;
  caddy = cfg.services.caddy;
  generatedConfig = caddy.configFile;
  calibreWebCheck = lib.findFirst (check: check.name == "Calibre Web") null cfg.site.gatus.endpoints;
  failedAssertions = map (entry: entry.message) (lib.filter (entry: !entry.assertion) cfg.assertions);
  maliFailedAssertions = map (entry: entry.message) (
    lib.filter (entry: !entry.assertion) maliCfg.assertions
  );
  caddyEnvNames = lib.unique (
    lib.concatLists (
      lib.filter lib.isList (
        builtins.split "\\{env\\.([A-Z0-9_]+)}" (caddy.globalConfig + caddy.extraConfig)
      )
    )
  );
  envSetup = cfg.systemd.services.caddy-env-setup;
  providerSocket = cfg.systemd.sockets.onepassword-credential-provider.socketConfig.ListenStream;
  providerUnit = "onepassword-credential-provider.socket";
  loadedEnvNames = map (entry: lib.removeSuffix ":${providerSocket}" entry) (
    builtins.filter (lib.hasSuffix ":${providerSocket}") (
      lib.toList (envSetup.serviceConfig.LoadCredential or [ ])
    )
  );
  caddyEnvironmentFiles = lib.toList cfg.systemd.services.caddy.serviceConfig.EnvironmentFile;
  envSetupScript = pkgs.writeShellScript "caddy-env-setup" (
    lib.replaceStrings caddyEnvironmentFiles (map (_: "$OUT_ENV") caddyEnvironmentFiles) envSetup.script
  );
in
assert
  failedAssertions == [ ]
  || throw "failed Caddy assertions: ${lib.concatStringsSep "; " failedAssertions}";
assert
  maliFailedAssertions == [ ]
  || throw "failed Mali Caddy assertions: ${lib.concatStringsSep "; " maliFailedAssertions}";
assert lib.assertMsg (
  lib.sort lib.lessThan caddyEnvNames == lib.sort lib.lessThan loadedEnvNames
) "caddy-env-setup must load exactly the variables Caddy reads from the 1Password provider socket";
assert lib.assertMsg (
  builtins.elem providerUnit envSetup.requires && builtins.elem providerUnit envSetup.after
) "caddy-env-setup must require and start after the 1Password provider socket";
assert lib.assertMsg (
  builtins.elem "caddy.service" envSetup.before && builtins.elem "caddy.service" envSetup.wantedBy
) "caddy-env-setup must run before Caddy whenever Caddy starts";
assert calibreWebCheck.url == "https://books.example.test/_health/gatus";
assert lib.hasInfix "handle /_health/gatus" caddy.extraConfig;
assert lib.hasInfix "rewrite * /ping?full=true" caddy.extraConfig;
pkgs.runCommand "home-ops-caddy-test"
  {
    nativeBuildInputs = [
      pkgs.caddy-with-security
      pkgs.curl
      pkgs.gnugrep
      pkgs.jq
      pkgs.python3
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

    # Caddy reads its environment from the file caddy-env-setup writes.
    export CREDENTIALS_DIRECTORY="$TMPDIR/creds" OUT_ENV="$TMPDIR/caddy.env"
    mkdir "$CREDENTIALS_DIRECTORY"
    for name in ${toString loadedEnvNames}; do
      printf 'value-%s' "$name" > "$CREDENTIALS_DIRECTORY/$name"
    done
    ${envSetupScript}
    for name in ${toString caddyEnvNames}; do
      grep -Fxq "$name=value-$name" "$OUT_ENV"
    done
    unset CREDENTIALS_DIRECTORY OUT_ENV

    caddy list-modules > "$TMPDIR/modules"
    grep -Fxq security "$TMPDIR/modules"
    grep -Fxq http.handlers.authenticator "$TMPDIR/modules"
    grep -Fxq http.authentication.providers.authorizer "$TMPDIR/modules"
    grep -Fxq dns.providers.desec "$TMPDIR/modules"
    refute -Fqi frankenphp "$TMPDIR/modules"
    caddy adapt --adapter caddyfile --config ${generatedConfig} > "$TMPDIR/caddy.json"
    caddy adapt --adapter caddyfile --config ${maliCaddy.configFile} > "$TMPDIR/mali-caddy.json"
    grep -Fq 'attic.mgmt.example.test' "$TMPDIR/mali-caddy.json"
    refute -Fq 'minio.data.example.test' "$TMPDIR/mali-caddy.json"
    refute -Fq 's3.data.example.test' "$TMPDIR/mali-caddy.json"
    grep -Fq 'nix-cache.int.example.test' "$TMPDIR/mali-caddy.json"
    grep -Fq 'nix-cache.moot.land' "$TMPDIR/mali-caddy.json"

    # The moot-cache node's listener passes substitution reads to ncps and
    # refuses everything else, pin and unpin included.
    mkdir -p "$TMPDIR/ncps/nar"
    touch "$TMPDIR/ncps/nix-cache-info" "$TMPDIR/ncps/a.narinfo" "$TMPDIR/ncps/nar/a.nar"
    python3 -m http.server 3400 --bind 127.0.0.1 --directory "$TMPDIR/ncps" >/dev/null 2>&1 &
    {
      printf '{\n\tadmin off\n\tauto_https off\n\tstorage file_system %s\n}\n' "$TMPDIR/caddy-data"
      sed -n '/^http:\/\/:3401 {/,/^}/p' ${maliCaddy.configFile}
    } > "$TMPDIR/moot-cache.Caddyfile"
    HOME="$TMPDIR" XDG_DATA_HOME="$TMPDIR" XDG_CONFIG_HOME="$TMPDIR" \
      caddy run --config "$TMPDIR/moot-cache.Caddyfile" --adapter caddyfile >"$TMPDIR/moot-cache.log" 2>&1 &
    status() {
      curl -s -o /dev/null -w '%{http_code}' --retry 20 --retry-connrefused --retry-delay 1 \
        -H 'Host: moot-cache.example.ts.net' "$@"
    }
    for path in /nix-cache-info /a.narinfo /nar/a.nar; do
      [ "$(status "http://127.0.0.1:3401$path")" = 200 ]
    done
    [ "$(status -I http://127.0.0.1:3401/a.narinfo)" = 200 ]
    [ "$(status -X POST http://127.0.0.1:3401/pin/a.narinfo)" = 403 ]
    [ "$(status -X DELETE http://127.0.0.1:3401/pin/a.narinfo)" = 403 ]
    [ "$(status -X PUT http://127.0.0.1:3401/upload/a.narinfo)" = 403 ]
    [ "$(status -X DELETE http://127.0.0.1:3401/a.narinfo)" = 403 ]
    [ "$(status http://127.0.0.1:3401/pins)" = 403 ]
    kill %1 %2

    # caddy starts and serves plain routes while the OIDC provider cannot be
    # resolved (the sandbox has no DNS), as on a boot before the router is up.
    for name in $(grep -oE '\{env\.[A-Z0-9_]+\}' ${generatedConfig} | sed -E 's/^\{env\.(.*)\}$/\1/' | sort -u); do
      export "$name=test-value-0123456789abcdef0123456789abcdef"
    done
    {
      printf '{\n\tadmin off\n\tauto_https off\n\tstorage file_system %s\n' "$TMPDIR/caddy-data"
      awk '/^[[:space:]]*security \{/ { depth = 1; print; next }
        depth > 0 { print; depth += gsub(/\{/, "{") - gsub(/\}/, "}") }' ${generatedConfig}
      printf '}\nhttp://:3402 {\n\trespond "ok" 200\n}\n'
    } > "$TMPDIR/no-dns.Caddyfile"
    grep -Fq 'delay_start 1' "$TMPDIR/no-dns.Caddyfile"
    HOME="$TMPDIR" XDG_DATA_HOME="$TMPDIR" XDG_CONFIG_HOME="$TMPDIR" \
      caddy run --config "$TMPDIR/no-dns.Caddyfile" --adapter caddyfile >"$TMPDIR/no-dns.log" 2>&1 &
    caddy_pid=$!
    if ! [ "$(curl -s -o /dev/null -w '%{http_code}' -m 5 --retry 30 --retry-connrefused --retry-delay 1 http://127.0.0.1:3402/)" = 200 ]; then
      cat "$TMPDIR/no-dns.log"
      exit 1
    fi
    kill "$caddy_pid"
    jq -e '[.. | objects | select(.handler? == "request_body") | .max_size] | index(100000000) != null and index(1000000000) != null and index(10000000) != null' "$TMPDIR/caddy.json"
    jq -e '[.. | objects | select(.handle? != null) | select(any(.handle[]; .handler? == "request_body" and .max_size == 100000000)) | .match[0].not[0].host] | any(.[]; index("git.example.test") != null)' "$TMPDIR/caddy.json"
    grep -Fq '"jelly.example.test"' "$TMPDIR/caddy.json"
    grep -Fq '"media.example.test"' "$TMPDIR/caddy.json"
    grep -Fq '"alpha.example.test"' "$TMPDIR/caddy.json"
    grep -Fq '"header":"Remote-User"' "$TMPDIR/caddy.json"
    grep -Fq '{env.DESEC_API_TOKEN}' ${generatedConfig}
    grep -Fq '{env.ALPHA_OIDC_CLIENT_SECRET}' ${generatedConfig}
    grep -Fq '{env.ALPHA_SIGNING_KEY}' ${generatedConfig}
    refute -Fq '18080' ${generatedConfig}
    refute -Fq '/healthz' ${generatedConfig}
    touch "$out"
  ''
