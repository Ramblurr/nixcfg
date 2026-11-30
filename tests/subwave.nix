{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  extendedPkgs = import inputs.nixpkgs {
    system = pkgs.stdenv.hostPlatform.system;
    overlays = [ (import ../lib inputs) ];
  };
  evaluate =
    {
      subwave,
      onepasswordEnable ? true,
    }:
    inputs.nixpkgs.lib.nixosSystem {
      system = pkgs.stdenv.hostPlatform.system;
      specialArgs.lib = extendedPkgs.lib;
      modules = [
        (import ../modules/quadlet-nix.nix inputs)
        inputs.impermanence.nixosModules.impermanence
        ../modules/zfs-attrs.nix
        ../modules/motd.nix
        ../modules/site/gatus.nix
        ../modules/services/caddy.nix
        ../modules/services/onepassword-systemd-credentials.nix
        ../modules/services/subwave.nix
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
          users.groups.media.gid = 2000;
          modules.zfs.datasets.enable = true;
          repo.secrets.global.nodes.mali.dataCIDR = "192.0.2.3/23";
          modules.services.onepassword-systemd-credentials = {
            enable = onepasswordEnable;
            connectHosts = [ "https://127.0.0.1:9443" ];
            bootstrapTokenFile = "/run/test-connect-token";
          };
          modules.services.caddy = {
            edge = {
              certificateDomains = [ "example.test" ];
              acmeEmail = "admin@example.test";
            };
            routes.other = {
              publicHost = "other.example.test";
              upstream = "http://127.0.0.1:3000";
            };
          };
          modules.services.subwave = {
            enable = true;
            domain = "radio.example.test";
            mediaNfsShare = "tank2/media";
          }
          // subwave;
        }
      ];
    };
  failedAssertions =
    config: map (entry: entry.message) (lib.filter (entry: !entry.assertion) config.assertions);

  cfg =
    (evaluate {
      subwave = {
        allowedRemoteIPs = [
          "10.9.4.0/23"
          "100.64.0.0/10"
        ];
        cacheNfsShare = "fast/services/subwave-cache";
        analyzer.url = "http://192.0.2.10:4084";
        extraSecrets.OPENAI_API_KEY = "op://home-ops-prod/subwave/openai-api-key";
      };
    }).config;
  minimal = evaluate { subwave = { }; };
  minimalCfg = minimal.config;
  overriding = module: (minimal.extendModules { modules = [ module ]; }).config;

  quadlet = cfg.virtualisation.quadlet;
  broadcast = quadlet.containers.subwave-broadcast;
  controller = quadlet.containers.subwave-controller;
  web = quadlet.containers.subwave-web;
  minimalBroadcast = minimalCfg.virtualisation.quadlet.containers.subwave-broadcast;
  minimalController = minimalCfg.virtualisation.quadlet.containers.subwave-controller;
  setup = cfg.systemd.services.subwave-env-setup;
  route = cfg.modules.services.caddy.routes.subwave;
  caddy = cfg.services.caddy;
  gatus = lib.findFirst (check: check.name == "SUB/WAVE") null cfg.site.gatus.endpoints;
  musicPath = "/mnt/mali/tank2/media/music";
  envFile = "/run/subwave-env/subwave.env";
  expectedSecrets = {
    ADMIN_USER = "op://home-ops-prod/subwave/admin-user";
    ADMIN_PASS = "op://home-ops-prod/subwave/admin-pass";
    NAVIDROME_USER = "op://home-ops-prod/subwave/navidrome-user";
    NAVIDROME_PASS = "op://home-ops-prod/subwave/navidrome-pass";
    ELEVENLABS_API_KEY = "op://home-ops-prod/subwave/elevenlabs-api-key";
  };
  hasLine = text: line: builtins.elem line (lib.splitString "\n" text);

  failuresFor = args: failedAssertions (evaluate args).config;
  duplicatePortFailures = failuresFor { subwave.ports.web = 10024; };
  unpinnedFailures = failuresFor {
    subwave.images.web = "ghcr.io/perminder-klair/subwave-web:1.34.0";
  };
  badSecretNameFailures = failuresFor {
    subwave.extraSecrets."LLM-KEY" = "op://home-ops-prod/subwave/llm-key";
  };
  noOnepasswordFailures = failuresFor {
    subwave = { };
    onepasswordEnable = false;
  };

  upstreams = pkgs.writeText "subwave-fake-upstreams.py" ''
    import http.server
    import sys
    import threading


    class Handler(http.server.BaseHTTPRequestHandler):
        def do_GET(self):
            body = f"{self.server.name} {self.path}\n{'x' * 2048}\n".encode()
            if self.server.name == "icecast":
                self.send_response(401)
                self.send_header("WWW-Authenticate", 'Basic realm="Icecast2 Server"')
            else:
                self.send_response(200)
            self.send_header("Content-Type", "text/plain")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        def log_message(self, *args):
            pass


    for name, port in zip(["web", "controller", "icecast"], sys.argv[1:]):
        server = http.server.ThreadingHTTPServer(("127.0.0.1", int(port)), Handler)
        server.name = name
        threading.Thread(target=server.serve_forever, daemon=True).start()
    threading.Event().wait()
  '';
  routeCaddyfile = pkgs.writeText "subwave-route.Caddyfile" ''
    {
      admin off
      auto_https off
      storage file_system {$TMPDIR}/caddy-data
    }

    http://:18080 {
      log {
        output file {$TMPDIR}/access.log
        format filter {
          wrap json
          fields {
            request>uri query {
              delete auth
            }
          }
        }
      }
      @subwave_allowed remote_ip 127.0.0.1
      handle @subwave_allowed {
        ${route.handlerConfig}
      }
      respond 403
    }

    http://:18081 {
      log {
        output file {$TMPDIR}/access.log
        format filter {
          wrap json
          fields {
            request>uri query {
              delete auth
            }
          }
        }
      }
      @subwave_denied remote_ip 198.51.100.1
      handle @subwave_denied {
        ${route.handlerConfig}
      }
      respond 403
    }
  '';
  setupScript = pkgs.writeShellScript "subwave-env-setup-under-test" (
    builtins.replaceStrings
      [
        envFile
        "chown subwave:subwave"
        "${cfg.systemd.package}/bin/systemctl"
      ]
      [
        "$TMPDIR/subwave.env"
        "true"
        "printf '%s\\n' >> $TMPDIR/systemctl.log"
      ]
      setup.script
  );
in
assert
  failedAssertions cfg == [ ]
  || throw "failed SUB/WAVE assertions: ${lib.concatStringsSep "; " (failedAssertions cfg)}";
assert failedAssertions minimalCfg == [ ];
assert builtins.elem "SUB/WAVE web, controller and icecast ports must be different."
  duplicatePortFailures;
assert builtins.elem "SUB/WAVE images must be pinned by digest." unpinnedFailures;
assert builtins.elem "SUB/WAVE secret names must be valid environment variable names."
  badSecretNameFailures;
assert builtins.elem "SUB/WAVE credentials require the 1Password systemd credential provider."
  noOnepasswordFailures;

assert cfg.users.users.subwave.uid == 3025;
assert cfg.users.users.subwave.linger;
assert cfg.users.users.subwave.autoSubUidGidRange;
assert cfg.users.users.subwave.extraGroups == [ "media" ];
assert cfg.users.users.subwave.home == "/var/lib/subwave";
assert cfg.users.groups.subwave.gid == 3025;
assert
  !(builtins.tryEval (overriding { users.users.subwave.uid = 9999; }).users.users.subwave.uid)
  .success;
assert
  !(builtins.tryEval (overriding { users.groups.subwave.gid = 9999; }).users.groups.subwave.gid)
  .success;
assert
  cfg.modules.zfs.datasets.properties."rpool/encrypted/safe/svc/subwave" == {
    mountpoint = "/var/lib/subwave";
    "com.sun:auto-snapshot" = "false";
  };
assert cfg.fileSystems."/mnt/mali/tank2/media".device == "192.0.2.3:/mnt/tank2/media";
assert cfg.fileSystems."/mnt/mali/tank2/media".fsType == "nfs";
assert
  cfg.fileSystems."/mnt/mali/fast/services/subwave-cache".device
  == "192.0.2.3:/mnt/fast/services/subwave-cache";
assert !(minimalCfg.fileSystems ? "/mnt/mali/fast/services/subwave-cache");
assert cfg.modules.zfs.datasets.services."rpool/encrypted/safe/svc/subwave" == [ "user@3025" ];
assert cfg.systemd.services."user@3025".overrideStrategy == "asDropin";
assert builtins.elem "zfs-datasets.service" cfg.systemd.services."user@3025".requires;
assert builtins.elem "/var/lib/subwave"
  cfg.systemd.services."user@3025".unitConfig.RequiresMountsFor;
assert cfg.systemd.units."user@3025.service".overrideStrategy == "asDropin";
assert builtins.elem "mnt-mali-tank2-media.mount" cfg.systemd.services."user@3025".after;
assert builtins.elem "mnt-mali-fast-services-subwave\\x2dcache.mount"
  cfg.systemd.services."user@3025".after;
assert builtins.elem "d '/var/lib/subwave/state/logs' - subwave subwave - -"
  cfg.systemd.tmpfiles.rules;

assert
  cfg.modules.services.onepassword-systemd-credentials.consumers.subwave-env-setup
  == expectedSecrets // { OPENAI_API_KEY = "op://home-ops-prod/subwave/openai-api-key"; };
assert
  minimalCfg.modules.services.onepassword-systemd-credentials.consumers.subwave-env-setup
  == expectedSecrets;
assert builtins.elem "onepassword-credential-provider.socket" setup.requires;
assert builtins.elem "user@3025.service" setup.after;
assert setup.serviceConfig.RuntimeDirectory == "subwave-env";
assert setup.serviceConfig.RuntimeDirectoryPreserve == "yes";
assert setup.serviceConfig.UMask == "0077";
assert lib.hasInfix "chown subwave:subwave ${envFile}.tmp" setup.script;
assert lib.hasInfix "--machine=subwave@.host --user restart" setup.script;
assert !(lib.hasInfix "echo" setup.script);

assert quadlet.networks.subwave.uid == 3025;
assert broadcast.uid == 3025 && controller.uid == 3025 && web.uid == 3025;
assert hasLine broadcast.text
  # renovate: docker-image
  "Image=ghcr.io/perminder-klair/subwave-broadcast:1.34.0@sha256:d55e4114b7b5a390607b8758a8478a5299563e94f128be40702d8148e6a99552";
assert hasLine controller.text
  # renovate: docker-image
  "Image=ghcr.io/perminder-klair/subwave-controller:1.34.0@sha256:2713f38da587ae744c0a7baf9c93ba7a61648899cf926c6c5d64c7d4ffcc81c0";
assert hasLine web.text
  # renovate: docker-image
  "Image=ghcr.io/perminder-klair/subwave-web:1.34.0@sha256:c4f049e01d12c263fa4121acbbb7d60fc6eb2f6216be2f16ab193bb77756368c";
assert hasLine broadcast.text "PublishPort=127.0.0.1:10025:7702";
assert hasLine controller.text "PublishPort=127.0.0.1:10024:7701";
assert hasLine web.text "PublishPort=127.0.0.1:10023:7700";
assert hasLine broadcast.text "Network=subwave.network";
assert hasLine broadcast.text "NetworkAlias=broadcast";
assert hasLine broadcast.text "GroupAdd=keep-groups";
assert hasLine controller.text "NetworkAlias=controller";
assert hasLine controller.text "GroupAdd=keep-groups";
assert hasLine broadcast.text "Notify=healthy";
assert hasLine controller.text "Notify=healthy";
assert hasLine controller.text "EnvironmentFile=${envFile}";
assert !(lib.hasInfix "EnvironmentFile" broadcast.text);
assert !(lib.hasInfix "EnvironmentFile" web.text);
assert !(lib.hasInfix envFile broadcast.text);
assert hasLine controller.text "Requires=subwave-broadcast.service";
assert hasLine web.text "Requires=subwave-controller.service";
assert hasLine controller.text "StartLimitIntervalSec=0";
assert lib.all (unit: hasLine unit.text "Restart=always") [
  broadcast
  controller
  web
];
assert hasLine broadcast.text
  "ExecStartPre=${pkgs.util-linux}/bin/mountpoint -q /mnt/mali/tank2/media";
assert hasLine controller.text
  "ExecStartPre=${pkgs.util-linux}/bin/mountpoint -q /mnt/mali/fast/services/subwave-cache";
assert hasLine controller.text "ExecStartPre=${pkgs.coreutils}/bin/test -r ${envFile}";
assert hasLine broadcast.text "Volume=${musicPath}:${musicPath}:ro";
assert hasLine controller.text "Volume=${musicPath}:${musicPath}:ro";
assert hasLine controller.text "Volume=/var/lib/subwave/state:/var/sub-wave:rw";
assert hasLine controller.text
  "Volume=/mnt/mali/fast/services/subwave-cache/analyze-tmp:/var/sub-wave/analyze-tmp:rw";
assert lib.all
  (
    unit:
    hasLine unit.text "Volume=/mnt/mali/fast/services/subwave-cache/stems:/var/sub-wave-stems:rw"
    && hasLine unit.text "Volume=/mnt/mali/fast/services/subwave-cache/transitions:/var/sub-wave/transitions:rw"
    && hasLine unit.text "Environment=SUBWAVE_STEMS_DIR=/var/sub-wave-stems"
  )
  [
    broadcast
    controller
  ];
assert lib.all (entry: builtins.elem entry controller.containerConfig.Environment) [
  "NAVIDROME_URL=http://host.containers.internal:4533"
  "MUSIC_LIBRARY_PATH=${musicPath}"
  "ANALYZE_URL=http://192.0.2.10:4084"
  "ANALYZE_CONCURRENCY=2"
  "STATE_DIR=/var/sub-wave"
];
assert lib.all (entry: builtins.elem entry web.containerConfig.Environment) [
  "SITE_URL=https://radio.example.test"
  "CONTROLLER_INTERNAL_URL=http://subwave-controller:7701"
];
assert !(lib.any (lib.hasPrefix "ANALYZE_") minimalController.containerConfig.Environment);
assert !(lib.any (lib.hasPrefix "SUBWAVE_STEMS_DIR") minimalBroadcast.containerConfig.Environment);
assert !(lib.any (lib.hasInfix "subwave-cache") minimalController.containerConfig.Volume);
assert !(lib.hasInfix "subwave-cache" minimalBroadcast.text);

assert route.publicHost == "radio.example.test";
assert lib.hasInfix "@plain_subwave_allowed remote_ip 10.9.4.0/23 100.64.0.0/10" caddy.extraConfig;
assert gatus.url == "https://radio.example.test/api/health";
assert gatus.group == cfg.site.gatus.groups.media;
pkgs.runCommand "subwave-test"
  {
    nativeBuildInputs = [
      caddy.package
      pkgs.curl
      pkgs.gnugrep
      pkgs.jq
      pkgs.python3
    ];
  }
  ''
    set -euo pipefail
    export HOME="$TMPDIR" XDG_DATA_HOME="$TMPDIR" XDG_CONFIG_HOME="$TMPDIR"

    caddy adapt --adapter caddyfile --config ${caddy.configFile} > "$TMPDIR/caddy.json"
    jq -e '[.. | objects | select(.handler? == "reverse_proxy" and .upstreams[0].dial == "127.0.0.1:10025")]
      | length == 1 and .[0].flush_interval == -1' "$TMPDIR/caddy.json"
    jq -e '([.. | objects | select(.format? == "filter") | .fields."request>uri".actions[]? | select(.type == "delete") | .parameter] | unique | sort) == ["apiKey", "auth", "p", "s", "t", "token"]' "$TMPDIR/caddy.json"

    trap 'cat "$TMPDIR/caddy.log" >&2' ERR
    python3 ${upstreams} 10023 10024 10025 &
    caddy run --config ${routeCaddyfile} --adapter caddyfile > "$TMPDIR/caddy.log" 2>&1 &

    request() {
      curl -sS -D "$TMPDIR/headers" -o "$TMPDIR/body" -w '%{http_code}' "$@"
    }
    expect() {
      [ "$(request "''${@:3}")" = "$1" ]
      [ "$(head -n 1 "$TMPDIR/body")" = "$2" ]
    }
    has_header() {
      grep -qi "^$1:" "$TMPDIR/headers"
    }
    lacks_header() {
      ! has_header "$1"
    }
    absent() {
      ! grep -qF "$1" "$2"
    }
    base=http://127.0.0.1:18080
    for _ in $(seq 100); do
      curl -fs -o /dev/null "$base/" && break
      sleep 0.2
    done

    for path in /api/listener-auth /api/listener-auth/ '/API/Listener-Auth?x=1'; do
      [ "$(request "$base$path")" = 404 ]
    done

    expect 200 "controller /health" "$base/api/health"
    expect 200 "controller /listen.pls" "$base/listen.pls"
    expect 200 "controller /listen.m3u" "$base/listen.m3u"
    expect 200 "web /admin" "$base/admin"
    grep -qi '^x-frame-options: SAMEORIGIN' "$TMPDIR/headers"
    lacks_header server

    expect 401 "icecast /stream.opus" "$base/stream.opus"
    has_header www-authenticate
    expect 401 "icecast /stream.mp3?auth=token" "$base/stream.mp3?auth=token"
    lacks_header www-authenticate
    for dest in audio video; do
      expect 401 "icecast /stream.mp3" -H "Sec-Fetch-Dest: $dest" -H 'Sec-Fetch-Site: same-origin' "$base/stream.mp3"
      lacks_header www-authenticate
    done
    expect 401 "icecast /stream.mp3" -H 'Sec-Fetch-Dest: audio' -H 'Sec-Fetch-Site: cross-site' "$base/stream.mp3"
    has_header www-authenticate
    expect 401 "icecast /stream.mp3" -H 'Sec-Fetch-Dest: document' -H 'Sec-Fetch-Site: same-origin' "$base/stream.mp3"
    has_header www-authenticate

    expect 401 "icecast /stream.flac" -H 'Accept-Encoding: gzip' "$base/stream.flac"
    lacks_header content-encoding
    request -H 'Accept-Encoding: gzip' "$base/" > /dev/null
    grep -qi '^content-encoding: gzip' "$TMPDIR/headers"

    expect 401 "icecast /stream.mp3?auth=secret-token-xyz" "$base/stream.mp3?auth=secret-token-xyz"
    expect 401 "icecast /stream.mp3?bitrate=low" "$base/stream.mp3?bitrate=low"
    [ "$(request "http://127.0.0.1:18081/stream.mp3?auth=secret-token-denied&bitrate=high")" = 403 ]
    for _ in $(seq 50); do
      grep -q 'bitrate=high' "$TMPDIR/access.log" 2>/dev/null && break
      sleep 0.1
    done
    grep -q '"uri":"/stream.mp3?bitrate=low"' "$TMPDIR/access.log"
    grep -q '"uri":"/stream.mp3?bitrate=high"' "$TMPDIR/access.log"
    grep -q '"status":403' "$TMPDIR/access.log"
    grep -q '"uri":"/api/health"' "$TMPDIR/access.log"
    absent secret-token-xyz "$TMPDIR/access.log"
    absent secret-token-denied "$TMPDIR/access.log"
    absent auth=token "$TMPDIR/access.log"

    kill %1 %2

    creds="$TMPDIR/credentials"
    mkdir "$creds"
    for name in ${
      lib.concatStringsSep " " (builtins.attrNames (expectedSecrets // { OPENAI_API_KEY = ""; }))
    }; do
      printf 'value-of-%s' "$name" > "$creds/$name"
    done
    CREDENTIALS_DIRECTORY="$creds" ${setupScript}
    [ "$(stat -c %a "$TMPDIR/subwave.env")" = 400 ]
    [ ! -e "$TMPDIR/subwave.env.tmp" ]
    grep -qx 'ADMIN_PASS=value-of-ADMIN_PASS' "$TMPDIR/subwave.env"
    grep -qx 'OPENAI_API_KEY=value-of-OPENAI_API_KEY' "$TMPDIR/subwave.env"
    [ "$(wc -l < "$TMPDIR/subwave.env")" = 6 ]
    grep -q 'subwave-controller.service' "$TMPDIR/systemctl.log"
    grep -q 'subwave-web.service' "$TMPDIR/systemctl.log"
    absent subwave-broadcast "$TMPDIR/systemctl.log"

    cp "$TMPDIR/subwave.env" "$TMPDIR/previous.env"
    printf 'first\nADMIN_USER=injected' > "$creds/ADMIN_PASS"
    if CREDENTIALS_DIRECTORY="$creds" ${setupScript} 2> "$TMPDIR/setup.err"; then
      echo "multi-line credential was accepted" >&2
      exit 1
    fi
    grep -qx 'ADMIN_PASS must be a single line' "$TMPDIR/setup.err"
    cmp "$TMPDIR/subwave.env" "$TMPDIR/previous.env"
    [ ! -e "$TMPDIR/subwave.env.tmp" ]

    printf 'trailing-newline\n' > "$creds/ADMIN_PASS"
    if CREDENTIALS_DIRECTORY="$creds" ${setupScript} 2> "$TMPDIR/setup.err"; then
      echo "trailing-newline credential was accepted" >&2
      exit 1
    fi
    grep -qx 'ADMIN_PASS must be a single line' "$TMPDIR/setup.err"
    cmp "$TMPDIR/subwave.env" "$TMPDIR/previous.env"
    [ ! -e "$TMPDIR/subwave.env.tmp" ]
    touch "$out"
  ''
