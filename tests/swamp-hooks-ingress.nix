{ inputs, pkgs }:
let
  caddy = "${pkgs.caddy}/bin/caddy";
  jamesCaddy = "${pkgs.caddy-with-security}/bin/caddy";
  jamesPort = 18443;
  gatePort = 19446;
  upstreamPort = 19090;
  jamesConfig = (import ./james-caddy.nix { inherit inputs pkgs; }).config.services.caddy.configFile;
  gateConfig = import ../hosts/quine/swamp-hooks-gate.nix {
    inherit pkgs;
    listen = {
      host = "127.0.0.1";
      port = gatePort;
    };
    upstream = "127.0.0.1:${toString upstreamPort}";
  };
in
pkgs.runCommand "swamp-hooks-ingress-test"
  {
    nativeBuildInputs = [
      pkgs.curl
      pkgs.jq
      pkgs.python3
    ];
  }
  ''
    set -euo pipefail
    export HOME="$TMPDIR/home" XDG_CONFIG_HOME="$TMPDIR/home/config" XDG_DATA_HOME="$TMPDIR/home/data"
    mkdir -p "$HOME"
    export DESEC_API_TOKEN=test-desec-token
    upstream_log="$TMPDIR/upstream.jsonl"
    touch "$upstream_log"

    # James's server for hooks.<work>, on plain loopback HTTP, forwarding to the gate.
    ${jamesCaddy} adapt --adapter caddyfile --config ${jamesConfig} \
      | jq '
          .admin = {disabled: true}
          | del(.apps.tls)
          | .logging.logs |= map_values(.writer = {output: "stderr"})
          | .apps.http.servers |= with_entries(
              select([.value.routes[]?.match[]?.host[]?] | index("hooks.work.example.test"))
              | .value |= (
                  .listen = ["127.0.0.1:${toString jamesPort}"]
                  | del(.listener_wrappers, .tls_connection_policies, .strict_sni_host)
                  | .automatic_https = {disable: true}
                  | .protocols = ["h1"]))
          | walk(
              if type == "object" and .handler? == "reverse_proxy"
                and .upstreams == [{dial: "quine.tailnet.example.test:8446"}]
              then .upstreams = [{dial: "127.0.0.1:${toString gatePort}"}] | del(.transport)
              else . end)
        ' > "$TMPDIR/james.json"
    jq -e '[.. | objects | select(.dial? == "127.0.0.1:${toString gatePort}")] | length == 1' "$TMPDIR/james.json"

    pids=()
    cleanup() { kill "''${pids[@]}" 2>/dev/null || true; }
    trap cleanup EXIT
    python3 ${./hook-ingress-upstream.py} ${toString upstreamPort} "$upstream_log" &
    pids+=($!)
    ${caddy} run --adapter caddyfile --config ${gateConfig} > "$TMPDIR/gate.log" 2>&1 &
    pids+=($!)
    ${jamesCaddy} run --config "$TMPDIR/james.json" > "$TMPDIR/james.log" 2>&1 &
    pids+=($!)
    for port in ${toString upstreamPort} ${toString gatePort} ${toString jamesPort}; do
      for _ in $(seq 1 100); do
        (exec 3<>/dev/tcp/127.0.0.1/$port) 2>/dev/null && break
        for pid in "''${pids[@]}"; do
          kill -0 "$pid" 2>/dev/null || { cat "$TMPDIR"/*.log >&2; exit 1; }
        done
        sleep 0.1
      done
      (exec 3<>/dev/tcp/127.0.0.1/$port)
    done

    failures=0
    expect() {
      local want=$1 label=$2; shift 2
      local got
      got=$(curl -sS -o /dev/null -w '%{http_code}' --max-time 10 --path-as-is "$@" || true)
      if [ "$got" = "$want" ]; then
        echo "ok   $want $label"
      else
        echo "FAIL $label: got $got, want $want" >&2
        failures=$((failures + 1))
      fi
    }
    upgrade=(-H 'Connection: Upgrade' -H 'Upgrade: websocket' -H 'Sec-WebSocket-Version: 13' -H 'Sec-WebSocket-Key: AAAAAAAAAAAAAAAAAAAAAA==')
    head -c 1000000 /dev/zero > "$TMPDIR/limit"
    head -c 1000001 /dev/zero > "$TMPDIR/over"

    gate=http://127.0.0.1:${toString gatePort}
    echo "--- quine gate"
    expect 200 "POST /hooks/github" -X POST --data-binary '{"hop":"gate"}' "$gate/hooks/github"
    expect 200 "POST 1000000 bytes" -X POST --data-binary @"$TMPDIR/limit" "$gate/hooks/github"
    expect 413 "POST 1000001 bytes" -X POST --data-binary @"$TMPDIR/over" "$gate/hooks/github"
    expect 404 "GET /hooks/github" "$gate/hooks/github"
    expect 404 "PUT /hooks/github" -X PUT --data-binary '{}' "$gate/hooks/github"
    expect 404 "GET upgrade /hooks/github" "''${upgrade[@]}" "$gate/hooks/github"
    expect 404 "POST upgrade /hooks/github" -X POST "''${upgrade[@]}" --data-binary '{}' "$gate/hooks/github"
    expect 404 "POST Upgrade header alone" -X POST -H 'Upgrade: websocket' --data-binary '{}' "$gate/hooks/github"
    expect 404 "POST Connection: upgrade alone" -X POST -H 'Connection: keep-alive, Upgrade' --data-binary '{}' "$gate/hooks/github"
    expect 404 "GET upgrade /" "''${upgrade[@]}" "$gate/"
    expect 404 "GET upgrade /api/ws" "''${upgrade[@]}" "$gate/api/ws"
    expect 404 "POST /hooks/github/x" -X POST --data-binary '{}' "$gate/hooks/github/x"
    expect 404 "POST /hooks/github/" -X POST --data-binary '{}' "$gate/hooks/github/"
    expect 404 "POST /hooks/%67ithub" -X POST --data-binary '{}' "$gate/hooks/%67ithub"
    expect 404 "POST /hooks%2Fgithub" -X POST --data-binary '{}' "$gate/hooks%2Fgithub"
    expect 404 "POST /hooks/./github" -X POST --data-binary '{}' "$gate/hooks/./github"
    expect 404 "POST /hooks/x/../github" -X POST --data-binary '{}' "$gate/hooks/x/../github"
    expect 404 "POST //hooks/github" -X POST --data-binary '{}' "$gate//hooks/github"
    expect 404 "POST /HOOKS/GITHUB" -X POST --data-binary '{}' "$gate/HOOKS/GITHUB"
    expect 404 "POST /hooks/github?x=1" -X POST --data-binary '{}' "$gate/hooks/github?x=1"
    expect 404 "POST /hooks/land" -X POST --data-binary '{}' "$gate/hooks/land"
    # A chunked body has no length to refuse up front: the gate cuts it off
    # after 1 MB, so swamp serve never receives a complete request.
    curl -sS -o /dev/null --max-time 10 -X POST -H 'Transfer-Encoding: chunked' \
      --data-binary @"$TMPDIR/over" "$gate/hooks/github" || true

    james=(-H 'Host: hooks.work.example.test')
    j=http://127.0.0.1:${toString jamesPort}
    echo "--- james"
    expect 200 "POST /swamp/quine/github" "''${james[@]}" -X POST --data-binary '{"hop":"james"}' "$j/swamp/quine/github"
    expect 405 "GET /swamp/quine/github" "''${james[@]}" "$j/swamp/quine/github"
    expect 400 "GET upgrade /swamp/quine/github" "''${james[@]}" "''${upgrade[@]}" "$j/swamp/quine/github"
    expect 400 "POST upgrade /swamp/quine/github" "''${james[@]}" -X POST "''${upgrade[@]}" --data-binary '{}' "$j/swamp/quine/github"
    expect 400 "POST Connection: upgrade alone" "''${james[@]}" -X POST -H 'Connection: keep-alive, Upgrade' --data-binary '{}' "$j/swamp/quine/github"
    expect 404 "POST /swamp/quine/github/x" "''${james[@]}" -X POST --data-binary '{}' "$j/swamp/quine/github/x"
    expect 404 "POST /swamp/quine/%67ithub" "''${james[@]}" -X POST --data-binary '{}' "$j/swamp/quine/%67ithub"
    expect 404 "POST /swamp/quine/./github" "''${james[@]}" -X POST --data-binary '{}' "$j/swamp/quine/./github"
    expect 404 "POST //swamp/quine/github" "''${james[@]}" -X POST --data-binary '{}' "$j//swamp/quine/github"
    expect 404 "POST /swamp/quine/github?x=1" "''${james[@]}" -X POST --data-binary '{}' "$j/swamp/quine/github?x=1"
    expect 404 "POST /swamp/other/github" "''${james[@]}" -X POST --data-binary '{}' "$j/swamp/other/github"
    expect 404 "POST /swamp/quine/land" "''${james[@]}" -X POST --data-binary '{}' "$j/swamp/quine/land"
    expect 413 "POST 1000001 bytes" "''${james[@]}" -X POST --data-binary @"$TMPDIR/over" "$j/swamp/quine/github"

    sleep 1
    echo "--- reached the swamp serve stand-in"
    cat "$upstream_log"
    jq -se '
      ([.[] | select(.complete)] == [
        {method: "POST", target: "/hooks/github", upgrade: null, bytes: 14, complete: true},
        {method: "POST", target: "/hooks/github", upgrade: null, bytes: 1000000, complete: true},
        {method: "POST", target: "/hooks/github", upgrade: null, bytes: 15, complete: true}
      ])
      and all(.[]; .target == "/hooks/github" and .method == "POST" and .upgrade == null and .bytes <= 1000000)
    ' "$upstream_log"
    [ "$failures" -eq 0 ]
    touch "$out"
  ''
