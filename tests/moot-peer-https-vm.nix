{ pkgs }:
let
  inherit (pkgs) lib;
  tailnet = "tailnet.test";
  peer = "moot-hindsight.${tailnet}";
  socket = "/run/moot-lan-swamp-peer/http.sock";
  memorySocket = "/run/household-hindsight/http.sock";
  group = "household-swamp-memory";
  stub = lib.mkOption {
    type = lib.types.attrs;
    default = { };
  };

  tsPlug = pkgs.writeShellScriptBin "ts-plug" ''
    args=()
    while [ $# -gt 0 ]; do
      case "$1" in
        -https-port) args+=(-http-port) ;;
        443:*) args+=("80:''${1#443:}") ;;
        -advertise-tags) shift ;;
        *) args+=("$1") ;;
      esac
      shift
    done
    exec ${lib.getExe pkgs.ts-plug} "''${args[@]}"
  '';
  testPkgs = pkgs.extend (_: _: { ts-plug = tsPlug; });

  certs = pkgs.runCommand "peer-https-certs" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out && cd $out
    openssl req -x509 -newkey rsa:2048 -sha256 -days 365 -nodes -keyout ca.key -out ca.pem -subj '/CN=test CA'
    for name in ${peer} other.${tailnet}; do
      openssl req -newkey rsa:2048 -nodes -keyout $name.key -out $name.csr -subj "/CN=$name"
      openssl x509 -req -in $name.csr -CA ca.pem -CAkey ca.key -CAcreateserial -days 365 \
        -extfile <(echo "subjectAltName=DNS:$name") -out $name.pem
    done
    openssl req -x509 -newkey rsa:2048 -sha256 -days 365 -nodes -keyout untrusted.key -out untrusted.pem \
      -subj '/CN=${peer}' -addext 'subjectAltName=DNS:${peer}'
    openssl req -x509 -newkey rsa:2048 -sha256 -days 365 -nodes -keyout control.key -out control.pem \
      -subj '/CN=control' -addext 'subjectAltName=DNS:control'
  '';

  recorder = pkgs.writeText "recorder.py" ''
    import json, ssl, sys, threading
    from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

    port, log, cert, key = int(sys.argv[1]), sys.argv[2], sys.argv[3], sys.argv[4]
    lock = threading.Lock()

    def record(**event):
        with lock, open(log, "a") as f:
            f.write(json.dumps({"port": port, **event}) + "\n")

    ctx = None
    if cert != "plain":
        ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        ctx.load_cert_chain(cert, key)
        def remember_sni(sock, name, _):
            sock.sni = name
        ctx.sni_callback = remember_sni

    class Server(ThreadingHTTPServer):
        def get_request(self):
            conn, addr = self.socket.accept()
            record(event="connect", src=addr[0])
            if ctx:
                try:
                    conn = ctx.wrap_socket(conn, server_side=True)
                except OSError as e:
                    record(event="handshake-failed", src=addr[0], error=str(e))
                    conn.close()
                    raise
            return conn, addr

    class Handler(BaseHTTPRequestHandler):
        def do_POST(self):
            length = int(self.headers.get("content-length", 0))
            body = self.rfile.read(length).decode() if length else ""
            record(event="request", src=self.client_address[0], sni=getattr(self.connection, "sni", None),
                   method=self.command, path=self.path, body=body,
                   headers={k.lower(): v for k, v in self.headers.items()})
            data = b'{"results":[]}'
            self.send_response(200)
            self.send_header("content-type", "application/json")
            self.send_header("content-length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        do_GET = do_POST

        def log_message(self, *args):
            pass

    Server(("0.0.0.0", port), Handler).serve_forever()
  '';

  client = pkgs.writeText "hindsight-client.mjs" ''
    import { request } from "node:http";

    const [socketPath] = Deno.args;
    const results = [];
    for (const bankId of ["mycroft-casey", "mycroft-viki"]) {
      for (const endpoint of ["memories/recall", "reflect", "memories"]) {
        const response = await new Promise((resolve, reject) => {
          request({
            socketPath,
            path: `/v1/default/banks/''${bankId}/''${endpoint}`,
            method: "POST",
            headers: { "Content-Type": "application/json" },
            agent: false,
          }, resolve).on("error", reject).end(JSON.stringify({ query: "tea" }));
        });
        let body = "";
        for await (const chunk of response) body += chunk;
        results.push({ bankId, endpoint, status: response.statusCode, body });
      }
    }
    console.log(JSON.stringify(results));
  '';
  driver = pkgs.writeShellScript "household-swamp-peer-driver" ''
    state=/var/lib/household-swamp
    export DENO_DIR=$state/deno
    id > $state/identity
    ${lib.getExe pkgs.deno} run --no-config --no-remote --no-npm --no-prompt \
      --allow-read --allow-write=${memorySocket} --allow-net ${client} ${memorySocket} \
      > $state/client.json 2> $state/client.err
    echo $? > $state/client.exit
    exec sleep infinity
  '';

  trustCerts = {
    security.pki.certificateFiles = [
      "${certs}/control.pem"
      "${certs}/ca.pem"
    ];
  };

  policy = pkgs.writeText "policy.hujson" (
    builtins.toJSON {
      tagOwners = lib.genAttrs [ "tag:moot-swamp" "tag:moot-hindsight" ] (_: [ "test@" ]);
      acls = [
        {
          action = "accept";
          src = [ "tag:moot-swamp" ];
          dst = [ "tag:moot-hindsight:443" ];
        }
      ];
    }
  );
in
testPkgs.testers.runNixOSTest {
  name = "moot-peer-https";

  nodes.control = {
    imports = [ trustCerts ];
    virtualisation.memorySize = 1024;
    networking.firewall.enable = false;
    services.headscale = {
      enable = true;
      port = 8080;
      settings = {
        server_url = "https://control";
        derp = {
          server = {
            enabled = true;
            region_id = 999;
            stun_listen_addr = "0.0.0.0:3478";
          };
          urls = [ ];
        };
        dns = {
          base_domain = tailnet;
          override_local_dns = false;
        };
        policy.path = policy;
      };
    };
    services.nginx = {
      enable = true;
      virtualHosts.control = {
        onlySSL = true;
        sslCertificate = "${certs}/control.pem";
        sslCertificateKey = "${certs}/control.key";
        locations."/" = {
          proxyPass = "http://127.0.0.1:8080";
          proxyWebsockets = true;
        };
      };
    };
    environment.systemPackages = [ pkgs.headscale ];
  };

  nodes.debord = {
    imports = [ trustCerts ];
    virtualisation.memorySize = 1024;
    networking.firewall.enable = false;
    services.tailscale.enable = true;
    environment.systemPackages = [
      pkgs.jq
      pkgs.python3
    ];
  };

  nodes.ward =
    { nodes, ... }:
    {
      imports = [
        trustCerts
        ../guests/ward/household-swamp.nix
        {
          _module.args.inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.swamp =
            pkgs.writeShellScriptBin "swamp" "exit 64";
        }
      ];
      options = {
        sops = stub;
        repo.secrets = stub;
        site.net = stub;
        modules.impermanence.enable = lib.mkEnableOption "";
        modules.microvm-guest.optionalHostSecrets = {
          enable = lib.mkEnableOption "";
          mountPoint = lib.mkOption { default = "/run/host-secrets"; };
        };
        environment.persistence = lib.mkOption {
          type = lib.types.attrsOf (lib.types.attrsOf (lib.types.listOf lib.types.anything));
          default = { };
        };
      };
      config = {
        virtualisation.memorySize = 1536;
        modules.services.household-swamp.host = "ward";
        repo.secrets.global.domain = {
          home = "example.test";
          inherit tailnet;
        };
        repo.secrets.site.site.net.prim.dhcp.reservations = [
          {
            hostname = "brother-printer";
            ip-address = "192.0.2.51";
            hw-address = "02:00:00:00:00:01";
          }
        ];
        site.net = {
          mgmt.hosts4 = {
            onepassword-connect = [ "127.0.0.1" ];
            dewey = [ "192.0.2.14" ];
          };
          prim.hosts4 = {
            dewey = [ "192.0.2.17" ];
            debord = [ "192.0.2.21" ];
          };
          svc.hosts4.dewey = [ "192.0.2.3" ];
        };
        modules.services.onepassword-systemd-credentials = {
          enable = true;
          connectHosts = [ "https://127.0.0.1:9443" ];
        };
        networking.firewall.enable = false;
        networking.defaultGateway = {
          address = "192.168.1.1";
          interface = "eth1";
        };
        networking.hosts.${nodes.debord.networking.primaryIPAddress} = [ peer ];
        environment.systemPackages = [
          pkgs.curl
          pkgs.util-linux
        ];

        users.users.ts-egress = {
          isSystemUser = true;
          group = "ts-egress";
        };
        users.groups.ts-egress = { };

        systemd.services = {
          moot-lan-swamp = {
            wantedBy = lib.mkForce [ ];
            environment.TS_CONTROL_URL = "https://control";
          };
          moot-swamp-proxy.wantedBy = lib.mkForce [ ];
          household-swamp = {
            wantedBy = lib.mkForce [ ];
            serviceConfig = {
              ExecStart = lib.mkForce driver;
              ExecStartPost = lib.mkForce [ ];
            };
          };
        };
      };
    };

  testScript =
    { nodes, ... }:
    ''
      # Test doubles: headscale for the tailnet, a kernel tailscaled with a TLS
      # recorder as the peer, and a driver sending the Hindsight client's
      # requests (the request options of post() in sc/swamp-extensions
      # extensions/behaviors/_hindsight/api.ts) in place of `swamp serve`. The
      # moot-swamp front serves plain HTTP on 80, as headscale issues no
      # certificates. ward's host DNS sends the peer's name to debord's LAN
      # address, where the recorder also listens, so a fallback would show.
      import json

      peer = "${peer}"
      socket = "${socket}"
      events_log = "/tmp/recorder.jsonl"
      recall = "/v1/default/banks/mycroft-casey/memories/recall"
      debord_lan = "${nodes.debord.networking.primaryIPAddress}"

      start_all()
      control.wait_for_unit("headscale.service")
      control.wait_for_open_port(443)
      control.succeed("headscale users create test")

      def authkey(tag):
          return json.loads(control.succeed(f"headscale preauthkeys create -u 1 --reusable --tags {tag} -o json"))["key"]

      def events(since=0):
          return [json.loads(line) for line in debord.succeed(f"cat {events_log}").splitlines()][since:]

      def serve(cert):
          key = cert.removesuffix(".pem") + ".key"
          debord.execute("systemctl stop recorder-tls; systemctl reset-failed recorder-tls")
          debord.succeed(f"systemd-run --unit=recorder-tls python3 ${recorder} 443 {events_log} ${certs}/{cert} ${certs}/{key}")
          debord.wait_for_open_port(443)

      memory_gid = ward.succeed("getent group ${group} | cut -d: -f3").strip()
      as_server = f"setpriv --reuid=household-swamp --regid=household-swamp --groups={memory_gid} --"

      def post(who, target=recall, extra=""):
          # curl sends origin form, as the Hindsight client does, unless
          # --request-target in extra says otherwise.
          return ward.succeed(
              f"{who} curl -s -o /dev/null -w '%{{http_code}}' --max-time 20 -X POST -d '{{}}' {extra} "
              f"--unix-socket {socket} 'http://localhost{target}' && echo ' exit=0' || echo \" exit=$?\""
          ).strip()

      def wait_for_status(code):
          ward.wait_until_succeeds(
              f"[ \"$({as_server} curl -s -o /dev/null -w '%{{http_code}}' -X POST -d '{{}}' "
              f"--unix-socket {socket} http://localhost{recall})\" = {code} ]",
              timeout=180,
          )

      with subtest("debord joins as the peer, with a recorder on 443 and on a LAN port"):
          debord.succeed(f"touch {events_log} && chmod 0666 {events_log}")
          serve("${peer}.pem")
          debord.succeed(f"systemd-run --unit=recorder-lan python3 ${recorder} 8081 {events_log} plain -")
          debord.wait_for_open_port(8081)
          debord.wait_for_unit("tailscaled.service")
          debord.succeed(f"tailscale up --login-server=https://control --authkey={authkey('tag:moot-hindsight')} --hostname=moot-hindsight")
          peer_ip = debord.succeed("tailscale ip -4").strip()

      with subtest("ward: the front opens the peer socket for the memory group only"):
          # The share debord fills: one file per unit and credential.
          ward.succeed(
              "install -d -m 0700 /run/host-secrets",
              f"printf %s {authkey('tag:moot-swamp')} > /run/host-secrets/moot-lan-swamp-ts-authkey",
              "printf x > /run/host-secrets/household-swamp-swamp-api-key",
              "printf x > /run/host-secrets/household-swamp-op-connect-token",
          )
          ward.succeed("systemctl start moot-lan-swamp")
          ward.wait_for_file(socket, timeout=180)
          modes = ward.succeed(f"stat -c '%U:%G %a' $(dirname {socket}) {socket}").split("\n")
          assert modes[0] == "moot-swamp:${group} 2750", modes
          assert modes[1] == "moot-swamp:${group} 770", modes
          assert ward.succeed("stat -c %a /var/lib/moot-lan-swamp").strip() == "700"
          wait_for_status(200)

      with subtest("ward: household-swamp's Hindsight client reaches the peer as the moot-swamp node"):
          before = len(events())
          release = "/var/lib/household-swamp-releases/test"
          ward.succeed(
              f"install -d -m 0750 -g household-swamp {release}/household/.swamp {release}/pulled-extensions",
              f"printf 'household test\\n' > {release}/revisions",
              f"ln -s test {release}/../current",
          )
          ward.succeed("systemctl start household-swamp")
          ward.wait_for_file("/var/lib/household-swamp/client.exit", timeout=180)
          err = ward.succeed("cat /var/lib/household-swamp/client.err")
          assert ward.succeed("cat /var/lib/household-swamp/client.exit").strip() == "0", err
          results = json.loads(ward.succeed("cat /var/lib/household-swamp/client.json"))
          assert all(r["status"] == 200 and r["body"] == '{"results":[]}' for r in results), results
          requests = [e for e in events(before) if e["event"] == "request"]
          assert [(r["method"], r["path"]) for r in requests] == [
              ("POST", f"/v1/default/banks/mycroft-{m}/{op}")
              for m in ["casey", "viki"]
              for op in ["memories/recall", "reflect", "memories"]
          ], requests
          for r in requests:
              assert r["port"] == 443 and r["sni"] == peer and r["headers"]["host"] == peer, r
              assert r["body"] == '{"query":"tea"}', r
          sources = {r["src"] for r in requests}
          assert len(sources) == 1, sources
          who = json.loads(debord.succeed(f"tailscale whois --json {sources.pop()}"))
          print("caller:", who["Node"]["Name"], who["Node"].get("Tags"))
          assert who["Node"]["Name"] == "moot-swamp.${tailnet}.", who["Node"]
          assert who["Node"]["Tags"] == ["tag:moot-swamp"], who["Node"]

      with subtest("ward: other destinations are refused and never dialed"):
          before = len(events())
          for extra in [
              f"--request-target http://{debord_lan}:8081/",
              f"--request-target https://{peer}{recall}",
              f"--request-target http://{peer_ip}:443{recall}",
              "--request-target http://127.0.0.1:22/",
              f"--request-target {peer}:443 -X CONNECT",
              f"--request-target {debord_lan}:8081 -X CONNECT",
          ]:
              out = post(as_server, extra=extra)
              assert out.startswith("400"), f"{extra}: {out}"
          assert events(before) == [], events(before)
          # A Host header naming another destination changes nothing.
          assert post(as_server, extra=f"-H 'Host: {debord_lan}:8081'").startswith("200")
          seen = events(before)
          assert all(e["port"] == 443 and e["src"] != debord_lan for e in seen), seen
          assert [e["headers"]["host"] for e in seen if e["event"] == "request"] == [peer], seen

      with subtest("ward: no other local identity can open the socket"):
          for who in [
              # the swamp admin CLI's identity: --init-groups, so no memory group
              "setpriv --reuid=household-swamp --regid=household-swamp --init-groups --",
              "setpriv --reuid=household-swamp-sync --regid=household-swamp-sync --init-groups --",
              # moot-swamp-proxy runs as a dynamic user in the moot-swamp group
              "setpriv --reuid=61999 --regid=moot-swamp --clear-groups --",
              "setpriv --reuid=ts-egress --regid=ts-egress --clear-groups --",
              "setpriv --reuid=nobody --regid=nogroup --clear-groups --",
          ]:
              out = post(who)
              assert out.startswith("000") and "exit=7" in out, f"{who}: {out}"

      with subtest("ward: a certificate that does not verify for the peer gets no request"):
          for cert in ["other.${tailnet}.pem", "untrusted.pem"]:
              serve(cert)
              before = len(events())
              assert post(as_server).startswith("502"), cert
              seen = events(before)
              print(cert, seen)
              assert [e["event"] for e in seen] == ["connect", "handshake-failed"], seen
          serve("${peer}.pem")
          assert post(as_server).startswith("200")

      with subtest("ward: after a front restart the socket comes back with the same access"):
          ward.succeed("systemctl restart moot-lan-swamp")
          ward.wait_for_file(socket)
          wait_for_status(200)
          out = post("setpriv --reuid=household-swamp-sync --regid=household-swamp-sync --init-groups --")
          assert "exit=7" in out, out

      with subtest("ward: with the peer gone from the netmap, requests fail without any dial"):
          tailnet_nodes = json.loads(control.succeed("headscale nodes list -o json"))
          print(tailnet_nodes)
          node_id = next(n["id"] for n in tailnet_nodes if n.get("given_name", n.get("givenName")) == "moot-hindsight")
          control.succeed(f"headscale nodes delete -i {node_id} --force")
          wait_for_status(502)
          before = len(events())
          for _ in range(3):
              assert post(as_server).startswith("502")
          assert events(before) == [], events(before)
          ward.succeed(f"getent hosts {peer} | grep -q {debord_lan}")
    '';
}
