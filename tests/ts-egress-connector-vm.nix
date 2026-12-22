{ pkgs }:
let
  inherit (pkgs) lib;

  certs = pkgs.runCommand "ts-egress-connector-vm-certs" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir "$out" && cd "$out"
    openssl req -x509 -newkey rsa:2048 -sha256 -days 365 -nodes \
      -keyout ca.key -out ca.pem -subj '/CN=test CA' \
      -addext 'basicConstraints=critical,CA:TRUE' \
      -addext 'keyUsage=critical,keyCertSign,cRLSign'
    openssl req -newkey rsa:2048 -nodes -keyout control.key -out control.csr -subj '/CN=control'
    openssl x509 -req -in control.csr -CA ca.pem -CAkey ca.key -CAcreateserial -days 365 \
      -extfile <(echo "subjectAltName=DNS:control") \
      -out control.pem
  '';

  trustCerts.security.pki.certificateFiles = [ "${certs}/ca.pem" ];

  policy = pkgs.writeText "headscale-policy.hujson" (
    builtins.toJSON {
      tagOwners."tag:moot-egress" = [ "test@" ];
      autoApprovers.exitNode = [ "tag:moot-egress" ];
    }
  );

  tsEgressForHeadscale = pkgs.writeShellApplication {
    name = "ts-egress";
    runtimeInputs = [ pkgs.jq ];
    text = ''
      cfg=""
      args=()
      while [ "$#" -gt 0 ]; do
        case "$1" in
          -config)
            cfg="$2"
            shift 2
            ;;
          *)
            args+=("$1")
            shift
            ;;
        esac
      done
      jq 'del(.tags)' "$cfg" > /tmp/ts-egress.json
      exec ${lib.getExe pkgs.ts-egress} -config /tmp/ts-egress.json "''${args[@]}"
    '';
  };

  brokerStub = pkgs.writeText "broker-stub.py" ''
    import json, os, socket, struct, sys, threading

    SO_PEERCRED = 17  # Linux x86_64

    def serve(path, mode, log_path, reply_obj):
        if os.path.exists(path):
            os.unlink(path)
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        srv.bind(path)
        os.chmod(path, mode)
        srv.listen(16)
        while True:
            conn, _ = srv.accept()
            try:
                creds = conn.getsockopt(socket.SOL_SOCKET, SO_PEERCRED, struct.calcsize("3i"))
                pid, uid, gid = struct.unpack("3i", creds)
                data = b""
                conn.settimeout(2.0)
                while not data.endswith(b"\n") and len(data) < 8192:
                    chunk = conn.recv(4096)
                    if not chunk:
                        break
                    data += chunk
                rec = {"pid": pid, "uid": uid, "gid": gid, "raw": data.decode("utf-8", "replace").strip()}
                with open(log_path, "a") as fh:
                    fh.write(json.dumps(rec) + "\n")
                conn.sendall((json.dumps(reply_obj) + "\n").encode("utf-8"))
            finally:
                conn.close()

    threads = [
        threading.Thread(
            target=serve,
            args=(
                "/run/ts-broker/decide.sock",
                0o660,
                "/run/broker-stub/decide.jsonl",
                {"decision": "deny", "reason": "stub"},
            ),
            daemon=True,
        ),
        threading.Thread(
            target=serve,
            args=(
                "/run/ts-broker-authorize/authorize.sock",
                0o660,
                "/run/broker-stub/authorize.jsonl",
                {"decision": "deny", "reason": "not_found"},
            ),
            daemon=True,
        ),
    ]
    for t in threads:
        t.start()
    for t in threads:
        t.join()
  '';

  connectorClient = pkgs.writeText "connector-client.py" ''
    import socket, sys

    sock_path = sys.argv[1]
    req = (
        "GET /calendar/v3/calendars/cal_familyaaaaaaaaaaaaaaaaaaaa/events"
        "?singleEvents=true&orderBy=startTime HTTP/1.1\r\n"
        "Host: www.googleapis.com\r\n"
        "Connector-Operation: calendar.events.list\r\n"
        "Connector-Definition-Id: 11111111-2222-4333-8444-555555555555\r\n"
        "Connector-Definition-Name: google-calendar-casey\r\n"
        "Connector-Member: casey\r\n"
        "Connector-Account: acct_caseypersonalaaaaaaaaaaaaa\r\n"
        "\r\n"
    ).encode("ascii")

    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    s.settimeout(5.0)
    s.connect(sock_path)
    s.sendall(req)
    chunks = []
    while True:
        chunk = s.recv(4096)
        if not chunk:
            break
        chunks.append(chunk)
    s.close()
    sys.stdout.buffer.write(b"".join(chunks))
  '';

  decideProbe = pkgs.writeText "decide-probe.py" ''
    import socket, sys

    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    s.settimeout(5.0)
    s.connect(sys.argv[1])
    s.sendall(b'{"identity":"probe"}\n')
    print(s.recv(4096).decode("utf-8").strip())
    s.close()
  '';
in
pkgs.testers.runNixOSTest {
  name = "ts-egress-connector";

  nodes.control = {
    imports = [ trustCerts ];
    virtualisation = {
      cores = 1;
      memorySize = 768;
    };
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
          base_domain = "tailnet.test";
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
    environment.systemPackages = [
      pkgs.headscale
      pkgs.jq
    ];
  };

  nodes.ward =
    { nodes, ... }:
    {
      imports = [
        trustCerts
        ../modules/motd.nix
        ../modules/services/ts-egress.nix
      ];
      virtualisation = {
        diskImage = null;
        cores = 2;
        memorySize = 1536;
        emptyDiskImages = [
          {
            size = 256;
            driveConfig.deviceExtraOpts.serial = "varlib";
          }
        ];
        fileSystems."/var/lib" = {
          device = "/dev/disk/by-id/virtio-varlib";
          fsType = "ext4";
          autoFormat = true;
          neededForBoot = true;
        };
      };
      boot.loader.grub.enable = false;
      services.userborn.enable = true;
      services.resolved = {
        enable = true;
        settings.Resolve.FallbackDNS = [ ];
      };
      networking.defaultGateway = {
        address = nodes.control.networking.primaryIPAddress;
        interface = "eth1";
      };
      networking.hosts.${nodes.control.networking.primaryIPAddress} = [ "control" ];
      environment.systemPackages = [
        pkgs.jq
        pkgs.python3
        pkgs.util-linux
      ];

      users.groups = {
        ts-broker = { };
        ts-broker-clients = { };
        ts-broker-authorize = { };
        household-swamp = { };
        household-swamp-sync = { };
        wright-user = { };
      };
      users.users = {
        ts-broker = {
          isSystemUser = true;
          group = "ts-broker";
        };
        household-swamp = {
          isSystemUser = true;
          group = "household-swamp";
        };
        household-swamp-sync = {
          isSystemUser = true;
          group = "household-swamp-sync";
        };
        wright-user = {
          isSystemUser = true;
          group = "wright-user";
        };
      };

      systemd.tmpfiles.rules = [
        "d /run/ts-broker 0750 ts-broker ts-broker-clients -"
        "d /run/ts-broker-authorize 2750 ts-broker ts-broker-authorize -"
        "d /run/broker-stub 0755 ts-broker ts-broker -"
      ];

      modules.services.ts-egress = {
        enable = true;
        package = tsEgressForHeadscale;
        hostname = "ward";
        tag = "tag:moot-egress";
        dnsUpstream = "127.0.0.1:53";
        selfAddresses = [ nodes.ward.networking.primaryIPAddress ];
        ca.enable = true;
        onepassword.url = "https://127.0.0.1:9443";
        broker.socket = "/run/ts-broker/decide.sock";
      };

      systemd.services = {
        ts-egress = {
          wantedBy = lib.mkForce [ ];
          environment.TS_CONTROL_URL = "https://control";
        };
        broker-stub = {
          description = "Synthetic ts-broker decide and authorize sockets";
          wantedBy = [ "multi-user.target" ];
          serviceConfig = {
            ExecStart = "${lib.getExe pkgs.python3} ${brokerStub}";
            User = "ts-broker";
            Group = "ts-broker-clients";
            UMask = "0077";
          };
        };
      };

      specialisation.connector.configuration = {
        modules.services.ts-egress.connector.enable = true;
      };
    };

  testScript = ''
    import json
    import shlex
    from datetime import timedelta

    def headscale_ward_nodes():
        raw = control.succeed("headscale nodes list -o json")
        nodes = (json.loads(raw) if raw.strip() else None) or []
        return [n for n in nodes if n.get("given_name") == "ward" or n.get("name") == "ward"]

    def node_identity(node):
        return (
            node["id"],
            node["node_key"],
            node["machine_key"],
            sorted(node.get("ip_addresses") or []),
        )

    def wait_ward_registered():
        control.wait_until_succeeds("headscale nodes list -o json | jq -e '(. // []) | [.[] | select(.name == \"ward\" and .online == true)] | length >= 1'", timeout=timedelta(seconds=120))
        nodes = headscale_ward_nodes()
        assert len(nodes) == 1, f"expected 1 ward node, got {nodes}"
        return nodes[0]

    def write_host_secrets(authkey):
        ward.succeed(
            "install -d -m 0700 /run/host-secrets",
            f"printf %s {shlex.quote(authkey)} > /run/host-secrets/ts-authkey",
            "cp ${certs}/ca.pem /run/host-secrets/ca-cert",
            "cp ${certs}/ca.key /run/host-secrets/ca-key",
            "printf %s stub-connect-token > /run/host-secrets/op-connect-token",
            "chmod 0400 /run/host-secrets/*",
        )

    def run_client(user, group=None, supp_group=None, sock="/run/ts-egress-connector/connector.sock"):
        props = [f"-p User={user}"]
        if group:
            props.append(f"-p Group={group}")
        if supp_group:
            props.append(f"-p SupplementaryGroups={supp_group}")
        cmd = f"systemd-run --wait --pipe --quiet {' '.join(props)} -- {shlex.quote('${lib.getExe pkgs.python3}')} {shlex.quote('${connectorClient}')} {shlex.quote(sock)}"
        return ward.execute(cmd)

    def parse_http_response(raw):
        head, body = raw.split("\r\n\r\n", 1)
        status = int(head.splitlines()[0].split()[1])
        return status, json.loads(body)

    def authorize_log():
        code, out = ward.execute("cat /run/broker-stub/authorize.jsonl 2>/dev/null")
        if code != 0 or not out.strip():
            return []
        return [json.loads(line) for line in out.splitlines() if line.strip()]

    def decide_log():
        code, out = ward.execute("cat /run/broker-stub/decide.jsonl 2>/dev/null")
        if code != 0 or not out.strip():
            return []
        return [json.loads(line) for line in out.splitlines() if line.strip()]

    start_all()
    control.wait_for_unit("headscale.service")
    control.wait_for_open_port(443)
    control.succeed("headscale users create test")
    authkey = json.loads(
        control.succeed("headscale preauthkeys create -u 1 --reusable --tags tag:moot-egress -o json")
    )["key"]

    ward.wait_for_unit("multi-user.target")
    ward.wait_for_file("/run/ts-broker/decide.sock")
    ward.wait_for_file("/run/ts-broker-authorize/authorize.sock")

    baseline_gen = ward.succeed("readlink -f /run/current-system").strip()
    connector_gen = f"{baseline_gen}/specialisation/connector"

    with subtest("baseline DynamicUser: registers tailnet identity and leaves connector off"):
        ward.succeed("findmnt --kernel --types tmpfs /")
        ward.succeed("findmnt --kernel --types ext4 /var/lib")
        write_host_secrets(authkey)
        ward.fail("getent passwd ts-egress")
        ward.fail("test -e /run/ts-egress-connector")
        assert ward.succeed("systemctl show -P DynamicUser ts-egress").strip() == "yes"

        ward.succeed("systemctl start ts-egress.service")
        ward.wait_for_unit("ts-egress.service")
        baseline_node = wait_ward_registered()
        baseline_id = node_identity(baseline_node)

        dyn_pid = ward.succeed("systemctl show -P MainPID ts-egress").strip()
        dyn_uid = int(ward.succeed(f"stat -c %u /proc/{dyn_pid}").strip())
        assert 61184 <= dyn_uid <= 65519, f"expected dynamic UID, got {dyn_uid}"
        assert ward.succeed("readlink /var/lib/ts-egress").strip() == "private/ts-egress"
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/private").strip() == "root:root 700"
        ward.succeed("test -s /var/lib/private/ts-egress/tailscaled.state")
        ward.succeed(
            "install -d -m 0700 -o root -g root /var/lib/private/other-dynamic",
            "printf %s other-secret > /var/lib/private/other-dynamic/secret",
            "chmod 0600 /var/lib/private/other-dynamic/secret",
        )
        ward.fail("test -e /run/ts-egress-connector")

    with subtest("forward activation: switches to static ts-egress, preserves StateDirectory and tailnet node identity"):
        ward.succeed(f"{shlex.quote(connector_gen)}/bin/switch-to-configuration switch", timeout=timedelta(seconds=180))
        ward.wait_for_unit("ts-egress.service")
        ward.wait_for_file("/run/ts-egress-connector/connector.sock")

        assert ward.succeed("systemctl show -P DynamicUser ts-egress").strip() == "no"
        assert ward.succeed("systemctl show -P User ts-egress").strip() == "ts-egress"
        assert ward.succeed("systemctl show -P Group ts-egress").strip() == "ts-egress"

        static_uid = int(ward.succeed("id -u ts-egress").strip())
        static_gid = int(ward.succeed("id -g ts-egress").strip())
        assert static_uid < 61184, f"expected static UID, got {static_uid}"
        pid = ward.succeed("systemctl show -P MainPID ts-egress").strip()
        assert int(ward.succeed(f"stat -c %u /proc/{pid}").strip()) == static_uid
        assert int(ward.succeed(f"stat -c %g /proc/{pid}").strip()) == static_gid

        # Verify no wider group memberships in /etc/group, and exact unit supplementary groups.
        for grp in ["ts-egress-connector", "ts-broker-authorize", "ts-broker-clients"]:
            members = ward.succeed(f"getent group {grp} | cut -d: -f4").strip()
            assert members == "", f"expected empty /etc/group members for {grp}, got {members!r}"
        clients_gid = ward.succeed("getent group ts-broker-clients | cut -d: -f3").strip()
        auth_gid = ward.succeed("getent group ts-broker-authorize | cut -d: -f3").strip()
        conn_gid = ward.succeed("getent group ts-egress-connector | cut -d: -f3").strip()
        proc_groups = ward.succeed(f"awk '/^Groups:/ {{$1=\"\"; print}}' /proc/{pid}/status").split()
        assert clients_gid in proc_groups, f"missing ts-broker-clients ({clients_gid}) in {proc_groups}"
        assert auth_gid in proc_groups, f"missing ts-broker-authorize ({auth_gid}) in {proc_groups}"
        assert conn_gid not in proc_groups, f"ts-egress must not join ts-egress-connector ({conn_gid})"

        # Verify host /var/lib/private stayed 0700 root:root and sibling private state is invisible in unit namespace.
        assert ward.succeed("readlink /var/lib/ts-egress").strip() == "private/ts-egress"
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/private").strip() == "root:root 700"
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/private/ts-egress").strip() == "ts-egress:ts-egress 700"
        ward.fail(f"nsenter --target {pid} --mount test -e /var/lib/private/other-dynamic")
        ward.succeed(f"nsenter --target {pid} --mount test -f /var/lib/ts-egress/tailscaled.state")

        # Verify identical tailnet node identity (still 1 node, same keys and IP).
        ward.wait_until_succeeds("journalctl -u ts-egress --no-pager -o cat | grep -q '\"connector\":\"/run/ts-egress-connector/connector.sock\"'", timeout=timedelta(seconds=60))
        after_node = wait_ward_registered()
        assert node_identity(after_node) == baseline_id, (node_identity(after_node), baseline_id)

    with subtest("listener permissions, setgid traversal, real unit admission and denial, and ordinary broker group"):
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-egress-connector").strip() == "ts-egress:ts-egress-connector 2750"
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-egress-connector/connector.sock").strip() == "ts-egress:ts-egress-connector 660"

        # Admitted real client unit: household-swamp + ts-egress-connector reaches real ts-egress
        # which dials /run/ts-broker-authorize/authorize.sock as static ts-egress.
        before_auth = len(authorize_log())
        before_decide = len(decide_log())
        code, out = run_client("household-swamp", "household-swamp", "ts-egress-connector")
        assert code == 0, (code, out)
        status, body = parse_http_response(out)
        assert (status, body) == (403, {"error": "broker-not_found"}), (status, body)
        auth_calls = authorize_log()[before_auth:]
        assert len(auth_calls) == 1, auth_calls
        assert auth_calls[0]["uid"] == static_uid, auth_calls[0]
        assert auth_calls[0]["gid"] == static_gid, auth_calls[0]
        req_json = json.loads(auth_calls[0]["raw"])
        assert req_json["op"] == "connector-authorize" and req_json["operation"] == "calendar.events.list", req_json
        assert len(decide_log()) == before_decide, "connector call must never touch decide.sock"

        # Denied at directory traversal (2750): household-swamp without group, sync, and wright-user.
        for user in ["household-swamp", "household-swamp-sync", "wright-user"]:
            code, out = run_client(user, user)
            assert code != 0, f"{user} without ts-egress-connector must not connect: {out}"

        # Denied at SO_PEERCRED even when traversing with group or as root: 403 peer, zero authorize calls.
        before_auth = len(authorize_log())
        code, out = run_client("household-swamp-sync", "household-swamp-sync", "ts-egress-connector")
        assert code == 0, (code, out)
        assert parse_http_response(out) == (403, {"error": "peer"}), out
        code, out = run_client("root", "root")
        assert code == 0, (code, out)
        assert parse_http_response(out) == (403, {"error": "peer"}), out
        assert len(authorize_log()) == before_auth, "peer refusal must not call authorize.sock"
        audit_lines = [
            json.loads(line)
            for line in ward.succeed("journalctl -u ts-egress --no-pager -o cat").splitlines()
            if '"msg":"connector"' in line
        ]
        assert any(
            a.get("reason") == "broker-not_found" and a.get("member") == "casey" and a.get("status") == 403
            for a in audit_lines
        ), audit_lines
        assert any(
            a.get("reason") == "peer" and a.get("status") == 403 and "member" not in a
            for a in audit_lines
        ), audit_lines

        # Ordinary broker socket (/run/ts-broker/decide.sock): reachable with ts-egress's unit groups,
        # unreachable by household-swamp (even with ts-egress-connector) and other users.
        before_decide = len(decide_log())
        out = ward.succeed(
            "systemd-run --wait --pipe --quiet -p User=ts-egress -p Group=ts-egress "
            "-p SupplementaryGroups=ts-broker-clients -p ProtectSystem=strict "
            "-- ${lib.getExe pkgs.python3} ${decideProbe} /run/ts-broker/decide.sock"
        )
        assert json.loads(out) == {"decision": "deny", "reason": "stub"}, out
        decide_calls = decide_log()[before_decide:]
        assert len(decide_calls) == 1 and decide_calls[0]["uid"] == static_uid, decide_calls

        for sock in ["/run/ts-broker/decide.sock", "/run/ts-broker-authorize/authorize.sock"]:
            for user, supp in [("household-swamp", "ts-egress-connector"), ("household-swamp-sync", None), ("wright-user", None)]:
                supp_arg = f"-p SupplementaryGroups={supp}" if supp else ""
                ward.fail(
                    f"systemd-run --wait --pipe --quiet -p User={user} -p Group={user} {supp_arg} "
                    f"-- ${lib.getExe pkgs.python3} ${decideProbe} {sock}"
                )

    with subtest("restart and crash recovery keep 0660 listener, setgid group, admission and node identity"):
        ward.succeed("systemctl restart ts-egress.service")
        ward.wait_for_unit("ts-egress.service")
        ward.wait_for_file("/run/ts-egress-connector/connector.sock")
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-egress-connector/connector.sock").strip() == "ts-egress:ts-egress-connector 660"
        code, out = run_client("household-swamp", "household-swamp", "ts-egress-connector")
        assert code == 0 and parse_http_response(out) == (403, {"error": "broker-not_found"}), (code, out)
        assert node_identity(wait_ward_registered()) == baseline_id

        # Simulate unclean SIGKILL leaving a stale socket file; systemd restarts ts-egress and replaces it.
        old_pid = ward.succeed("systemctl show -P MainPID ts-egress").strip()
        stale_ino = ward.succeed("stat -c %i /run/ts-egress-connector/connector.sock").strip()
        ward.succeed("systemctl kill -s SIGKILL ts-egress.service")
        ward.wait_until_succeeds(
            f"test \"$(systemctl show -P MainPID ts-egress)\" != \"0\" "
            f"&& test \"$(systemctl show -P MainPID ts-egress)\" != \"{old_pid}\" "
            f"&& test -S /run/ts-egress-connector/connector.sock "
            f"&& test \"$(stat -c %i /run/ts-egress-connector/connector.sock)\" != \"{stale_ino}\"",
            timeout=timedelta(seconds=60),
        )
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-egress-connector/connector.sock").strip() == "ts-egress:ts-egress-connector 660"
        code, out = run_client("household-swamp", "household-swamp", "ts-egress-connector")
        assert code == 0 and parse_http_response(out) == (403, {"error": "broker-not_found"}), (code, out)
        assert node_identity(wait_ward_registered()) == baseline_id

    with subtest("live rollback to baseline DynamicUser preserves StateDirectory and tailnet node identity"):
        ward.succeed("printf %s kept-across-rollback > /var/lib/private/ts-egress/rollback-marker && chown ts-egress:ts-egress /var/lib/private/ts-egress/rollback-marker")
        ward.succeed(f"{shlex.quote(baseline_gen)}/bin/switch-to-configuration switch", timeout=timedelta(seconds=180))
        ward.wait_for_unit("ts-egress.service")
        assert ward.succeed("systemctl show -P DynamicUser ts-egress").strip() == "yes"
        assert ward.succeed("readlink /var/lib/ts-egress").strip() == "private/ts-egress"
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/private").strip() == "root:root 700"
        assert ward.succeed("cat /var/lib/private/ts-egress/rollback-marker").strip() == "kept-across-rollback"
        assert node_identity(wait_ward_registered()) == baseline_id

    with subtest("re-activation and cold-boot rollback without static passwd entry preserve node identity"):
        ward.succeed(f"{shlex.quote(connector_gen)}/bin/switch-to-configuration switch", timeout=timedelta(seconds=180))
        ward.wait_for_unit("ts-egress.service")
        ward.wait_for_file("/run/ts-egress-connector/connector.sock")
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/private/ts-egress").strip() == "ts-egress:ts-egress 700"
        assert node_identity(wait_ward_registered()) == baseline_id

        # Reboot boots back into the baseline DynamicUser generation on a fresh tmpfs root
        # (so static user ts-egress is absent from /etc/passwd) while /var/lib retains state
        # owned by the prior static UID.
        ward.shutdown()
        ward.start()
        ward.wait_for_unit("multi-user.target")
        write_host_secrets(authkey)
        ward.fail("getent passwd ts-egress")
        assert ward.succeed("readlink /var/lib/ts-egress").strip() == "private/ts-egress"
        ward.succeed("systemctl start ts-egress.service")
        ward.wait_for_unit("ts-egress.service")
        rb_pid = ward.succeed("systemctl show -P MainPID ts-egress").strip()
        rb_uid = int(ward.succeed(f"stat -c %u /proc/{rb_pid}").strip())
        assert 61184 <= rb_uid <= 65519, f"expected dynamic UID on cold rollback, got {rb_uid}"
        assert ward.succeed("cat /var/lib/private/ts-egress/rollback-marker").strip() == "kept-across-rollback"
        assert node_identity(wait_ward_registered()) == baseline_id

    with subtest("fail-closed on unexpected real /var/lib/ts-egress directory, and clean fresh static start"):
        ward.succeed(f"{shlex.quote(connector_gen)}/bin/switch-to-configuration switch", timeout=timedelta(seconds=180))
        ward.succeed("systemctl stop ts-egress.service")
        ward.succeed("rm -f /var/lib/ts-egress && install -d -m 0700 /var/lib/ts-egress && printf %s do-not-delete > /var/lib/ts-egress/sentinel")
        ward.fail("systemctl start ts-egress.service")
        assert ward.succeed("cat /var/lib/ts-egress/sentinel").strip() == "do-not-delete"

        # Clean fresh start from empty state creates the private layout safely.
        ward.succeed("rm -rf /var/lib/ts-egress /var/lib/private/ts-egress")
        ward.succeed("systemctl reset-failed ts-egress.service && systemctl start ts-egress.service")
        ward.wait_for_unit("ts-egress.service")
        ward.wait_for_file("/run/ts-egress-connector/connector.sock")
        assert ward.succeed("readlink /var/lib/ts-egress").strip() == "private/ts-egress"
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/private").strip() == "root:root 700"
        assert ward.succeed("stat -c '%U:%G %a' /var/lib/private/ts-egress").strip() == "ts-egress:ts-egress 700"
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-egress-connector/connector.sock").strip() == "ts-egress:ts-egress-connector 660"
  '';
}
