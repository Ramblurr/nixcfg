{ pkgs }:
let

  syntheticDefinitions = [
    {
      id = "11111111-2222-4333-8444-555555555555";
      name = "google-calendar-alice";
      member = "alice";
    }
    {
      id = "22222222-3333-4444-8555-666666666666";
      name = "google-calendar-bob";
      member = "bob";
    }
  ];

  googleOrigin = "https://moot-broker.example.ts.net";
  googleSecretSentinel = "synthetic-google-client-secret-sentinel";
  discoveryTokenSentinel = "synthetic-discovery-token-sentinel";
  siblingSecretSentinel = "synthetic-sibling-secret-sentinel";
  authKeySentinel = "tskey-auth-synthetic-sentinel";

  googleClientPayload = builtins.toJSON {
    web = {
      client_id = "synthetic-client-id.apps.googleusercontent.com";
      client_secret = googleSecretSentinel;
      redirect_uris = [ "${googleOrigin}/oauth/google/callback" ];
    };
  };

  socketClient = pkgs.writers.writePython3 "unix-line-client" { } ''
    import socket
    import sys

    sock_path = sys.argv[1]
    payload = sys.argv[2]

    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    s.settimeout(5.0)
    try:
        s.connect(sock_path)
        s.sendall((payload + "\n").encode("utf-8"))
        data = b""
        while not data.endswith(b"\n"):
            chunk = s.recv(4096)
            if not chunk:
                break
            data += chunk
        sys.stdout.write(data.decode("utf-8"))
    finally:
        s.close()
  '';
in
pkgs.testers.runNixOSTest {
  name = "ts-broker-connectors";

  nodes.ward = {
    imports = [
      ../modules/motd.nix
      ../modules/services/ts-broker.nix
    ];

    virtualisation = {
      cores = 2;
      memorySize = 1536;
    };
    networking.firewall.enable = false;

    environment.systemPackages = [
      pkgs.curl
      pkgs.jq
      pkgs.python3
      pkgs.util-linux
    ];

    users.groups = {
      ts-egress = { };
      household-swamp = { };
      household-swamp-sync = { };
      wright-user = { };
    };
    users.users = {
      ts-egress = {
        isSystemUser = true;
        group = "ts-egress";
      };
      household-swamp = {
        isSystemUser = true;
        group = "household-swamp";
      };
      household-swamp-sync = {
        isSystemUser = true;
        group = "household-swamp-sync";
        extraGroups = [ "household-swamp" ];
      };
      wright-user = {
        isSystemUser = true;
        group = "wright-user";
      };
    };

    systemd.tmpfiles.rules = [
      "d /run/host-secrets 0700 root root -"
      "f+ /run/host-secrets/ts-broker-authkey 0400 root root - ${authKeySentinel}"
    ];

    modules.services.ts-broker = {
      enable = true;
      hostname = "moot-broker";
      members = {
        "alice@example" = "alice";
        "bob@example" = "bob";
      };
      admins = [ "alice" ];
    };

    specialisation.connectors.configuration = {
      modules.services.ts-broker = {
        definitions = syntheticDefinitions;
        connectors = {
          enable = true;
          google.origin = googleOrigin;
          discovery.swampUrl = "http://127.0.0.1:3414";
        };
      };
    };
  };

  testScript = ''
    import json
    import shlex
    from datetime import timedelta

    DECIDE_SOCK = "/run/ts-broker/decide.sock"
    UI_SOCK = "/run/ts-broker/ui/ui.sock"
    CONN_SOCK = "/run/ts-broker-connector/connector.sock"
    SETUP_SOCK = "/run/ts-broker-connector/setup.sock"
    AUTH_SOCK = "/run/ts-broker-authorize/authorize.sock"
    GOOGLE_READER_SOCK = "/run/ts-broker-google-client.sock"
    DISCOVERY_READER_SOCK = "/run/ts-broker-discovery-token.sock"
    OPT_DIR = "/run/optional-host-secrets"
    GOOGLE_FILE = f"{OPT_DIR}/ts-broker-google-client"
    DISCOVERY_FILE = f"{OPT_DIR}/ts-broker-discovery-token"
    SIBLING_FILE = f"{OPT_DIR}/sibling-secret"

    ALICE_DEF = {
        "id": "11111111-2222-4333-8444-555555555555",
        "name": "google-calendar-alice",
    }

    DECIDE_REQ = json.dumps({
        "op": "decide",
        "identity": "tag:t3-alice",
        "node": "t3-alice",
        "groups": ["agents"],
        "modes": ["inject"],
        "credential": "BRK_UNKNOWN0",
        "host": "api.example.test",
        "header": "Authorization",
        "mode": "inject",
    })
    CONNECTOR_STATUS_REQ = json.dumps({
        "v": 1,
        "op": "status",
        "definition": ALICE_DEF,
        "member": "alice",
    })
    CONNECTOR_ACCOUNTS_REQ = json.dumps({
        "v": 1,
        "op": "accounts",
        "definition": ALICE_DEF,
        "member": "alice",
    })
    CONNECTOR_BAD_DEF_REQ = json.dumps({
        "v": 1,
        "op": "status",
        "definition": ALICE_DEF,
        "member": "bob",
    })
    SETUP_REPORT_REQ = json.dumps({
        "v": 1,
        "op": "report",
        "definition": ALICE_DEF,
        "member": "alice",
        "accountId": "acct_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "setup": "stp_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "complete": False,
        "failure": "provider",
    })
    AUTHORIZE_REQ = json.dumps({
        "op": "connector-authorize",
        "operation": "calendar.events.list",
        "access": "read",
        "definition": ALICE_DEF,
        "member": "alice",
        "accountId": "acct_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "calendarId": "cal_aaaaaaaaaaaaaaaaaaaaaaaaaa",
        "setup": None,
    })

    def send_as(user, group, sock, payload, supp=None):
        props = [f"-p User={user}", f"-p Group={group}"]
        if supp:
            props.append(f"-p SupplementaryGroups={supp}")
        cmd = (
            f"systemd-run --wait --pipe --quiet {' '.join(props)} -- "
            f"{shlex.quote('${socketClient}')} {shlex.quote(sock)} {shlex.quote(payload)}"
        )
        return ward.execute(cmd)

    def send_json(user, group, sock, payload, supp=None):
        code, out = send_as(user, group, sock, payload, supp=supp)
        assert code == 0, (user, sock, supp, code, out)
        return json.loads(out)

    def ui_status(path, login):
        headers = f"-H {shlex.quote(f'Tailscale-User-Login: {login}')}" if login else ""
        return ward.succeed(
            f"runuser -u ts-broker -- curl -s --unix-socket {UI_SOCK} "
            f"-o /dev/null -w '%{{http_code}}' {headers} http://moot-broker.example.ts.net{path}"
        ).strip()

    def verify_ordinary_broker():
        assert send_json("ts-egress", "ts-egress", DECIDE_SOCK, DECIDE_REQ, supp="ts-broker-clients") == {
            "decision": "deny",
            "reason": "unknown",
        }
        assert send_json("ts-egress", "ts-egress", DECIDE_SOCK, AUTHORIZE_REQ, supp="ts-broker-clients") == {
            "decision": "deny",
            "reason": "malformed",
        }
        assert ui_status("/", "alice@example") == "200"
        assert ui_status("/admin", "alice@example") == "200"
        assert ui_status("/", "bob@example") == "200"
        assert ui_status("/accounts/google", "bob@example") == "200"
        assert ui_status("/admin", "bob@example") == "403"
        assert ui_status("/", "stranger@example") == "403"

    def write_optional_secrets(google=None, discovery=None):
        ward.succeed(f"install -d -m 0700 -o root -g root {OPT_DIR}")
        ward.succeed(f"printf %s {shlex.quote('${siblingSecretSentinel}')} > {SIBLING_FILE} && chmod 0400 {SIBLING_FILE}")
        if google is None:
            ward.succeed(f"rm -f {GOOGLE_FILE}")
        else:
            ward.succeed(f"printf %s {shlex.quote(google)} > {GOOGLE_FILE} && chmod 0400 {GOOGLE_FILE}")
        if discovery is None:
            ward.succeed(f"rm -f {DISCOVERY_FILE}")
        else:
            ward.succeed(f"printf %s {shlex.quote(discovery)} > {DISCOVERY_FILE} && chmod 0400 {DISCOVERY_FILE}")

    def broker_journal_since(cursor):
        return ward.succeed(f"journalctl -u ts-broker.service --after-cursor={shlex.quote(cursor)} --no-pager -o cat")

    def current_cursor():
        return ward.succeed("journalctl -u ts-broker.service -n 1 --show-cursor --no-pager | sed -n 's/^-- cursor: //p'").strip()

    start_all()
    ward.wait_for_unit("multi-user.target")
    ward.wait_for_unit("ts-broker.service")
    ward.wait_until_succeeds(f"test -S {DECIDE_SOCK} && test -S {UI_SOCK}", timeout=timedelta(seconds=60))

    baseline_gen = ward.succeed("readlink -f /run/current-system").strip()
    connectors_gen = f"{baseline_gen}/specialisation/connectors"

    with subtest("default baseline leaves connector sockets, groups, and readers absent"):
        assert ward.succeed(f"stat -c '%U:%G %a' {DECIDE_SOCK}").strip() == "ts-broker:ts-broker-clients 660"
        ward.fail("test -e /run/ts-broker-connector")
        ward.fail("test -e /run/ts-broker-authorize")
        ward.fail(f"test -e {GOOGLE_READER_SOCK}")
        ward.fail(f"test -e {DISCOVERY_READER_SOCK}")
        ward.fail("getent group ts-broker-connector")
        ward.fail("getent group ts-broker-authorize")
        verify_ordinary_broker()

    with subtest("opt-in connectors start with separate LoadCredential readers and strict per-unit groups"):
        write_optional_secrets(google=${builtins.toJSON googleClientPayload}, discovery=${builtins.toJSON discoveryTokenSentinel})
        cursor = current_cursor()
        ward.succeed(f"{shlex.quote(connectors_gen)}/bin/switch-to-configuration switch", timeout=timedelta(seconds=180))
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )

        assert ward.succeed("stat -c '%U:%G %a' /run/ts-broker").strip() == "ts-broker:ts-broker-clients 750"
        assert ward.succeed(f"stat -c '%U:%G %a' {DECIDE_SOCK}").strip() == "ts-broker:ts-broker-clients 660"
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-broker-connector").strip() == "ts-broker:ts-broker-connector 2750"
        assert ward.succeed(f"stat -c '%U:%G %a' {CONN_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {SETUP_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed("stat -c '%U:%G %a' /run/ts-broker-authorize").strip() == "ts-broker:ts-broker-authorize 2750"
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {GOOGLE_READER_SOCK}").strip() == "root:root 600"
        assert ward.succeed(f"stat -c '%U:%G %a' {DISCOVERY_READER_SOCK}").strip() == "root:root 600"

        for grp in ["ts-broker-clients", "ts-broker-connector", "ts-broker-authorize"]:
            assert ward.succeed(f"getent group {grp} | cut -d: -f4").strip() == "", grp
        broker_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        proc_groups = ward.succeed(f"awk '/^Groups:/ {{$1=\"\"; print}}' /proc/{broker_pid}/status").split()
        conn_gid = ward.succeed("getent group ts-broker-connector | cut -d: -f3").strip()
        auth_gid = ward.succeed("getent group ts-broker-authorize | cut -d: -f3").strip()
        assert conn_gid not in proc_groups, (conn_gid, proc_groups)
        assert auth_gid not in proc_groups, (auth_gid, proc_groups)

        creds = sorted(ward.succeed("ls /run/credentials/ts-broker.service").split())
        assert creds == ["discovery-token", "google-client", "ts-authkey"], creds
        log = broker_journal_since(cursor)
        for token in ["google=running", "connector=running", "setup=running", "discovery=running", "authorize=running"]:
            assert token in log, (token, log)

    with subtest("real unit permissions, SO_PEERCRED UID admission, unauthorized denials, and reader isolation"):
        assert send_json("household-swamp", "household-swamp", CONN_SOCK, CONNECTOR_STATUS_REQ, supp="ts-broker-connector") == {
            "v": 1,
            "ok": True,
            "configured": True,
            "accounts": {"connected": 0, "reconnect_required": 0, "disabled": 0},
        }
        assert send_json("household-swamp", "household-swamp", CONN_SOCK, CONNECTOR_ACCOUNTS_REQ, supp="ts-broker-connector") == {
            "v": 1,
            "ok": True,
            "accounts": [],
        }
        assert send_json("household-swamp", "household-swamp", CONN_SOCK, CONNECTOR_BAD_DEF_REQ, supp="ts-broker-connector") == {
            "v": 1,
            "ok": False,
            "error": "definition",
        }
        assert send_json("household-swamp", "household-swamp", SETUP_SOCK, SETUP_REPORT_REQ, supp="ts-broker-connector") == {
            "v": 1,
            "ok": False,
            "error": "setup",
        }

        for sock, req in [(DECIDE_SOCK, DECIDE_REQ), (AUTH_SOCK, AUTHORIZE_REQ), (UI_SOCK, "")]:
            code, out = send_as("household-swamp", "household-swamp", sock, req, supp="ts-broker-connector")
            assert code != 0, (sock, code, out)

        assert send_json("ts-egress", "ts-egress", AUTH_SOCK, AUTHORIZE_REQ, supp="ts-broker-authorize") == {
            "decision": "deny",
            "reason": "not_found",
        }
        verify_ordinary_broker()
        for sock, req in [(CONN_SOCK, CONNECTOR_STATUS_REQ), (SETUP_SOCK, SETUP_REPORT_REQ), (UI_SOCK, "")]:
            code, out = send_as("ts-egress", "ts-egress", sock, req, supp="ts-broker-clients ts-broker-authorize")
            assert code != 0, (sock, code, out)

        for user in ["household-swamp", "household-swamp-sync", "wright-user"]:
            for sock, req in [(CONN_SOCK, CONNECTOR_STATUS_REQ), (SETUP_SOCK, SETUP_REPORT_REQ), (AUTH_SOCK, AUTHORIZE_REQ), (DECIDE_SOCK, DECIDE_REQ)]:
                code, out = send_as(user, user, sock, req)
                assert code != 0, (user, sock, code, out)

        for user, supp in [
            ("household-swamp-sync", "ts-broker-connector"),
            ("ts-egress", "ts-broker-connector"),
            ("root", None),
        ]:
            assert send_json(user, user, CONN_SOCK, CONNECTOR_STATUS_REQ, supp=supp) == {
                "v": 1,
                "ok": False,
                "error": "peer",
            }
            assert send_json(user, user, SETUP_SOCK, SETUP_REPORT_REQ, supp=supp) == {
                "v": 1,
                "ok": False,
                "error": "peer",
            }

        for user, supp in [
            ("household-swamp", "ts-broker-authorize"),
            ("household-swamp-sync", "ts-broker-authorize"),
            ("root", None),
        ]:
            assert send_json(user, user, AUTH_SOCK, AUTHORIZE_REQ, supp=supp) == {
                "decision": "deny",
                "reason": "peer",
            }

        for user in ["household-swamp", "household-swamp-sync", "ts-egress", "wright-user"]:
            for sock in [GOOGLE_READER_SOCK, DISCOVERY_READER_SOCK]:
                code, _ = send_as(user, user, sock, "")
                assert code != 0, (user, sock)
        for cred_id, sock in [("google-client", GOOGLE_READER_SOCK), ("discovery-token", DISCOVERY_READER_SOCK)]:
            out = ward.succeed(
                f"systemd-run --wait --pipe --quiet -p LoadCredential={cred_id}:{sock} -- "
                f"${pkgs.bash}/bin/sh -c '${pkgs.coreutils}/bin/wc -c < \"$CREDENTIALS_DIRECTORY/{cred_id}\"'"
            ).strip()
            assert out == "0", f"unauthorized unit must receive 0 bytes from {sock}, got {out}"

    with subtest("restart and SIGKILL crash recovery retain modes, setgid groups, and UID admission"):
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )
        assert ward.succeed(f"stat -c '%U:%G %a' {CONN_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {SETUP_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        assert send_json("household-swamp", "household-swamp", CONN_SOCK, CONNECTOR_STATUS_REQ, supp="ts-broker-connector")["configured"] is True
        assert send_json("ts-egress", "ts-egress", AUTH_SOCK, AUTHORIZE_REQ, supp="ts-broker-authorize") == {
            "decision": "deny",
            "reason": "not_found",
        }
        assert send_json("household-swamp-sync", "household-swamp-sync", CONN_SOCK, CONNECTOR_STATUS_REQ, supp="ts-broker-connector") == {
            "v": 1,
            "ok": False,
            "error": "peer",
        }
        verify_ordinary_broker()

        old_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        old_conn_ino = ward.succeed(f"stat -c %i {CONN_SOCK}").strip()
        old_auth_ino = ward.succeed(f"stat -c %i {AUTH_SOCK}").strip()
        ward.succeed("systemctl kill -s SIGKILL ts-broker.service")
        ward.wait_until_succeeds(
            f"test \"$(systemctl show -P MainPID ts-broker.service)\" != \"0\" "
            f"&& test \"$(systemctl show -P MainPID ts-broker.service)\" != \"{old_pid}\" "
            f"&& test -S {CONN_SOCK} && test \"$(stat -c %i {CONN_SOCK})\" != \"{old_conn_ino}\" "
            f"&& test -S {AUTH_SOCK} && test \"$(stat -c %i {AUTH_SOCK})\" != \"{old_auth_ino}\"",
            timeout=timedelta(seconds=60),
        )
        assert ward.succeed(f"stat -c '%U:%G %a' {CONN_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {SETUP_SOCK}").strip() == "ts-broker:ts-broker-connector 660"
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        assert send_json("household-swamp", "household-swamp", CONN_SOCK, CONNECTOR_STATUS_REQ, supp="ts-broker-connector")["configured"] is True
        assert send_json("ts-egress", "ts-egress", AUTH_SOCK, AUTHORIZE_REQ, supp="ts-broker-authorize") == {
            "decision": "deny",
            "reason": "not_found",
        }
        verify_ordinary_broker()

    with subtest("missing optional google client after SIGKILL cleans stale authorize.sock and keeps ordinary broker running"):
        write_optional_secrets(google=None, discovery=${builtins.toJSON discoveryTokenSentinel})
        old_pid = ward.succeed("systemctl show -P MainPID ts-broker.service").strip()
        cursor = current_cursor()
        ward.succeed("systemctl kill -s SIGKILL ts-broker.service")
        ward.wait_until_succeeds(
            f"test \"$(systemctl show -P MainPID ts-broker.service)\" != \"0\" "
            f"&& test \"$(systemctl show -P MainPID ts-broker.service)\" != \"{old_pid}\" "
            f"&& test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK}",
            timeout=timedelta(seconds=60),
        )
        ward.fail(f"test -e {AUTH_SOCK}")
        log = broker_journal_since(cursor)
        assert "google=failed(missing_file)" in log, log
        assert "authorize=failed(google_unconfigured)" in log, log
        assert "connector=running" in log and "setup=running" in log and "discovery=running" in log, log
        assert send_json("household-swamp", "household-swamp", CONN_SOCK, CONNECTOR_STATUS_REQ, supp="ts-broker-connector") == {
            "v": 1,
            "ok": True,
            "configured": False,
            "accounts": {"connected": 0, "reconnect_required": 0, "disabled": 0},
        }
        assert send_json("household-swamp", "household-swamp", SETUP_SOCK, SETUP_REPORT_REQ, supp="ts-broker-connector") == {
            "v": 1,
            "ok": False,
            "error": "setup",
        }
        verify_ordinary_broker()

    with subtest("invalid google client and missing discovery token leave ordinary broker running"):
        write_optional_secrets(google="not-json", discovery=None)
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK}",
            timeout=timedelta(seconds=60),
        )
        ward.fail(f"test -e {AUTH_SOCK}")
        log = broker_journal_since(cursor)
        assert "google=failed(invalid_json)" in log, log
        assert "discovery=failed(missing_token_file)" in log, log
        assert "authorize=failed(google_unconfigured)" in log, log
        assert send_json("household-swamp", "household-swamp", CONN_SOCK, CONNECTOR_STATUS_REQ, supp="ts-broker-connector")["configured"] is False
        verify_ordinary_broker()

    with subtest("both optional files absent leaves ordinary broker running, and restoring both recovers"):
        write_optional_secrets(google=None, discovery=None)
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK}",
            timeout=timedelta(seconds=60),
        )
        ward.fail(f"test -e {AUTH_SOCK}")
        log = broker_journal_since(cursor)
        assert "google=failed(missing_file)" in log, log
        assert "discovery=failed(missing_token_file)" in log, log
        verify_ordinary_broker()

        write_optional_secrets(google=${builtins.toJSON googleClientPayload}, discovery=${builtins.toJSON discoveryTokenSentinel})
        cursor = current_cursor()
        ward.succeed("systemctl restart ts-broker.service")
        ward.wait_for_unit("ts-broker.service")
        ward.wait_until_succeeds(
            f"test -S {DECIDE_SOCK} && test -S {UI_SOCK} && test -S {CONN_SOCK} && test -S {SETUP_SOCK} && test -S {AUTH_SOCK}",
            timeout=timedelta(seconds=60),
        )
        assert ward.succeed(f"stat -c '%U:%G %a' {AUTH_SOCK}").strip() == "ts-broker:ts-broker-authorize 660"
        log = broker_journal_since(cursor)
        for token in ["google=running", "connector=running", "setup=running", "discovery=running", "authorize=running"]:
            assert token in log, (token, log)
        assert send_json("ts-egress", "ts-egress", AUTH_SOCK, AUTHORIZE_REQ, supp="ts-broker-authorize") == {
            "decision": "deny",
            "reason": "not_found",
        }
        verify_ordinary_broker()

    with subtest("no secret values leak to journals, database, or broker process metadata"):
        journal = ward.succeed("journalctl --no-pager -b")
        sentinels = [
            ${builtins.toJSON googleSecretSentinel},
            ${builtins.toJSON discoveryTokenSentinel},
            ${builtins.toJSON siblingSecretSentinel},
            ${builtins.toJSON authKeySentinel},
        ]
        for secret in sentinels:
            assert secret not in journal, f"secret leaked into journal: {secret}"
        for secret in [
            ${builtins.toJSON googleSecretSentinel},
            ${builtins.toJSON discoveryTokenSentinel},
            ${builtins.toJSON siblingSecretSentinel},
        ]:
            ward.fail(f"grep -rF {shlex.quote(secret)} /var/lib/ts-broker")
        cgroup = ward.succeed("systemctl show -P ControlGroup ts-broker.service").strip()
        pids = ward.succeed(f"cat /sys/fs/cgroup{cgroup}/cgroup.procs").split()
        assert len(pids) >= 2, pids
        for pid in pids:
            for secret in [
                ${builtins.toJSON googleSecretSentinel},
                ${builtins.toJSON discoveryTokenSentinel},
                ${builtins.toJSON siblingSecretSentinel},
            ]:
                ward.fail(f"grep -qaF {shlex.quote(secret)} /proc/{pid}/cmdline /proc/{pid}/environ")
  '';
}
