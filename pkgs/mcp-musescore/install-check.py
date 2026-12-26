import asyncio
import json
import os
import socket
import subprocess
import sys
import urllib.request
from pathlib import Path

out = Path(sys.argv[1])

server = subprocess.Popen(
    [out / "bin" / "mcp-musescore"],
    stdin=subprocess.PIPE,
    stdout=subprocess.PIPE,
    text=True,
)


def send(message):
    server.stdin.write(json.dumps({"jsonrpc": "2.0", **message}) + "\n")
    server.stdin.flush()


def reply():
    return json.loads(server.stdout.readline())


send(
    {
        "id": 1,
        "method": "initialize",
        "params": {
            "protocolVersion": "2025-06-18",
            "capabilities": {},
            "clientInfo": {"name": "install-check", "version": "0"},
        },
    }
)
initialized = reply()
assert initialized["id"] == 1, initialized
assert initialized["result"]["serverInfo"]["name"] == "MuseScore Assistant"
send({"method": "notifications/initialized"})
send({"id": 2, "method": "tools/list"})
tools = {tool["name"] for tool in reply()["result"]["tools"]}
expected = {
    "list_musescore_instances",
    "select_musescore_instance",
    "processSequence",
}
assert expected <= tools, expected - tools
server.stdin.close()
assert server.wait(timeout=10) == 0
print(f"stdio server lists {len(tools)} tools")

sys.path.insert(0, str(out / "lib" / "mcp-musescore"))
from src.client import multi_client  # noqa: E402

spawned = []
spawn = multi_client.subprocess.Popen


def capture(*args, **kwargs):
    process = spawn(*args, **kwargs)
    spawned.append(process)
    return process


multi_client.subprocess.Popen = capture
with socket.socket() as reservation:
    reservation.bind(("127.0.0.1", 0))
    port = reservation.getsockname()[1]
try:
    try:
        asyncio.run(multi_client.MultiMuseScoreClient(port).ensure_broker())
    finally:
        multi_client.subprocess.Popen = spawn
    with urllib.request.urlopen(f"http://127.0.0.1:{port}/health") as response:
        assert response.status == 200
        health = json.load(response)
    assert health["service"] == "musescore-mcp-broker", health
    log = Path(os.environ["XDG_STATE_HOME"]) / "mcp-musescore" / "broker.log"
    assert log.is_file(), log
    print(f"broker answers /health and logs to {log}")
    check_script = (
        out
        / "share"
        / "mcp-musescore"
        / "skills"
        / "mcp-musescore"
        / "scripts"
        / "check-mcp-musescore.sh"
    )
    probe = subprocess.run(
        [check_script],
        env={**os.environ, "MCP_MUSESCORE_PORT": str(port)},
        capture_output=True,
        text=True,
        timeout=10,
    )
    assert "MCP server import OK" in probe.stdout, probe.stdout + probe.stderr
    assert "Open a score and start its bridge" in probe.stderr, (
        probe.stdout + probe.stderr
    )
finally:
    for process in spawned:
        process.terminate()
        process.wait(timeout=5)
assert len(spawned) == 1, spawned
