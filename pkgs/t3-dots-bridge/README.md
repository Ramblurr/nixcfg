# t3-dots-bridge

A gateway for the Dots Android app that chats with a T3 Code thread. The app
connects to it over WebSocket with the Dots gateway protocol; the bridge
forwards what the phone sends to the thread through T3's MCP endpoint and
shows the thread's replies, questions and activity on the phone. It also serves
T3 agents a small MCP server with tools that reach the phone.

What crosses the bridge:

- Markdown messages, both ways. A message typed in T3's own UI also shows on
  the phone.
- Files and voice notes, both ways. A voice note reaches the thread as an audio
  file, without transcription.
- T3 questions to the user, as question cards, one per question.
- Stop, which interrupts the running turn.
- Thinking and idle activity.
- Reactions: the phone's are kept and shown on its other devices; the agent
  reacts with the `react` tool.

Approvals, tool badges, the browser view, sub-dots, push notifications and web
pairing are not supported. The app gets an `error` frame for those.

## Configuration

One EDN file:

```clojure
{:listen {:ip "127.0.0.1" :port 8787}          ; phone WebSocket, at /dots/ws
 :phone-token-file "/run/secrets/dots-token"  ; bearer the app presents
 :state-dir "/var/lib/t3-dots-bridge"         ; SQLite history and files
 :agent-name "T3"                             ; name the app shows
 :agent-mcp {:port 8788}                      ; loopback MCP server for agents
 :t3 {:url "http://127.0.0.1:3773"            ; T3 server
      :bin "t3"                               ; T3 CLI, used to mint tokens
      :token-ttl "24h"}
 :chats {"owner" {:thread-id "mcp:..."}}}     ; the app's main chat
```

The bridge mints its own T3 bearer with `t3 auth session issue --subject
mcp-client --scope orchestration:read --scope orchestration:operate`, again
whenever T3 refuses it, and revokes the sessions it minted when it stops. It
must run as the user that owns T3's data directory.

A session minted this way is capped at the `approval-required` runtime mode, so
T3 refuses sends to a thread that runs above it (`runtime_mode_escalation_denied`).
Run the phone's thread in `approval-required` mode. The bridge cannot answer
T3 approvals, so a turn that needs one waits until someone answers it in T3.

The state directory holds the whole phone history and the T3 read position, so
a restart neither repeats nor loses messages. Keep it.

## Run

```sh
t3-dots-bridge /path/to/config.edn
```

The config path may also come from `T3_DOTS_BRIDGE_CONFIG`. In the app, pair
with `ws://<host>:<port>/dots/ws` (or `wss://` behind a TLS proxy) and the
token from the token file.

From a checkout, without the package:

```sh
nix build .#t3-dots-bridge
./result/bin/t3-dots-bridge config.edn
```

## Agent tools

Register the agent MCP server in T3 as a Streamable HTTP server at
`http://127.0.0.1:<agent-mcp port>/mcp`, with no authentication. It listens on
loopback only and refuses browser requests. Tools:

- `send_file {path, caption?}`: send a file from the bridge's machine to the
  phone. An audio file arrives as a voice note.
- `react {emoji}`: react to the latest message the phone sent.

## Tests

`tests/t3-dots-bridge_test.clj` runs against a fake T3 and a real WebSocket
client. The package runs it in its install check. To update `deps.lock.json`,
build the package's `locker` passthru from the repository root and run it from
this directory.
