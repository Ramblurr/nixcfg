# t3-dots-bridge

A gateway for the Dots Android app that chats with a T3 Code thread. The app
connects to it over WebSocket with the Dots gateway protocol; the bridge
forwards what the phone sends to the thread through T3's WebSocket RPC, the
protocol T3's own apps use, and shows the thread's replies, questions and
activity on the phone as T3 streams them. It also serves
T3 agents a small MCP server with tools that reach the phone.

What crosses the bridge:

- Markdown messages, both ways. A message typed in T3's own UI also shows on
  the phone. A message from the phone unarchives an archived thread, since
  T3 never runs a message queued on an archived thread.
- Delivery receipts for what the phone sends: sent once the bridge stores it,
  delivered once T3 takes it, also while it waits in T3's queue, and read once
  the agent has it: its turn has started, or, for a message steered into the
  running turn, the agent has taken it, which can wait until a long tool call
  ends. A steer the agent drops stays delivered until T3 runs it as a turn of
  its own. A reconnecting phone gets each message's current state.
- Files and voice notes, both ways. A voice note reaches the thread as an audio
  file, without transcription.
- T3 questions to the user. A request whose every question has choices
  becomes one card per question; the phone answers by tapping a choice on
  each, or several on a multi-select question, and the bridge sends T3 the
  answers together once all are tapped. A tapped card keeps its answer, also
  after a reload. A
  request with a question that has no choices cannot be answered from the
  phone: it arrives as an agent message that asks you to answer it in T3, and
  what you type on the phone is chat. A question resolved in T3 closes its
  cards.
- Stop, which interrupts the running turn.
- Thinking and idle activity.
- Reactions: the phone's are kept and shown on its other devices; the agent
  reacts with the `react` tool. Both are kept on the message, so a phone that
  was offline gets them when it reconnects.

Approvals, tool badges, the browser view, sub-dots, push notifications and web
pairing are not supported. The app gets an `error` frame for those.

## Configuration

One EDN file:

```clojure
{:listen {:ip "127.0.0.1" :port 8787}          ; phone WebSocket, at /dots/ws
 :phone-token-file "/run/secrets/dots-token"  ; bearer the app presents
 :public-url "wss://host:port/dots/ws"        ; optional, where the phone connects, for pair
 :state-dir "/var/lib/t3-dots-bridge"         ; SQLite history and files
 :agent-name "T3"                             ; name the app shows
 :agent-mcp {:port 8788}                      ; loopback MCP server for agents
 :t3 {:url "http://127.0.0.1:3773"            ; T3 server
      :bin "t3"                               ; T3 CLI, used to mint tokens
      :token-ttl "24h"}
 :chats {"owner" {:thread-id "mcp:..."}}}     ; the app's main chat
```

Without `:phone-token-file` the token is read from
`$XDG_CONFIG_HOME/t3-dots-bridge/phone-token`, and without `:state-dir` the
state is kept in `$XDG_STATE_HOME/t3-dots-bridge` (`~/.config` and
`~/.local/state` when those are unset). A value in the config wins. Directories
the bridge creates get mode 0700.

`:listen` takes one of three forms. `{:ip "127.0.0.1" :port 8787}` listens on
TCP; `:ip` defaults to `127.0.0.1` and `:port` to 8787, so leaving out
`:listen` listens on 127.0.0.1:8787. `{:socket "/run/user/1000/dots/phone.sock"}`
listens on a Unix socket instead, for a reverse proxy on the same machine, and
may not be combined with `:ip` or `:port`:

```clojure
{:listen {:socket "/run/user/1000/dots/phone.sock"}}
```

`:listen :socket` listens on `$XDG_RUNTIME_DIR/t3-dots-bridge/phone.sock` and
creates that directory if it is missing.

Use the socket when other users share the machine. A loopback port is open to
every local user, and while the bridge is down another user can bind it and
receive the phone's bearer. The socket file is created with mode 0600 and
removed when the bridge stops, unless another socket has taken its place. A
stale socket left at the path is replaced; a socket some process still
listens on, or any other file there, stops the start. The socket's directory must be a
real directory, not a symlink, owned by the bridge's user and not writable by
group or others, or the bridge refuses to start: another user who can write
there could take the path while the bridge is down. Mode 0700 suits it; give
the proxy access through that directory, for example by running the proxy as
the same user. The bridge
binds the socket in a private directory beside the path, then renames it into
place, so the parent directory must be writable by the bridge's user. To leave
room for that directory, the socket path may be at most 90 bytes long.

The bridge mints its own T3 bearer with `t3 auth session issue --scope
orchestration:read --scope orchestration:operate`, again whenever T3 refuses
it, and revokes the sessions it minted when it stops. It must run as the user
that owns T3's data directory.

It connects to `ws://<T3 host>/ws?orchestrationProtocol=2` and follows each
chat's thread there. When the connection drops, it reconnects with backoff and
resumes after the last thread event it saw. If T3 refuses protocol 2 (HTTP
426), the T3 version no longer matches the bridge: the bridge refuses to start,
or, when T3 changed under it, tells the phone and stops talking to T3. It was
tested with T3 v0.1.15-nightly.20261206.5812.

The bridge cannot answer T3 approvals, so a turn that needs one waits until
someone answers it in T3. Run the phone's thread full-access to avoid that.

The state directory holds the whole phone history and the position in the
thread's T3 event stream, so a restart neither repeats nor loses messages. Keep
it.

## Run

```sh
t3-dots-bridge /path/to/config.edn
```

The config path may also come from `T3_DOTS_BRIDGE_CONFIG`. Without either, the
bridge reads `$XDG_CONFIG_HOME/t3-dots-bridge/config.edn`, and so does `pair`.

## Pair a phone

The app pairs with one string that holds the gateway URL and the phone token:

```text
mycroft://pair?v=1&url=<URL-encoded gateway URL>&token=<URL-encoded token>
```

1. Find the URL the phone reaches the gateway at: `wss://<host>:<port>/dots/ws`
   behind a TLS proxy, or `ws://<host>:<port>/dots/ws` without one. Behind a
   proxy on a Unix socket, use the proxy's URL; the proxy forwards `/dots/ws`
   and the `Authorization` header to the socket.
2. Print the pairing string and its QR code, on the machine that holds the
   token file, as a user who can read it:

   ```sh
   t3-dots-bridge pair /path/to/config.edn --url wss://host:port/dots/ws
   ```

   Put the URL in the config as `:public-url` to leave out `--url`; `--url`
   wins when both are set.
3. In the app, scan the QR code from the terminal, or paste the string.

The string holds the token, so treat it as a secret. The QR code is drawn black
on white with Unicode half blocks; use a terminal font with them and make the
window wide enough that no line wraps.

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

`tests/t3-dots-bridge_test.clj` runs against a fake T3 WebSocket RPC server,
a fake `t3` CLI and a real WebSocket client, over TCP and over a Unix socket. The package runs it in its install check. To update `deps.lock.json`,
build the package's `locker` passthru from the repository root and run it from
this directory.
