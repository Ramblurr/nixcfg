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
- Files and voice notes, both ways, up to 50 MiB from the phone. A voice note
  reaches the thread as an audio file, without transcription.
- T3 questions to the user. A request whose every question has choices
  becomes one card per question; the phone answers by tapping a choice on
  each, or several on a multi-select question, and the bridge sends T3 the
  answers together once all are tapped. A tapped card keeps its answer, also
  after a reload. A
  request with a question that has no choices cannot be answered from the
  phone: it arrives as an agent message that asks you to answer it in T3, and
  what you type on the phone is chat. A question resolved in T3 closes its
  cards.
- Stop, which interrupts the turn that runs when you tap it, and no later
  turn, also when T3 gets the stop late. With no turn running, the bridge says
  there is nothing to stop.
- A held queue. T3 holds the messages queued behind a run when the provider
  fails the run and when you stop it, until the user comes back. The bridge
  then tells the phone in a notice. A new message from the phone normally
  releases them, but they may run before it, and some holds, such as one
  after a failed worktree setup, last until they are cleared in T3.
- The agent's activity, as `activity` frames: `thinking` while a run is
  under way, `working` while it runs a tool call, `failed` once a run has
  failed, and `idle` otherwise. See [Activity](#activity).
- Answers for the app's Activity screen: the agent's activity, the main
  thread's runs with titles and summaries a model writes, each run's steps
  grouped by subagent, live while a sheet is open, the main thread's scheduled
  tasks, which the phone runs, pauses, resumes and deletes, and the thread's
  token usage by hour and source. See [Activity screen](#activity-screen) and
  [Runs](#runs).
- The main thread's approval requests, pending and past. The phone allows or
  denies commands, push hooks, MCP confirmations and file changes; the other
  requests are answered in T3. See [Approvals](#approvals).
- HTML the agent renders with the `render_html` tool, shown inline in the
  chat and updatable in place.
- Reactions: the phone's are kept and shown on its other devices; the agent
  reacts with the `react` tool. Both are kept on the message, so a phone that
  was offline gets them when it reconnects.
- Suggested replies the agent offers with the `suggest_replies` tool, carried
  on its last message of the turn. See [Suggested replies](#suggested-replies).

- Push notifications through UnifiedPush, when the app is not in the
  foreground. See [Push notifications](#push-notifications).

Tool badges, the browser view, sub-dots and web pairing are not supported. The
app gets an `error` frame for those.

## Errors

An `error` frame answers the phone frame it refuses, and names it with that
frame's ids, those the frame carried:

```json
{"type": "error", "code": "unknown_clarify", "client_id": "t-42", "clarify_id": "3f6e2b1c-8d4a-4f0e-9b7a-2c5d1e8f4a90"}
```

- `client_id`, from any frame that carried one.
- `clarify_id`, from a `clarify` frame.
- `upload_id`, from a `file` or `voice` frame.
- `endpoint`, from a `push_register` or `push_unregister` frame.
- `id`, from a `cron_action` frame.
- `run`, from a `run_get` or `run_watch` frame.
- `approval_id`, from an `approval` or `approval_get` frame.

An `approval_refused` error also carries `message`, T3's reason.

The codes:

| Code               | Answers                                                           | Ids                                              |
|--------------------|-------------------------------------------------------------------|--------------------------------------------------|
| `unknown_clarify`  | a tap on a card the bridge does not have                          | `client_id`, `clarify_id`                        |
| `upload_missing`   | a `file` or `voice` naming a missing upload                       | `client_id`, `upload_id`                         |
| `bad_file`         | a `file` without a `client_id` or a valid upload id               | `client_id`, `upload_id`                         |
| `bad_voice`        | a `voice` without a `client_id` or a valid upload id              | `client_id`, `upload_id`                         |
| `bad_message`      | a `message` without a `client_id`, or with blank or overlong text | `client_id`                                      |
| `bad_clarify`      | a `clarify` without a `client_id`                                 | `clarify_id`                                     |
| `bad_usage`        | a `usage_get` without a valid window                              | `client_id`                                      |
| `bad_runs`         | a `runs_get` whose `before` or `limit` is broken                  | `client_id`                                      |
| `bad_run`          | a `run_get` or `run_watch` without a valid `run`                  | `client_id`, `run`                               |
| `bad_cursor`       | a `runs_get`, `run_get` or `approvals_get` with a cursor the bridge did not give | `client_id`, `run`                |
| `unknown_run`      | a `run_get` naming a run the bridge does not have                 | `client_id`, `run`                               |
| `bad_cron`         | a `cron_action` without an `id` or a known `action`               | `client_id`, `id`                                |
| `unknown_cron`     | a `cron_action` naming a task the main chat does not have         | `client_id`, `id`                                |
| `cron_refused`     | a `cron_action` T3 refused or did not answer; `message` says why  | `client_id`, `id`                                |
| `bad_approval`     | an `approval` without an `approval_id`, a `choice` of `once` or `deny`, or a `scope_id`, or an `approval_get` without an `approval_id` | `client_id`, `approval_id` |
| `unknown_approval` | an `approval` or `approval_get` naming a request the bridge does not have | `client_id`, `approval_id`               |
| `approval_in_t3`   | an `approval` for a request only T3 answers                       | `client_id`, `approval_id`                       |
| `approval_closed`  | an `approval` for a request no longer pending                     | `client_id`, `approval_id`                       |
| `bad_choice`       | an `approval` with a choice T3 does not offer for the request     | `client_id`, `approval_id`                       |
| `approval_changed` | an `approval` whose `scope_id` is not the request's scope now     | `client_id`, `approval_id`                       |
| `approval_refused` | an `approval` T3 refused or did not take                          | `client_id`, `approval_id`                       |
| `unknown_chat`     | a frame naming a chat the bridge does not serve                   | `client_id`; `upload_id` for a `file` or `voice` |
| `bad_batch_item`   | a batch item of a type a batch may not carry                      | the item's ids                                   |
| `invalid_push`     | a push frame with a bad endpoint or keys                          | `client_id`, `endpoint`                          |
| `push_disabled`    | a push frame while push is off                                    | `client_id`, `endpoint`                          |
| `unknown_type`     | a frame type the bridge does not serve                            | `client_id`                                      |
| `bad_batch`        | a `batch` without an `items` list                                 | `client_id`                                      |
| `bad_json`         | text that is not a JSON object                                    | none                                             |

An error answering a batch item names that item, not the batch.

## Configuration

One EDN file:

```clojure
{:listen {:ip "127.0.0.1" :port 8787}          ; phone WebSocket and uploads
 :phone-token-file "/run/secrets/dots-token"  ; bearer the app presents
 :public-url "wss://host:port/dots/ws"        ; optional, where the phone connects, for pair
 :state-dir "/var/lib/t3-dots-bridge"         ; SQLite history and files
 :agent-name "T3"                             ; name the app shows
 :agent-mcp {:port 8788}                      ; loopback MCP server for agents
 :t3 {:url "http://127.0.0.1:3773"            ; T3 server
      :bin "t3"                               ; T3 CLI, used to mint tokens
      :token-ttl "24h"
      :read-timeout-seconds 20}               ; how long a run's sheet waits for a subagent
 :chats {"owner" {:thread-id "mcp:..."}}      ; the app's main chat
 :titles {:command "pi"                       ; the pi CLI that titles runs
          :provider "cliproxy" :model "claude-haiku-5-5"
          :timeout-seconds 60}
 :push {:subject "mailto:push@example.org"}}  ; optional, turns on Web Push
```

`:titles` may be left out, or name only the keys that differ from the values
above, its defaults. See [Titles](#titles).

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

The state directory holds the whole phone history and the position in the
thread's T3 event stream, so a restart neither repeats nor loses messages. Keep
it.

## Run

```sh
t3-dots-bridge /path/to/config.edn
```

The config path may also come from `T3_DOTS_BRIDGE_CONFIG`. Without either, the
bridge reads `$XDG_CONFIG_HOME/t3-dots-bridge/config.edn`, and so does `pair`.

`t3-dots-bridge mcp --port <agent-mcp port>` serves the agent tools over
stdio instead; see [Agent tools](#agent-tools).

## Pair a phone

The app pairs with one string that holds the gateway URL and the phone token:

```text
mycroft://pair?v=1&url=<URL-encoded gateway URL>&token=<URL-encoded token>
```

1. Find the URL the phone reaches the gateway at: `wss://<host>:<port>/dots/ws`
   behind a TLS proxy, or `ws://<host>:<port>/dots/ws` without one. Behind a
   proxy on a Unix socket, use the proxy's URL; the proxy forwards `/dots/ws`,
   `/dots/uploads/` and the `Authorization` header to the socket, and lets
   request bodies of 50 MiB through.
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

## Activity

The bridge sends the main chat's state whenever it changes, and in `welcome`
as `activities`, a map from chat to state:

```json
{"type": "activity", "chat": "owner", "state": "working", "label": "Ran nix build .#dewey", "needs": null}
```

`label` is the title of the tool call that started last while the state is
`working`, at most 120 characters, else `null`. `needs` says what the agent waits for from the user:
`approval` while an approval request, or a secret, link, handoff or feedback
request, waits in T3, `answer` while a question waits, else `null`. The app's
header reads its status line from these fields.

| State      | When                                                                                     |
|------------|------------------------------------------------------------------------------------------|
| `thinking` | A run is under way and no tool call of it is in progress.                                |
| `working`  | A tool call of a running run is in progress: a shell command, a file change, a file or web search, or an MCP or dynamic tool. |
| `failed`   | The run that ran last failed, until the next run starts.                                 |
| `idle`     | No run is under way and the last one did not fail, or a question waits for the user.     |

A run goes `thinking`, then `working` for each tool call and back to
`thinking` while the agent writes its reply, and ends `idle` or `failed`. A
run you stop ends `idle`: T3 marks it interrupted, not failed. `failed` holds
across reconnects and restarts until the next run starts.

The states follow T3's own reading of a thread: a tool call is a
`command_execution`, `file_change`, `file_search`, `web_search` or
`dynamic_tool` turn item whose status is `pending`, `running` or `waiting`,
and the last run is the one T3's client shows the outcome of.

## Activity screen

The app's Activity screen asks for the agent's state, its scheduled tasks and
its usage here, and for its runs as [Runs](#runs) describes.

`{"type": "activity_get"}` gets the main chat's snapshot:

```json
{"type": "activity_snapshot", "crons": [<cron>, ...], "turn": "<event id>", "state": "thinking", "label": null, "needs": null, "browser": null}
```

`state`, `label` and `needs` are the main chat's [activity](#activity). While it is `thinking` or
`working`, `turn` is the id of the phone event of the user message the running
run answers; otherwise, or when the run answers no message the bridge has,
`turn` is `null`. `browser` is always `null`.

### Scheduled tasks

`crons` holds the T3 scheduled tasks that run in the main chat's thread, the
tasks an agent there schedules with T3's `schedule_task`. A task that starts a
thread of its own, or runs in another thread, is not the chat's. The bridge
follows T3's list of tasks and pushes a new `activity_snapshot` to every app
whenever one of the chat's tasks changes, such as when it runs or is edited in
T3.

A cron:

```json
{"id": "<task id>", "title": "Morning digest", "prompt": "Summarize the overnight alerts",
 "kind": "fixed_time", "schedule": "weekdays at 06:00", "state": "active", "enabled": true,
 "next_run_at": 1765774800000, "last_run_at": 1765688400000, "last_status": "succeeded", "last_error": null,
 "run_count": 12, "runs_as": {"model": "claude-opus-5-5", "runtime_mode": "full-access", "thread_mode": "continue"}}
```

- `kind` is `interval`, `fixed_time`, `once` or `webhook`.
- `schedule` says when the task runs: `every 30 minutes`, `every hour`,
  `every day at 06:00`, `weekdays at 06:00`, `weekends at 09:00`,
  `Mon, Thu at 18:30`, `once` or `on each webhook request`. A time of day is
  in the time zone of the machine T3 runs on.
- `state` is `active`, `paused` (disabled) or `completed` (a one-time task
  that has run).
- `next_run_at` and `last_run_at` are ms since the epoch, or `null`.
- `last_status` is `never`, `running`, `succeeded` or `failed`, and
  `last_error` is T3's message for the last failure, or `null`.
- `prompt` is at most 2,000 characters.
- `runs_as` is how T3 runs the task: the model and runtime mode the chat's
  thread has now, since T3 runs a task in the thread with those and not with
  the ones the task was created with, and its thread mode, `continue` (the conversation goes on)
  or `fresh_session` (a new provider session in the same thread). The model and
  runtime mode are `null` until the bridge has the thread from T3, and a change
  to them in T3 pushes a new `activity_snapshot`.

`{"type": "cron_action", "id": "<task id>", "action": "run"}` acts on one of
the chat's tasks: `run` runs it now, `pause` and `resume` turn it off and on,
and `delete` deletes it. Once T3 has done it, the bridge answers with an
`activity_snapshot` and sends the others one when the list changed. A task
the chat does not have gets `unknown_cron`, a frame without an `id` or with
another action gets `bad_cron`, and an action T3 refuses or does not answer
gets `cron_refused` with T3's reason:

```json
{"type": "error", "code": "cron_refused", "id": "<task id>", "message": "Webhook tasks run when their URL receives a request."}
```

### Usage

`{"type": "usage_get", "from": <ms>, "to": <ms>}` gets the main thread's token
usage in a window, in ms since the epoch:

```json
{"type": "usage", "from": 1763068000000, "to": 1765660000000,
 "hours": [[490461, 1160, 325, 1000, 3, 1485], ...],
 "totals": {"in": 1360, "out": 625, "cached": 2000, "cache_hit": 0.595, "partial": false},
 "sources": {"you": {"in": 200, "out": 300, "cached": 1000, "cache_hit": 0.833, "partial": false},
             "scheduled": {...}, "subagents": {...}, "wakes": {...}},
 "top_runs": [<run>, ...]}
```

Tokens are counted as on a run (see [Runs](#runs)): `in` is new input,
`out` is output, `cached` is cache reads, `cache_hit` is `cached` over all
input, or `null` without input, and `partial` is true when T3 counted some
turn only in part or not at all, or the bridge does not have a delegated
task's counts yet. A window that starts before the bridge's history of the
thread, the runs of the 30 days before it first read the thread, at most 500
(see [Runs](#runs)), is `partial` in its totals and every source. The bridge
counts no cost.

- `hours` holds each hour with tokens or runs, oldest first:
  `[hour, in, out, cached, messages, background]`. `hour` counts hours since
  the epoch, so the app can sum them into days of its own time zone.
  `messages` counts the runs that started in the hour, one per message that
  started a turn. `background` is the new input and output of every source
  but `you`.
- `sources` splits the window's tokens by who caused them. `you` and
  `scheduled` are the runs started by your messages and by scheduled tasks;
  `wakes` are the runs T3 started to wake the agent, such as for a finished
  delegated task or a monitor, and those another agent or thread started;
  `subagents` are T3 delegated tasks, the turns of their own threads.
- `totals` sums the sources.
- `top_runs` holds the 5 runs that spent the most new input and output in the
  window, their delegated tasks included, as [Runs](#runs) shows a run, but
  with `tokens` counting only the turns in the window. The run sheet keeps the
  run's totals.

Each provider turn counts in the hour it started: a run's own turns, and those
of each delegated task it launched. A run that goes on past midnight counts
its later turns on the next day, and a run that started before the window
counts its turns in it. A native
subagent, such as one from Claude Code's `Agent` tool, has no tokens of its
own, and the work Claude reports in its separate `otherUsage` count is left
out.

A window longer than 40 days keeps its last 40 days: `from` moves up to 40
days before `to`. A `usage_get` whose `from` or `to` is not a number, or whose
`from` is after its `to`, gets `bad_usage`.

## Runs

The Activity tab lists the runs of the main chat's thread: one per turn the
agent took, whoever sent the message that started it. The bridge keeps them,
their steps and their token counts in its state directory, so the list
survives restarts. The bridge takes the thread's history from T3 once: the
runs of the last 30 days, at most 500, newest first. On a first start, T3's
whole snapshot of the thread opens the bridge's subscription, and the bridge
keeps those runs from it. A bridge from before the Activity tab resumes its
subscription instead, so it reads T3's whole snapshot of the thread once, in
the background: T3's history pages carry turn items without runs or token
counts. A read that fails is tried again a minute later; one cut short by a
stop is redone on the next start, keeping the runs it stored. Every snapshot
T3 sends later, such as when the bridge fell too far behind, keeps to the same
30 days and 500 runs.

`{"type": "runs_get", "before": <cursor>, "limit": <n>}` gets a page of runs,
newest first: `limit` runs, at most 30 and 30 when left out. Leave out
`before` for the newest page:

```json
{"type": "runs", "runs": [<run>, ...], "before": "<cursor>"}
```

`before` is an opaque cursor for the next, older page, or `null` at the end.

A run:

```json
{"id": "run:...", "title": "Why did dewey's backup fail last night", "summary": "Mali's backup pool was full; pruned old snapshots and re-ran the push.",
 "status": "completed", "origin": "you", "started_at": 1765660000000, "ended_at": 1765660420000,
 "steps": 12, "failed_steps": 1, "subagents": 1,
 "tokens": {"in": 52400, "out": 1900, "cached": 1900000, "cache_hit": 0.973, "partial": false, "subagents": 12100},
 "message_id": "<event id>"}
```

- `status` is `queued`, `running`, `completed`, `failed` or `stopped`.
- `origin` is `you`, `scheduled` (a scheduled task sent the message), `wake`
  (T3 woke the agent, for a finished task or a monitor) or `agent` (another
  agent or thread sent it).
- `title` and `summary` come from a model once the run has ended; see
  [Titles](#titles). Until then `title` is the first line of the message that
  started the run, or `null` before T3 has sent it, and `summary` is `null`.
- `started_at` and `ended_at` are ms since the epoch; `ended_at` is `null`
  while the run is under way.
- `steps` and `failed_steps` count the main agent's steps.
- `tokens` counts the main agent's provider turns: `in` is new input, the
  input the provider did not read from its cache (cache writes count as new),
  `out` is output, `cached` is cache reads, and `cache_hit` is `cached` over
  all input, as T3 shows it. `subagents` is there when a delegated task or a
  workflow counted its own tokens: their new input plus output, over all the
  run's subagents. `partial` is true when T3 counted some turn of the run or
  of a delegated task only in part, or not at all, such as a turn T3 cancelled
  after it started, or when the bridge does not have a
  delegated task's counts yet: while it runs, and until the bridge has read its
  thread after it ended, which it does in the background as each task ends. A
  read that fails is tried again after 5 seconds, then after twice as long
  each time, six reads in all, and again each time the bridge reconnects to
  T3. `tokens` is `null` before T3 counts any
  turn. The bridge counts no cost.
- `message_id` is the phone event of the message that started the run, for
  the app's Show in chat, or `null`.

The bridge pushes `{"type": "run_update", "run": <run>}` to every app when a
run starts or ends, and when it gets its title and summary.

### A run's sheet

`{"type": "run_get", "run": "<run id>"}` gets one run with its steps:

```json
{"type": "run", "run": <run>, "result": "<the agent's last message>",
 "groups": [{"key": "main", "label": "MAIN", "title": null, "model": "claude-opus-5-5", "status": "completed",
             "steps": [<step>, ...], "earlier": "<cursor>"},
            {"key": "<subagent id>", "label": "SUBAGENT 01", "title": "Check mali pool usage",
             "model": "claude-sonnet-5-5", "status": "completed", "tokens": null,
             "steps": [<step>, ...], "earlier": null}],
 "more_groups": [{"key": "<subagent id>", "label": "SUBAGENT 09", ...}]}
```

`result` is the agent's last message of the run, at most 4,000 characters.
The groups are the main agent's steps, then one group per subagent, the first
launched first, titled with the subagent's title, or the start of its prompt
when it has none. A follow-up message to a delegated task is a subagent of its
own, with the steps and tokens of that follow-up's work. A subagent's `status`
is a run's, and `queued` while T3 holds it in a queue. A sheet carries 8
subagent groups at most; `more_groups`, there only when the run has more,
holds the headers of the rest, without steps. When those headers would not
fit, it holds the first that do, and `more_groups_omitted` says how many it
leaves out.

A subagent group's `tokens` has the shape of a run's for a delegated task,
which T3 runs in a thread of its own; it is `{"total": n}` for a workflow, as
the workflow counts it, and `null` for a native subagent. A native subagent,
such as one from Claude Code's `Agent` tool, has its group and steps like any
other, but no tokens of its own: the run's `tokens` count the main agent, and
Claude may report the subagent's work in a separate `otherUsage` count, which
the bridge leaves out of every total.

The bridge reads a subagent's thread from T3 when a sheet first shows it, and
waits up to `:read-timeout-seconds` of the `:t3` config for it. When T3 fails
the read or does not answer in time, the group has `error`, a line saying so,
and the steps the bridge has, which may be none; the next `run_get` reads
again.

Each group holds its newest 40 steps, oldest first, and `earlier`, a cursor
for the steps before them, or `null` when there are none.
`{"type": "run_get", "run": "<run id>", "group": "<key>", "before": "<cursor>"}`
gets that page; the reply holds that group alone and names it in `group`.
`group` without `before` gets a group's newest steps, such as one from
`more_groups`.

A step:

```json
{"id": "turn-item:...", "kind": "command", "status": "failed", "title": "Ran zfs destroy tank@old",
 "detail": "exit 1: zfs destroy tank@old", "at": 1765660100000}
```

`kind` is `command`, `edit`, `search`, `web`, `tool` (an MCP or other dynamic
tool) or `subagent` (the launch of one). `status` is `running`, `completed`,
`failed` (also a command that exited non-zero) or `stopped`. `title` is T3's
own label of the step, at most 120 characters, and `detail` a line about it,
such as a command, a file with its added and removed lines, or a search, at
most 240 characters, or `null`. Command output and diffs never cross the
bridge.

No reply exceeds 64 KiB. When the steps would, the bridge sends fewer per
group, the newest, and `earlier` points at the rest; a runs page gets fewer
runs and a `before`.

### Live steps

`{"type": "run_watch", "run": "<run id>"}` asks for the run's steps as they
change, until `{"type": "run_watch", "run": null}` or the connection closes;
a new `run_watch` replaces the last. The bridge sends each new or changed
step:

```json
{"type": "run_steps", "run": "<run id>", "group": "main",
 "header": {"key": "main", "label": "MAIN", "title": null, "model": "claude-opus-5-5", "status": "running"},
 "steps": [<step>]}
```

`header` is the group's current header; a new or changed subagent arrives as
a `run_steps` with its header and no steps. A subagent's steps are the turn
items of its own T3 thread, for a delegated task those of the thread's runs
that work on it. The bridge follows that thread while some app watches the
run and the subagent runs. A step T3 updated later is never replaced by an
earlier read of it.

### Titles

When a run has ended and the bridge has the message that started it, never a
message sent later in the run, and the agent's answer when it completed, the bridge asks a model for its title and a one-line
summary with a headless `pi` call, and keeps them with the run:

```sh
pi -p --no-session --provider <provider> --model <model> --thinking off --system-prompt '...' \
  --no-tools --no-mcp --no-extensions --no-skills --no-prompt-templates \
  --no-context-files --no-themes --no-approve --offline
```

The prompt, on stdin, holds the message that started the run, how it ended,
its step titles and the agent's last message, each cut short. pi runs in the
empty directory `pi` of the state directory and saves no session. The calls
run one at a time on a thread of their own, newest run first, and each may
take `:timeout-seconds`. A call that fails, runs out of time or prints no title
gives the run the first line of its message as title and the first line of the
agent's last message as summary; one that prints a title without a summary
keeps that title with the same summary. The bridge asks the model again for
those runs when it next starts. The model titles only runs that ended in the last 30
days. Run the bridge as a user whose pi can reach the provider.

## Approvals

The Approvals tab lists the requests the main thread's agent made for the
user's approval: those that wait, and those answered, newest first. The
bridge keeps them in its state directory, so the history survives restarts.
It takes them from T3 as T3 sends them, and from T3's snapshot of the thread
when it starts.

An approval:

```json
{"approval_id": "...", "kind": "push_hooks", "title": "Run the push hooks for feat-x?",
 "explanation": null,
 "details": [["Branch", "feat-x"], ["Hook file", ".githooks/pre-push"], ["Configured hook", "lint: nix run .#lint"],
             ["Contents", "1a2b3c4d 5e6f7a8b"]],
 "complete": true, "scope_id": "k3VbW0aQ2hYdFz1nC8xR4e",
 "why": "provider_check", "run": "run:...", "status": "pending", "choice": null,
 "created_at": 1765660000000, "decided_at": null, "answerable": true,
 "choices": [{"choice": "once", "label": "Approve"}, {"choice": "deny", "label": "Decline"}]}
```

- `kind` is `command`, `push_hooks` (T3 asks before it runs a repository's
  push hooks), `mcp` (an MCP server asks to confirm an action), `edit` (a file
  change), `read` (a file read), `permission`, `secret`, `link`, `handoff` or
  `feedback`. A request is a `command` or `edit` only when it asks about the
  agent's command or file change; T3 also names a Codex request for
  permissions, such as network access, a command or file change, and the
  bridge calls that a `permission`.
- `title` is one line, at most 120 characters, such as `Run nix build?`.
  `explanation` is the agent's or the provider's reason, at most 240
  characters, or `null`. `details` are label and value pairs, at most 16 of
  them, each value at most 240 characters: the command, the branch, hooks and
  `Contents` of a push (the start of the key of the hooks' contents, as T3
  names it), the app and its request, the `File` a file change writes, as the
  agent's tool call names it, and each line of its request, each line of a
  read or permission (each file and each grant), or the address a secret or
  link names.
- `complete` is true when `details` show all the request asks to allow. Then
  `scope_id` names that scope; otherwise it is `null`, and the phone gets the
  whole scope and its `scope_id` with `approval_get`.
- `why` is `ask_rule` when one of the agent's own ask rules matched, and
  `provider_check` when the provider asks despite full access, else `null`.
- `run` is the run that asked, as the Activity tab names it.
- `status` is `pending`, `allowed`, `denied`, `cancelled` or `expired`; a
  secret, link, handoff or feedback request ends `saved`, `linked`,
  `accepted`, `sent`, `denied`, `cancelled` or `failed`. `choice` is the
  choice that allowed or denied it, from the phone or in T3, else `null`:
  `once`, `deny`, or a standing choice made in T3, `session` (allow for the
  session) or `always`.
- `created_at` and `decided_at` are ms since the epoch; `decided_at` is `null`
  while it is pending.
- `answerable` is true for a pending command, push hooks, an MCP confirmation
  or a file change while T3 can pass the answer on and its whole scope fits in
  a 64 KiB frame. The rest are answered in T3 only, so a secret never crosses
  the bridge. `choices` lists the one-off choices T3 offers for an answerable
  request, out of `once` and `deny`, each with T3's label, and is empty
  otherwise. The phone makes no standing choice: T3 grants one to every later
  request of the kind, more than the approval shows, so such a grant is made
  in T3.

`{"type": "approvals_get", "before": <cursor>}` gets the pending approvals
and a page of the others. Leave out `before` for the newest page:

```json
{"type": "approvals", "pending": [<approval>, ...], "history": [<approval>, ...], "before": "<cursor>"}
```

`pending` holds up to 30, and `history` 30, fewer when the reply would pass
64 KiB. `before` is an opaque cursor for the next, older page, or `null` at
the end.

`{"type": "approval_get", "approval_id": "..."}` gets all that a request asks
to allow, every row uncut:

```json
{"type": "approval_scope", "approval_id": "...", "kind": "edit",
 "rows": [["File", "/home/u/src/a.clj"], ["Request", "update src/a.clj"], ["Request", "update src/b.clj"],
          ["Request", "write /w"]],
 "scope_id": "Qm9u8pV2cHkT1sYe0aLx3w"}
```

`scope_id` changes whenever the scope does.

A request that the bridge sees pending is also an event of the main chat, in
the history and replay like a message, with the approval's fields and:

```json
{"type": "approval", "id": "<approval_id>", "chat": "owner", "seq": 812, "ts": 1765660000000, ...}
```

It is pushed like a question; see [Push notifications](#push-notifications).
A request that the bridge first sees once it has ended, such as one answered
while the bridge was down, goes to the history only. When the request changes
while it waits, the apps get the event again under the same `id` and `seq`.
When it is answered or closed, from the phone or in T3, the event changes and
every app gets:

```json
{"type": "approval_resolved", "approval_id": "...", "status": "allowed", "choice": "once", "decided_at": 1765660100000}
```

The phone answers with:

```json
{"type": "approval", "approval_id": "...", "choice": "once", "scope_id": "k3VbW0aQ2hYdFz1nC8xR4e"}
```

`choice` is one of the approval's `choices`, `once` or `deny`, and `scope_id`
names the scope the phone showed: the approval's own when it is `complete`,
else the one `approval_get` gave. The bridge passes the answer to T3 only while the
request's scope still has that id, and sends nothing until T3 reports the
outcome as `approval_resolved`. An answer it cannot pass on gets an `error`
naming the `approval_id`; see [Errors](#errors). An answer sent again with
the same choice reaches T3 once.

## Push notifications

The bridge sends the phone a Web Push (RFC 8291 encryption, RFC 8292 VAPID)
through the push server of its UnifiedPush distributor when the agent writes
while the app is not in the foreground. There is no Firebase. Push is off until
the config sets `:push {:subject ...}`, the contact the push server sees in the
VAPID token: a `mailto:` or `https://` URI.

With push on, `welcome` carries the bridge's VAPID public key, base64url
without padding, which the app registers with its distributor:

```json
{"type": "welcome", ..., "push": {"vapid": "BP4z9KsN..."}}
```

The bridge generates the key pair once and keeps it in `vapid.json` in the
state directory, mode 0600. A push server binds an endpoint to the key it was
registered with, so keep that file: with a new key every endpoint has to be
registered again.

The app hands over its endpoint, and takes it back, with:

```json
{"type": "push_register", "endpoint": "https://...", "p256dh": "<base64url P-256 point>", "auth": "<base64url 16 bytes>"}
{"type": "push_unregister", "endpoint": "https://..."}
```

The bridge does not answer them. It keeps up to 4 endpoints, replacing one
registered again and dropping the oldest beyond 4, and forgets an unregistered
one. An endpoint that is not `https`, or broken keys, get `{"type": "error",
"code": "invalid_push", "endpoint": "..."}`; an `http` endpoint is taken only on a loopback host,
for a local push server. Without `:push` both frames get `push_disabled`.

The app reports whether it is in the foreground as `foreground` in `hello`
and in `{"type": "presence", "foreground": false}`; only `true` counts as the
foreground. The phone is away while
none of its connections is in the foreground, even when one is still open.
Then each agent message, bridge notices included, each question card, each
approval and each agent reaction is noted for a push:

- The first waits 3 s, so a turn's message and its question go out as one push.
- After that a chat gets at most one push a minute, carrying its newest event
  and how many there were since the phone last looked.
- Each approval is pushed on its own, once, 3 s after it came, with `count`
  1, whatever the chat's minute. Before each try, retries included and after
  a restart, the bridge checks that the request still waits; once T3 has
  answered or closed it, its push is called off.
- A chat's push has `Topic: <chat>`, so the push server replaces one it has
  not delivered yet, and an approval's a `Topic` of its own. Each has `TTL:
  43200`, and `Urgency: high` for a question or an approval, else `normal`.
- When the app comes to the foreground, everything is seen and no push waits.

The decrypted payload is flat JSON, at most 1024 bytes:

```json
{"v": 1, "agent": "<agent_id>", "kind": "message", "id": "<event id>", "chat": "owner", "title": "",
 "name": "T3", "seq": 4182, "count": 3, "body": "Deployed dewey; two checks still failing on..."}
```

`kind` is `message`, `clarify`, `approval` or `reaction`, `title` is empty for
the main chat, and `body` is the message text, the question, the approval's
title, or `Reacted <emoji> to: <text>`, cut to 240 characters with a trailing ellipsis, and shorter still
when the whole payload would exceed 1024 bytes.

The state directory keeps the highest event the phone has seen, the last
event pushed per chat and what is still owed, so a restart neither repeats a
push nor loses one. Pushes go out on a thread of their own, so a slow push
server never holds up T3 or the phone. On 404, 410, 401 or 403 the bridge
drops the endpoint; the app registers again after its next `welcome`. On 429,
5xx or a network error it retries after 5 s, 30 s, 2 min, then every 10 min
until the TTL runs out, or when `Retry-After` says. Other refusals drop that
push and keep the endpoint.

## Files from the phone

The phone uploads a file or voice note over plain HTTP, on the same listener
and with the same bearer as the WebSocket, then sends a small frame that names
the upload. The upload works while the WebSocket is down, and the bytes never
travel inside a WebSocket frame. The phone chooses the upload id, which should
be the message's `client_id`: 1 to 128 letters, digits, `-` or `_`.

```text
PUT /dots/uploads/<upload id>
Authorization: Bearer <token>
Content-Length: <n>
<the file's bytes>

201 {"upload_id", "size", "sha256"}   stored
200 {"upload_id", "size", "sha256"}   these bytes are already stored under this id
409 {"error": "upload_conflict"}      other bytes are stored under this id; they stay
413                                   larger than T3 takes, refused from Content-Length before the body is read
400 {"error": ...}                    empty body, or an id outside the allowed characters
401                                   no or wrong bearer

HEAD /dots/uploads/<upload id>
200 with X-Dots-Upload-Size and X-Dots-Upload-Sha256   the upload is stored
404                                                    it is not
```

A PUT is safe to repeat, so after a restart the phone can PUT again, or ask
with HEAD first. The bridge keeps an upload for good: it is the stored copy of
the message's file.

The bridge uploads the file to T3 when it sends the message, and keeps T3's
attachment id with the upload. When it has to send the message again, because
T3 did not answer, it reuses that attachment while T3 still has it, and
uploads the file again only when T3 no longer does.

The limit is T3's: 50 MiB for any file (`PROVIDER_SEND_TURN_MAX_FILE_BYTES`).
T3 takes a GIF, JPEG, PNG or WebP image of up to 10 MiB as an image the agent
sees; the bridge sends a larger image, or any other file, as a file. The HTTP
server holds a request's body in memory while it reads it, at most 50 MiB, and
then streams it to the state directory.

The frames that send an upload:

```json
{"type": "file", "client_id": "...", "upload_id": "...", "name": "notes.pdf", "mime": "application/pdf", "caption": "..."}
{"type": "voice", "client_id": "...", "upload_id": "...", "mime": "audio/mp4", "duration_ms": 1200, "waveform": [0.1, 0.5]}
```

The bridge acks them like any message. A frame naming an upload it does not
have gets `{"type": "error", "code": "upload_missing", "client_id": "...", "upload_id": "..."}` and
nothing is stored; upload the file, then send the frame again.

## Sending a queue at once

What the phone queued while offline it can send as one frame:

```json
{"type": "batch", "items": [<message, file, voice or clarify frame>, ...]}
```

The bridge handles the items in order, each exactly as if it came alone: a
`client_id` it has acked before gets its old ack again, and each item reaches
T3 once and in order. Every item is answered by its `client_id`, in order: an
`ack`, or an `error` naming the item (see [Errors](#errors)) for an item the bridge refuses, such as `upload_missing`
or `bad_batch_item` for a frame a batch may not carry. A refused item does not
undo or stop the others.

A `clarify` frame, alone or in a batch, carries a `client_id`, and the bridge
acks the tap with `{"type": "ack", "client_id", "id": <clarify_id>,
"chat"}` once it has it, also when the card was answered or closed before, and
answers an unknown card with `unknown_clarify`, that `client_id` and the
`clarify_id`. A tap sent
again under that `client_id` gets the same ack and does nothing more, whatever
became of the card since.

## Agent tools

The tools act only for the agent of the main chat's thread. Register them as
a stdio MCP server:

```sh
t3-dots-bridge mcp --port <agent-mcp port> [--timeout <seconds>]
```

It forwards each request to the bridge's Streamable HTTP server at
`http://127.0.0.1:<agent-mcp port>/mcp` and names the calling T3 thread in a
`t3-thread-id` header. It takes the thread from `T3CODE_THREAD_ID`, which T3
sets for every agent it runs. Where you register the server depends on the
harness:

- Claude Code: in its own config, or in T3's settings. Claude Code passes
  `T3CODE_THREAD_ID` on to the stdio servers it starts.
- Codex: in its own `config.toml`. Codex runs one process for many threads,
  so T3 sets `T3CODE_THREAD_ID` per thread only on the stdio servers in that
  file. A server registered in T3's settings gets no thread in Codex.
- Pi: in its pi-mcp-adapter config, `mcp.json` in the agent directory. Do this
  for every Pi profile, including the one T3 runs. T3 does not pass the MCP
  servers in its settings on to Pi.

Each request waits at most `--timeout` seconds, 60 by default, for the
bridge's whole reply. A request that runs out of time gets a JSON-RPC error,
and the server never sends it again, since the phone may already have acted.
The server exits when its stdin closes, once its last request is answered or
has run out of time.

Delegated T3 threads are refused. Native subagents of the main conversation
count as the main thread. A Claude Code `Agent` or a Codex worker that the main
conversation starts runs under the main thread's registration and environment,
so its calls carry the main thread's ID and reach the phone. A thread that T3
starts for a delegated task is a thread of its own, and the bridge refuses it.

The bridge refuses a tool call from any other thread with a tool error:
"These phone tools belong to the main conversation; this thread cannot use
them." It refuses a call that names no thread too, such as one from an agent
outside T3 or one registered straight at the HTTP URL. Listing the tools works
for every caller. The header is not a credential: the HTTP server listens on
loopback only, with no authentication, and refuses browser requests, so any
local process can still reach it.

Tools:

- `send_file {path, caption?}`: send a file from the bridge's machine to the
  phone. An audio file arrives as a voice note.
- `render_html {html | path, title, replace?}`: show HTML in the main chat.
  See below.
- `react {emoji}`: react to the latest message the phone sent.
- `suggest_replies {replies}`: offer 1 to 4 one-tap replies under the agent's
  last message of the turn. See [Suggested replies](#suggested-replies).

The server takes requests of up to 1 MiB.

The server's instructions tell every agent that uses the tools never to start
native subagents (Claude Code's `Agent` or `Task` tool, Codex workers) and to
use T3's `delegate_task` instead. A delegate runs in a T3 thread of its own,
with its own title and token count, both of which the phone's Activity screen
shows. A native subagent's group and steps show there too, but its tokens are
not split out, and work Claude reports in `otherUsage` is left out of the
totals; see [Runs](#runs).

## Rendered HTML

`render_html` takes a fragment or a whole page, inline as `html` or as the
absolute `path` of a file, and a `title` of up to 200 characters. Either way
the page may be at most 262144 bytes (256 KiB); a refusal gives its size in
bytes. It returns the message's id. Passing that id as `replace` makes the
new HTML the next revision of that message, in its place.

The bridge puts the charset, a viewport meta tag and the kit,
[`tokens.css`](src/t3_dots_bridge/tokens.css), first in the page's head, and
stores the page in the state directory. The kit is the app's design tokens as
CSS variables and a few component classes; the tool's description lists them
and names the kit's path, so an agent can preview the page at the phone's width
with T3's `html_preview` before it sends it. Every page carries the kit, so the
page the app fetches is whole, and an old page keeps the kit it was made with.

The page reaches the phone as a message:

```json
{"type": "message", "kind": "html", "id": "...", "chat": "owner", "role": "agent",
 "ts": 1765660000000, "final": true, "title": "Backups this week",
 "html": "<blob name>", "mime": "text/html", "size": 18321, "rev": 1}
```

The app fetches the page with `{"type": "file_get", "id": <message id>}` and
gets it in a `file_data` reply. A replaced page arrives as the same message,
same `id` and `seq`, with the next `rev`; a phone that was away gets it in its
replay.

The `file_data` reply for a page carries the `rev` of the page it holds:

```json
{"type": "file_data", "id": "...", "mime": "text/html", "name": "file", "rev": 1, "data": "<base64>"}
```

A fetch can cross a replacement: the app can get the message with `rev` 2,
then the reply to its earlier fetch with `rev` 1. An app drops a reply whose
`rev` is older than the message's and fetches again.

### The phone's viewport

The app reports its viewport in its `hello` frame:

```json
{"type": "hello", "last_seq": 0,
 "viewport": {"width": 383, "height": 780, "density": 2.75, "appearance": "dark"}}
```

`width` is the width in CSS px the app gives rendered HTML, `height` the height
in CSS px of the chat's visible area, `density` device pixels per CSS px, and
`appearance` `light` or `dark`. The bridge keeps the latest valid viewport, also
across restarts, and puts it in the `render_html` description and in every
`render_html` result, errors included. A `hello` without a viewport, or with a
broken one, keeps the last.

The server is stateless and keeps no stream open to a client, so it cannot
send `notifications/tools/list_changed`: a client sees a new viewport in the
description when it lists the tools again, and in the next result.

## Suggested replies

`suggest_replies` takes `replies`, a list of 1 to 4 texts, each one line of at
most 40 characters, counted as Unicode code points. It refuses any other list
with a tool error that says what is wrong, and leaves the replies it kept
before as they are. It returns `Queued.` with a reminder to write the answer
next, without mentioning the replies. The tool's description tells the agent
when to offer replies and how to word them, and to make the call its last tool
call, with its substantive answer after it as the final message.

The bridge keeps the list for the T3 run that is running in the main chat when
the agent calls the tool, and a later call in the same run replaces it. With no
run running, the tool refuses the call, and so it does while the bridge
reconnects to T3 or catches up, when it cannot tell which run is running. When
T3 reports that run completed, the bridge adds the list to the last agent text
message T3 sent for that run and
sends that message again, with the same `id` and `seq`:

```json
{"type": "message", "id": "...", "chat": "owner", "role": "agent", "seq": 812,
 "ts": 1765660000000, "final": true, "text": "The build is green. Next is the deploy.",
 "replies": ["Deploy it to dewey", "Show me the diff"]}
```

The list stays on the message, so a phone that was away gets it in its replay,
and a full reload has it too. The bridge drops the list instead when the run
fails or is stopped, and when the run sent no agent text of its own: a
question card or a bridge notice never carries replies. A user message that
reaches the run after it started, from the phone or typed in T3, drops the list
too, and the tool refuses a call that comes after such a message. A question
T3 asks during the run does not end it. The bridge follows the run's end in
T3's event order, so after a restart it still puts the list on the run's last
text, also when that text came while the bridge was down. When T3 resumes the
bridge with a snapshot instead of the events it missed, as it does after many
events, the bridge does not see the run end and drops the list: once caught up,
it deletes the lists of runs that are over or not in the main chat's thread. An
app taps a reply by sending its text as an ordinary `message` frame.

## Tests

`tests/t3-dots-bridge_test.clj` runs against a fake T3 WebSocket RPC server
that serves the main thread, subagents' threads and scheduled tasks, a fake
`t3` CLI, a fake `pi` that titles runs from their prompt, and a real WebSocket
client, over TCP and over a Unix socket. The package runs it in its install
check. To update `deps.lock.json`,
build the package's `locker` passthru from the repository root and run it from
this directory.
