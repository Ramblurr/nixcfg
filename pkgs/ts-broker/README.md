# ts-broker

ts-broker decides which 1Password credential an agent may have injected by
ts-egress. It runs next to ts-egress on the egress MicroVM. A human approves
requests in a web UI, so a grant does not need a Tailscale policy push.

- The policy caps set the ceiling: an identity's groups and allowed modes.
- The broker database holds the grants below it: credentials, assignments to
  groups or identities, and approvals.
- 1Password holds the values. The broker stores vault, item and field IDs
  and never reads a value.

The UI shows a credential by its 1Password vault, item and field titles.
The broker stores the titles when the credential is created and refreshes
them from Connect at start and every 10 minutes. Its name, the suffix of
the placeholder `TS_EGRESS_PLACEHOLDER_<name>`, is generated at create:
`BRK_` and 8 random base32 characters, so it tells nothing about the item.
The name never changes. The credential page offers the placeholder and an
environment line to copy.

## Running

```sh
ts-plug -hostname ts-broker -https-port 443:unix:/run/ts-broker/ui/ui.sock \
  -http-proxy unix:/run/ts-broker/ui/proxy.sock -- \
  ts-broker serve --db /var/lib/ts-broker/broker.db \
    --socket /run/ts-broker/decide.sock --ui-socket /run/ts-broker/ui/ui.sock \
    --members /etc/ts-broker/members.json \
    --connect-url http://op-connect.tailnet-name.ts.net:8080 \
    --connect-proxy /run/ts-broker/ui/proxy.sock
```

The broker creates the schema in a new database and upgrades an older one
in place, in one transaction, at start. It refuses a database from before
version 3 or from a newer release. See [Upgrade and rollback](#upgrade-and-rollback).

The Connect token comes from `--connect-token-file` or the
`op-connect-token` systemd credential. `modules/services/ts-broker.nix` runs
the service. The decide socket has mode 0660 and the service's group,
`ts-broker-clients`, so only the ts-egress service can connect.

The broker is its own tailnet node, `ts-broker`, through
[ts-plug](../ts-plug/src/docs/ts-plug.md), which starts it, answers HTTPS
on the tailnet and proxies to the UI socket. The broker opens no TCP port.
ts-plug and the broker run as one user, and the UI socket (mode 0600) and
ts-plug's HTTP proxy socket sit in a directory of mode 0700 that the user
owns. No other user can traverse that directory, so no other local process
can reach the UI and forge the identity header, or dial the tailnet as
`ts-broker`. The broker reads Connect through that proxy, so it needs no
host tailscaled.

Every request must carry the `Tailscale-User-Login` header that ts-plug
sets, or the broker answers 403. ts-plug leaves it empty for a tagged node,
so only people reach the UI. The login must also be in the member table,
the JSON file given with `--members`, which maps logins to member IDs and
names the admins:

```json
{"members": {"alice@github": "alice", "bob@github": "bob"}, "admins": ["alice"]}
```

The table may also list the reviewed household Swamp definitions under
`definitions`, each `{"id": uuid, "name": name, "member": member ID}`, with
distinct IDs and names. The connector socket answers only for these.

Without the file no one reaches the UI. Every member gets the home page and
Accounts at `/`, `/accounts` and `/accounts/google`. Administration, every
page, stream and action under `/admin`, answers only admins, and the
others get 403. The two assets are served at the digest of their content,
to members only. Any other path is 404. The login is recorded as the editor
or approver.

Every response forbids framing (`Content-Security-Policy: frame-ancestors
'none'` and `X-Frame-Options: DENY`). A POST needs `Datastar-Request: true`
and `Sec-Fetch-Site: same-origin`, which the Datastar client and the
browser send. Actions read their parameters from the request body only.

Live re-renders skip the credential edit form, so a draft and the revision
it was opened at stay until a save or a reload. A save from a form whose
credential changed since is refused. A successful save replaces the form
with one at the new revision.

## Decide protocol

ts-egress writes one JSON request per line to the socket and reads one JSON
response line. The full contract is
`.scratch-org/109-egress-credential-broker/contract.org`.

```json
{"op": "decide", "identity": "tag:t3-alice", "node": "t3-alice", "groups": ["agents"],
 "modes": ["inject"], "credential": "GITHUB_TOKEN", "host": "api.github.com",
 "header": "Authorization", "mode": "inject"}
```

`header` is the header the placeholder was found in.

| Response | When |
|----------|------|
| `{"decision": "allow", "approval": id or null, "secret": {vault, item, field}, "inject": {header}}` | An `auto` assignment matches, or a live approval exists. The allow counts as one use. |
| `{"decision": "pending", "approval": id}` | An `ask` assignment matches and no approval is live. The broker opens one pending approval and emits one `approval-needed` event. |
| `{"decision": "deny", "reason": r}` | `malformed`, `mode` (not in the request's modes), `unknown`, `host`, `header` (not the credential's header, compared without case), `unassigned`, `blocked` |

The checks run in that order, so a request in the wrong header neither
opens nor spends an approval. Assignments match `group:<g>` for each of the
request's groups, or the exact identity. If the store fails, the broker
closes the connection, and ts-egress fails closed.

A request is `malformed` when its line is not exactly one JSON object,
misses a field, names a credential that is not 1 to 64 of `A-Z`, `0-9` and
`_` (not starting with a digit), has a `header` that is not a header name,
or passes a length limit. A malformed request adds no audit row, only one
line on stderr. A request line must end in a newline, arrive within 5
seconds and be at most 64 KiB. A longer line, or a last line without its
newline, also closes the connection. Beyond 32
open connections the broker closes new ones at once.

Approvals follow this state machine (`ts-broker.domain/transitions`):

```text
pending  -approve(once | 1h | 24h | forever)-> approved
pending  -deny->    denied    the next request opens a new pending approval
pending  -block->   blocked   requests are denied until unblocked
approved -revoke->  revoked
approved -expire->  expired   the expiry passes or the once use is spent
blocked  -unblock-> closed
pending, approved -supersede-> superseded   the credential is edited or deleted
```

An approval records the credential revision and the host it was requested
under. Saving a changed header or host list, or deleting the credential,
supersedes the credential's pending and approved approvals in the same
transaction, so an approval never covers a header or hosts the approver did
not see. A superseded approval cannot be approved. The queue and the
standing approvals show the requested host and the credential's current
header and hosts.

Every request, decision, use, and change to credentials, assignments and
approvals adds an audit row. The broker also prints each row as one JSON
line on stdout.

## Google accounts

Schema version 4 stores members' Google accounts for the household Calendar
connector. `ts-broker.coordinator` runs consent, token refresh and
revocation against Google. `ts-broker.runtime` wires it when `--google-origin`
and `--google-client-file` are passed to `ts-broker serve`, with consent off
unless `--google-consent` is enabled; the browser account pages come later.

- A connection holds one refresh credential per issuer, OAuth client and
  verified Google subject. Access tokens are never stored.
- A link joins one member to one connection under an opaque `acct_` ID, with
  the member's own ceiling, `read` or `edit`. Two members who link the same
  Google account have independent links; a narrower consent by one never
  replaces the credential the other relies on.
- A calendar gets an opaque `cal_` ID per link, kept when it is deselected.
  Only selected calendars keep a name.
- The last link's disconnect moves the credential into a pending revocation
  record under an opaque `rvk_` ID, owned by the member who disconnected.
  The record blocks new consent for that Google account until its owner's
  retry revokes the grant.

- Consent uses Google's fixed endpoints, a flow that expires after 10
  minutes and finishes once, bound to the member and a browser cookie, with
  PKCE and a nonce. The broker verifies the ID token's RS256 signature
  against Google's certificates, its issuer, audience and expiry. A code
  exchanged while Google revoked the same subject does not link.
- A consent the store rolls back ends `consent_failed`. One the writer does
  not answer within 10 seconds ends `consent_unconfirmed`, because it may
  still commit: the member checks the accounts page and connects again only
  when the account is missing. Neither revokes the grant, which another
  member's link may share.
- Access tokens live in memory only. One refresh runs per stored
  credential; each caller waits until its own deadline, which also bounds
  the wait for a store reader and the reads. The refresh calls Google only
  while a waiting caller's deadline is still ahead. A token is handed out only while the
  link still uses the credential that got it.
- Refresh, consent and revocation of one Google account take turns. A
  refresh keeps its turn until the store has recorded a rotated refresh
  token, however long the writer takes. A token that Google rotates after
  the last link's disconnect replaces the pending record's credential, so
  the revocation presents the successor.
- Revocation presents the pending record's own refresh token, and Google's
  answer finishes the record only while it still holds that token.
  Concurrent retries of one record call Google once.

The database, its WAL and every copy of it hold refresh tokens, so protect
them as secrets. Audit rows of kind `account` record the actor, member,
action, outcome and opaque IDs only.

## Connector socket

`ts-broker.connector` serves the household swamp server read-only Google
account facts, as `broker-connector-socket/1` in the ward connectors work
item defines. `ts-broker serve` starts it only when `--connector-socket` is
given.

- It serves one peer user, `household-swamp` by default, read with
  `SO_PEERCRED` on accept. Another user gets `{"v": 1, "ok": false,
  "error": "peer"}` and the connection closes.
- One JSON object per line, one answer line each. A line arrives within 5
  seconds and is at most 16 KiB; a longer or unterminated line is answered
  `malformed` and closes. Duplicate keys are malformed. At most 8
  connections are open.
- `status`, `accounts` and `calendars(accountId)` name the definition's
  `{id, name}` and its member, and the pair must map to that member in the
  member table, else `definition`. A link of another member answers
  `not_found`, like a missing one.
- Answers hold opaque IDs, labels, calendar names and access only. No
  request writes. A store reader not free within 2 seconds answers
  `unavailable`. Log lines name no request content.

The socket goes in its own setgid directory, `/run/ts-broker-connector`,
so it takes the connector group; the broker sets mode 0660.

## Setup socket

`ts-broker.setup` holds the picker's setup sessions and serves the setup
socket of `setup-report/1` in the ward connectors work item. `ts-broker
serve` starts it only when `--setup-socket` is given.

- A session binds an opaque `stp_` ref to one member, link and the
  member's definition, and expires 2 minutes after it opens. Opening a
  session for a link ends that link's open session as `failed` with
  reason `superseded`. Sessions live in memory; an ended one stays
  readable for 10 minutes after its expiry, and at most 256 are held.
- The household swamp server sends one report frame per connection: one
  JSON object ending in LF, at most 1 MiB with the LF, within 10 seconds
  of accept. The broker answers one line and closes. At most 2
  connections are open; a third gets `unavailable` before its peer is
  read. Only `household-swamp`, read with `SO_PEERCRED`, is served.
- A report that names an open session for its member, link and
  definition consumes it: it publishes every calendar at once, or fails
  the session with none. Any other report changes nothing.
- Each calendar gets the link's `cal_` ID for its Google calendar ID,
  minted once and kept. A summary that is blank or names any calendar of
  the report is not kept. Sessions, answers and log lines hold no Google
  calendar ID.
- Subscribers hear once when a session leaves `open`, with no polling.

`ts-broker.discovery` starts discovery on the loopback household Swamp MCP
endpoint (`POST /mcp`, HTTP/1.1 only, no redirects, retries or subprocess)
and orchestrates sessions in `ts-broker.setup`. `ts-broker serve` wires it
when `--setup-socket`, `--swamp-url` and `--discovery-token-file` are given,
and exposes it to future UI handlers through the runtime handoff.

- Each start opens a session for the member's unique reviewed definition
  and sends one stateless `tools/call` of `behavior_run` for `discover` off
  the store writer, reading the bearer token from its credential file.
- A 10-second total deadline covers connect, headers and body. Failures
  atomically end the open session as `swamp_unavailable` or
  `start_refused`.
- At most one start is in flight per link; opening a new session supersedes
  the open one and coalesces onto a single pending slot.

## Connector runtime

`ts-broker.runtime` wires the opt-in ward connector subsystems inside
`ts-broker serve`. Everything stays off unless explicitly configured.

- `--connector-socket` (peer `--connector-peer-user`, default
  `household-swamp`): read-only connector socket (`broker-connector-socket/1`),
  using reviewed definitions from `--members`.
- `--setup-socket` (peer `--setup-peer-user`, default `household-swamp`):
  setup discovery report socket (`setup-report/1`) backed by a shared
  `ts-broker.setup` registry.
- `--authorize-socket` (peer `--authorize-peer-user`, default `ts-egress`):
  operation-bound authorization socket (`connector-transport/1`). Requires a
  loaded Google OAuth client and fails closed without binding when Google
  OAuth is unconfigured or invalid.
- `--google-origin` and `--google-client-file`: loads Google's canonical
  Web OAuth client JSON (`{"web": {"client_id", "client_secret",
  "redirect_uris"}}`), requiring `<google-origin>/oauth/google/callback` in
  `redirect_uris`, ignoring endpoint URLs in the file, and always binding to
  Google's fixed production endpoints. `--google-consent` enables starting
  consent flows (default false; accepts only `true`, `false`, bare flag, or
  `--no-google-consent`, and rejects unrecognized values). No provider
  endpoint overrides or raw secrets exist on the command line.
- `--swamp-url` and `--discovery-token-file`: loopback Swamp MCP discovery
  starter (`http://127.0.0.1:<port>`). Requires a running setup socket and a
  separate credential file distinct from `--google-client-file` and
  `--connect-token-file`.

Failures in optional credentials, peer validation, socket collisions, or
optional socket binding fail closed for the affected subsystem with a
sanitized stderr diagnostic and leave ordinary decisions, the UI, and static
credentials running. Partial startup failures in required components roll
back every socket and close the store before failing.

### UI and drain handoff

- Authenticated UI handoff: `ts-broker.main/start!` places
  `(ts-broker.runtime/handoff connectors)` under `:connectors` in the HTTP
  `ctx` map (`:enabled?`, `:google-configured?`, `:consent-enabled?`,
  `:definitions`, `:coordinator`, `:setup-registry`, `:discovery`,
  `:status`). No raw listener handles, tokens, or secrets appear in the
  handoff.
- Discovery API (`GET /api/v1/connectors`): `ts-broker.connectors` serves
  the authenticated `connectors-discovery/1` JSON document with
  `Cache-Control: no-store` using the verified Tailscale login's member
  ID, `(:connectors ctx)`, and read-only `ts-broker.connections/member-accounts`.
  It makes no provider calls and omits `google_calendar` only when Google
  OAuth is unconfigured (`:disabled`). When Google OAuth is configured
  but failed to load (`:failed`), discovery fails closed with
  `503 {"version":1,"error":"unavailable"}` (`no-store` JSON) so Android
  clients preserve retry instead of treating an outage as unconfigured.
  Auth, method, CSRF, store, handoff, size, and contract failures also
  answer `no-store` JSON errors (`403`, `404`, `405`, `503`) while HTML
  routes keep plain text errors.
- Account page integration: `ts-broker.connectors/google-configured?`,
  `google-calendar`, and `connector-state` remain the stable page
  helpers, with `google-configured?` returning `true` only for `:running`
  and `false` for both `:disabled` and `:failed`. Browser account pages
  under `/`, `/accounts`, and `/accounts/google` should branch on
  `ts-broker.connectors/google-state` (`:running`, `:disabled`,
  `:failed`) so `:disabled` hides unconfigured Google Calendar while
  `:failed` keeps the broker UI running and renders a degraded
  unavailable notice instead of claiming Google is not configured.
- Member account pages, calendar picker, and OAuth callback
  (`ts-broker.accounts`, `ts-broker.picker`, `ts-broker.http`): serves `/`,
  `/accounts`, `/accounts/google`, owner-isolated
  `/accounts/google/<accountId>`, `GET /oauth/google/callback` (`303` with
  `Cache-Control: no-store`), `POST /accounts/action/*` (`google-connect`,
  `google-calendars`, `google-label`, `google-disconnect`,
  `google-revocation-retry`), and `/accounts/google/<accountId>/calendar`
  (no-side-effect GET shell with `retryMaxCount: 0` and discovery/resume SSE
  POST). `ts-broker.main/start!` merges `pages/css` and `picker/css` into
  the single shared stylesheet asset to preserve the two-asset contract.
  Account pages classify Google runtime state through
  `ts-broker.connectors/google-state`, keep consent off unless
  `--google-consent` is enabled, render a failed Google runtime startup
  (`:status :google :state :failed`) as an outage with retry rather than an
  empty account list, and preserve allowlisted `return=live|dev` Return to
  Mycroft links.
- Shutdown and drain boundary: `ts-broker.main/stop!` marks the coordinator
  stopping immediately (`coordinator/begin-stop!`), drains title refreshes,
  HTTP, `ts-broker.runtime/stop!` (discovery workers, authorization socket
  and background check reads, setup socket, connector socket,
  `coordinator/stop!`, then setup registry), and the decide socket before
  closing the store. If any step does not drain in time, `stop!` throws
  `:ts-broker.listener/drain-timeout`, leaves the store open, and may be
  retried once active work finishes.
- Process `SIGTERM` shutdown versus external kill limits: the `SIGTERM`
  shutdown hook (`ts-broker.main/shutdown!`) passes a per-component drain
  budget (`:stop-timeout-ms`, default 5 seconds) to each `stop!` attempt.
  Because `stop!` drains components sequentially, one attempt may take
  longer than that budget. Between retries, `shutdown!` pauses
  (`:retry-delay-ms`, default 250 ms) and rate-limits stderr waiting
  diagnostics (`:log-interval-ms`, default 10 seconds). It has no aggregate
  retry cutoff, so an in-flight rotating refresh that takes longer to reach
  SQLite can commit before the store closes. It returns early without
  closing the store only when the shutdown thread is interrupted or an
  unexpected non-drain stop error occurs. External kill limits are separate
  and bound total stop time. Systemd enforces `TimeoutStopSec` (90 seconds
  by default) before sending `SIGKILL`. Any parent wrapper such as `ts-plug`
  must forward `SIGTERM` and wait for `ts-broker` to exit rather than
  sending `SIGKILL` early, or the drain loop ends before `TimeoutStopSec`.
- Socket path safety: `ts-broker.listener` refuses to unlink non-socket
  paths (including regular files, databases, symlinks, directories, and
  FIFOs) and active listeners, recovers only verified stale unix sockets,
  removes a verified stale `authorize.sock` even when Google OAuth is
  unconfigured, and removes on stop only the socket inode bound at startup.

## Upgrade and rollback

A release that adds a schema version upgrades the database when it starts.
An older release refuses to start on the newer database. To roll back from
version 4:

1. While version 4 is running, have each member disconnect their Google
   accounts and finish any pending revocations. A failed revocation can
   remain pending even after the account disappears from the list.
2. Stop the broker.
3. Run `ts-broker downgrade --db /var/lib/ts-broker/broker.db` with the
   current release. It drops the Google tables and keeps credentials,
   assignments, approvals and audit. It refuses while a Google connection,
   link or pending revocation remains.
4. Start the previous release.

## Design

| Namespace | Role |
|-----------|------|
| `ts-broker.domain` | Pure rules: request parsing, host patterns, the transition table, `decide` |
| `ts-broker.store` | SQLite in WAL mode. One writer thread runs queued commands in batches, one transaction per batch and one savepoint per command. A pool of reader connections serves reads. Schema migrations and the downgrade |
| `ts-broker.google` | Pure Google account rules: scope ceilings, what a consent does to the stored credential, effective Calendar access, calendar selection, opaque IDs |
| `ts-broker.connections` | Store commands and queries for Google connections, links, selections and pending revocations |
| `ts-broker.oauth` | Google OAuth client: the authorization URL, code exchange with ID token verification, refresh and revocation |
| `ts-broker.coordinator` | Consent flows, the access token cache, disconnect and revocation retries, between `oauth` and the store |
| `ts-broker.listener` | Bounded unix socket listener for line protocols: connection slots, line limits and deadlines, peer user, an answer to a refused connection, stop and restart |
| `ts-broker.socket` | NDJSON decide server on the unix socket |
| `ts-broker.connector` | Read-only connector server for the household swamp server |
| `ts-broker.connectors` | Authenticated `GET /api/v1/connectors` discovery builder, contract validator, and HTTP response handler |
| `ts-broker.setup` | Setup sessions and the setup socket for calendar discovery reports |
| `ts-broker.discovery` | Loopback HTTP/1.1 Swamp MCP discovery-start client and per-link session orchestration |
| `ts-broker.authorize` | Operation-bound authorization decision core, immutable audit, and local delivery state |
| `ts-broker.authorize-socket` | Bounded authorization socket for ts-egress (`connector-transport/1`) |
| `ts-broker.runtime` | Opt-in connector runtime wiring, canonical Google client loading, fail-closed startup, UI handoff, and ordered drain shutdown |
| `ts-broker.connect` | Read-only Connect catalog. Field values are dropped. |
| `ts-broker.http` | Datastar server. Each page opens one SSE stream, which re-renders from the database after each committed write. |
| `ts-broker.lib` | `defview` and `defaction`: pages and actions as vars that carry their paths |
| `ts-broker.accounts` | Member pages (`/`, `/accounts`, `/accounts/google`, `/accounts/google/<accountId>`), OAuth callback, non-picker account actions, and fixed return links |
| `ts-broker.picker` | Calendar picker shell page (`/accounts/google/<accountId>/calendar`), discovery/resume SSE stream, selection save (`POST /accounts/action/google-calendars`), and picker CSS |
| `ts-broker.pages` | Administration pages under `/admin` (approvals, credentials, catalog, assign, identities, audit) |
| `ts-broker.actions` | Administration actions, each served at `/admin/action/<name>` |
| `ts-broker.main` | Command line |

## Development

The REPL and the tests need `libsqlite3.so.0` on `LD_LIBRARY_PATH`.

```sh
bb test
bb lint
bb dev        # nREPL; (ts-broker.dev/start! dir) runs a seeded broker
              # against a fake Connect server, its UI on dir/ui.sock
```

After changing `deps.edn`, run the package's `locker` passthru from this
directory to update `deps.lock.json`. `nix build .#ts-broker` runs the
tests. `nix build .#checks.x86_64-linux.ts-broker-contract` runs
ts-egress's contract test against the packaged broker.
