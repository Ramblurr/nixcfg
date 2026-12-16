# tower

The fleet state service and its terminal dashboard: what needs you, what is
in flight, the fleet and a live log of the land queue and deploys. It is
read-only. It never lands, deploys, holds or releases. Commands show only in
an item's detail, for you to run.

## Run it by hand

Two terminals on quine, each in a checkout of nixcfg that has tower. The
service first, then the dashboard in Ghostty:

```sh
nix run .#tower -- serve    # the service, on 127.0.0.1:9092
nix run .#tower             # the dashboard
```

Once `tower` is installed, the user service runs `tower serve`, and the
dashboard is `tower`. Quit with `q`.

To look at the dashboard without the live sources, replay a fake scenario on
another port:

```sh
nix run .#tower -- serve --fake pkgs/tower/test/scenarios/needs-you.edn --port 19092
nix run .#tower -- --port 19092
```

The scenarios are `calm`, `needs-you`, `fake-down-serve` and `nixbot-old`.
`tower --help` lists every option.

## Keys

- `tab` and `shift+tab` move between NEEDS YOU, IN FLIGHT, FLEET and EVENTS.
  Sections with nothing in them are skipped.
- `j` and `k`, the arrows, `PgUp`/`PgDn`, and the mouse wheel (in EVENTS) move
  the selection. Clicking any item selects it; clicking the selected item
  toggles its detail. Clicking the EVENTS filter or paused badge cycles the
  filter or resumes the tail.
- `enter` opens the selected item's detail: the reason in full, the command,
  links and live deploy lines. With the detail open, moving the selection
  shows the next item's detail. With it closed, moving opens nothing. `esc`
  closes it.
- `d` dismisses a needs-you item that allows it: a rejected landing of yours,
  or an agent's failure nobody picked up.
- In EVENTS, `f` cycles the filter (all, problems, land, deploy). Moving up
  pauses the tail, and `g` resumes it.
- `q` quits.

## What the screen tells you

- NEEDS YOU is red when something needs you, and one dim ALL CLEAR line when
  nothing does. It turns grey with the reason when tower cannot read the
  sources its rules need, and shows the last items it knew.
- When tower or the core sources stop answering, the whole screen greys under
  a STALE bar that says how old the data is.
- `nixbot ok 3m ago` is the land queue's last probe of nixbot. A probe older
  than 30 minutes shows as `nixbot ?` with what it last said.
- In IN FLIGHT, a landing of several submissions on one candidate shows its
  oldest submission with `batch of n`, each other member on a `+` line under
  it, and one pipeline for all of them. A member stacking rejected or sent
  back keeps no link to the batch's build and no stage events from after it
  left.
- In FLEET, machines keep their alphabetical place with guests under their
  host. `↻` in violet is a pending reboot, `↓n` the landings behind main, and
  `↓n+` a count that may be higher. A batch counts as one landing.
- The "since you last looked" line in EVENTS stays put while you read. When
  the terminal gains focus again, it moves to when you left.

## Config

`~/.config/tower/config.edn` turns each attention signal on or off. All are
on by default:

```clojure
{:notify {:title              true    ; the terminal title mirrors the state
          :bell               true    ; one bell per new needs-you item
          :desktop            true    ; a desktop notification per new item (OSC 9 in Ghostty, else OSC 777)
          :focus-marks-looked true}}  ; focus moves the "since you last looked" line
```

Links need two more settings. With them, a submission's id links to its
nixbot build, or to its queue branch on GitHub before nixbot starts one, and
tower reads nixbot's builds with `nixbot-cli` every 15 s:

```clojure
{:nixbot-cli "nixbot-cli"                                         ; the default
 :nixbot     {:url "https://ci.example.com" :repo "github/owner/fleet"}
 :github     {:public "owner/nixcfg" :private "owner/fleet"}}
```

`NO_COLOR=1 tower` draws without colour. Agent names, submission ids, nixbot
builds and URLs in reasons are links (OSC 8): ctrl-click them in Ghostty.

## How it fits together

- `sources.clj` reads swamp serve, the land runner, git, the inventory,
  Prometheus, T3, nixbot's builds and the deploy connect files.
- `derive.clj`, `rules.clj` and `events.clj` turn the reads into the state,
  the needs-you list and the event log. All three are pure.
- `service.clj` polls every two seconds and pushes over server-sent events on
  `/stream`: a snapshot on connect, the state when it changes, events as
  appends, and an `event: ping` every 15 s with the sources' ages.
  `POST /looked` and `POST /dismiss` are its only writes. They take JSON
  (`Content-Type: application/json`) from a local origin.
- `view.clj` is the pure Bramble hiccup view, `(view db)`.
- `tui.clj` is the Briar app: the SSE stream reader, keymaps, mouse actions,
  and terminal effects.

The tests run in the `tower` flake check, including headless OpenTUI driver
tests through `ol.briar.test/with-driver`.
