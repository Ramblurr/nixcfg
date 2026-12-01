# fleet-explorer

Writes one self-contained HTML page over the fleet data (`.#fleet` in
`~/nixcfg-private`): hosts and guests in a rack, networks as lanes, switches
with their cabled ports. Every name opens a details panel. Styles, Datastar
1.0.5 and the JetBrains Mono font are embedded, so the page needs no network.
Below 720px wide it switches to a one-column phone layout.

The page holds internal IPs. Never commit it, push it to a cache, or wire the
`fleet-explorer-page` output into `checks` or `ci/flake.nix`.

## Build the page

From `~/nixcfg-private`:

```sh
nix build .#fleet-explorer-page.x86_64-linux --no-link --print-out-paths
```

Open the printed path in a browser. Links to `docs/hosts/<name>.md` and
`docs/services/<name>.md` appear for every page that exists.

To view it on a phone, serve it on loopback and open the address in the T3
preview browser:

```sh
d=$(mktemp -d) && ln -s <page path> "$d/index.html"
python3 -I -m http.server 8765 --bind 127.0.0.1 --directory "$d"
```

## Run it directly

```sh
fleet-explorer [--docs <dir>] [--assets <dir>] <fleet.json> <out.html>
```

`fleet.json` comes from `nix eval --json .#fleet`. The Nix wrapper sets
`--assets` through `FLEET_EXPLORER_ASSETS`.

## Code

- `src/fleet_explorer/model.clj`: fleet JSON to the model (machines, networks,
  switches, services). Each entity has a typed selection key, such as
  `host:addams` or `net:prim`.
- `src/fleet_explorer/page.clj`: the model to HTML. A single Datastar signal,
  `$sel`, holds the open panel.
- `src/fleet_explorer/main.clj`: the command line.
- `assets/style.css`: all styles, including the phone layout.
- `test/fleet.json`: a small made-up fleet for the tests.

## Test

`nix build .#fleet-explorer` (in `~/nixcfg`) runs the unit tests and renders
`test/fleet.json`.

The browser check clicks through every view on a desktop screen and on an
emulated phone, then writes screenshots:

```sh
nix shell nixpkgs#chromedriver nixpkgs#chromium nixpkgs#babashka -c \
  bb browser-check.bb <page path> /tmp/explorer-shots
```
