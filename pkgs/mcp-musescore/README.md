# mcp-musescore

`mcp-musescore` packages [ghchen99/mcp-musescore](https://github.com/ghchen99/mcp-musescore):
an MCP server, the MuseScore QML plugin it talks to, an autostart extension that
opens the plugin's panel when a score opens, and two agent skills. The MuseScore
module copies the plugin files into place and registers the server and skills
with the LLM agents; see `modules/desktop/programs/musescore.nix`.

## FastMCP 4

Upstream needs FastMCP 4, which is built on MCP SDK 2. Nixpkgs carries MCP SDK 2
but only FastMCP 3, which it marks broken against that SDK. `package.nix`
defines `fastmcp-slim` and `fastmcp` 4 in a private Python 3.13 package set, so
nothing else in the system changes. Drop them when nixpkgs reaches FastMCP 4.

`openapi-pydantic` is relaxed below FastMCP's 0.6 floor: only FastMCP's OpenAPI
provider uses it, and this server never loads that provider. FastMCP's own test
suite is skipped; the upstream suite of this server covers the parts it uses.

## Runtime folder

Upstream writes its broker log and the scores it generates beside the code,
which is read-only in the store. `runtime-dir.patch` moves that folder to
`$MCP_MUSESCORE_RUNTIME_DIR`, else `$XDG_STATE_HOME/mcp-musescore`, else
`~/.local/state/mcp-musescore`.

## Checks

The build runs the upstream test suite with `MUSESCORE_BIN=none`, which skips
only the tests that drive a real MuseScore. The install check speaks MCP over
stdio to the installed server, starts its broker into a temporary state folder
and checks the broker's `/health` answer.
