{
  lib,
  stdenvNoCC,
  fetchurl,
  git,
  nix,
  nix-update,
  writeShellScriptBin,
}:
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "hindsight-coding-agents";
  version = "0.9.0";

  src = fetchurl {
    url = "https://registry.npmjs.org/@vectorize-io/hindsight-coding-agents/-/hindsight-coding-agents-${finalAttrs.version}.tgz";
    hash = "sha256-Jwp8OCjqSIO262QUVwqZTQ7Z3l6Y1JMK0bQcHmqbuJ0=";
  };

  installPhase = ''
    runHook preInstall
    mkdir -p $out/share/hindsight-coding-agents
    cp -r dist skill package.json $out/share/hindsight-coding-agents/
    runHook postInstall
  '';

  passthru.updateScript = writeShellScriptBin "update-hindsight-coding-agents" ''
    set -euo pipefail
    cd "$(${lib.getExe git} rev-parse --show-toplevel)"
    export PATH="${
      lib.makeBinPath [
        git
        nix
        nix-update
      ]
    }:$PATH"
    exec ${lib.getExe nix-update} hindsight-coding-agents --flake \
      --override-filename pkgs/hindsight-coding-agents/package.nix "$@"
  '';

  meta = {
    description = "Hindsight long-term memory hooks, MCP server and skills for coding agents";
    homepage = "https://github.com/vectorize-io/hindsight/tree/main/hindsight-integrations/coding-agents";
    license = lib.licenses.mit;
    maintainers = [ lib.maintainers.ramblurr ];
    platforms = lib.platforms.all;
  };
})
