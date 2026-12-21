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
  version = "0.10.0";

  src = fetchurl {
    url = "https://registry.npmjs.org/@vectorize-io/hindsight-coding-agents/-/hindsight-coding-agents-${finalAttrs.version}.tgz";
    hash = "sha256-mTTa5kOPZK8RUcwcmIfQtI3LCZeaMjAvv2+26cNgNwE=";
  };

  installPhase = ''
    runHook preInstall
    mkdir -p $out/share/hindsight-coding-agents
    cp -r dist skill package.json $out/share/hindsight-coding-agents/
    runHook postInstall
  '';

  postInstall = ''
    for f in $out/share/hindsight-coding-agents/dist/*.js; do
      substituteInPlace "$f" --replace-quiet \
        'hindsight_knowledge|hindsight_knowledge_refresh)\b' \
        'hindsight_knowledge|hindsight_knowledge_refresh|t3_code_instructions|runtime_info)\b'
    done
    grep -q 't3_code_instructions|runtime_info)' $out/share/hindsight-coding-agents/dist/antigravity-hook.js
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
