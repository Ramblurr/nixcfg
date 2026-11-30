{
  lib,
  buildNpmPackage,
  stdenv,
  fetchFromGitHub,
  nodejs,
  makeWrapper,
  libsecret,
  kud-qobuz,
}:
buildNpmPackage {
  pname = "mcp-qobuz";
  version = "1.0.1-unstable-2026-11-30";

  src = fetchFromGitHub {
    owner = "Ramblurr";
    repo = "mcp-qobuz";
    rev = "d6f4940911b8a4804d85ba907d5e970d4aa6a910";
    hash = "sha256-CPfoWdEJdBOhS5yH2EvyX7fPD4pxMTaTFUQVNgsdgI8=";
  };

  npmDepsHash = "sha256-0q9rtmderc2czTMibYDhTFKDXSgNuO+QKrkPAK+EpXU=";
  inherit nodejs;
  env.npm_config_ignore_scripts = "true";
  npmRebuildFlags = [ "--ignore-scripts" ];

  nativeBuildInputs = [ makeWrapper ];

  postInstall = ''
    rm -rf "$out/lib/node_modules/@kud/mcp-qobuz/node_modules/@kud/qobuz"
    ln -s ${kud-qobuz}/lib/node_modules/@kud/qobuz "$out/lib/node_modules/@kud/mcp-qobuz/node_modules/@kud/qobuz"
  ''
  + lib.optionalString stdenv.hostPlatform.isLinux ''
    wrapProgram "$out/bin/mcp-qobuz" --prefix PATH : ${lib.makeBinPath [ libsecret ]}
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    echo '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"check","version":"0"}}}' \
      | QOBUZ_TOKEN=check QOBUZ_APP_ID=check timeout 10 "$out/bin/mcp-qobuz" | grep -F '"serverInfo"'
  ''
  + lib.optionalString stdenv.hostPlatform.isLinux ''
    output=$(HOME="$TMPDIR" "$out/bin/mcp-qobuz" < /dev/null 2>&1 || true)
    grep -F 'Could not reach the Secret Service (secret-tool:' <<< "$output"
  ''
  + ''
    runHook postInstallCheck
  '';

  meta = {
    description = "MCP server for searching and browsing Qobuz";
    homepage = "https://github.com/kud/mcp-qobuz";
    license = lib.licenses.mit;
    mainProgram = "mcp-qobuz";
    platforms = lib.platforms.unix;
  };
}
