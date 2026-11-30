{
  lib,
  buildNpmPackage,
  fetchFromGitHub,
  nodejs,
}:
buildNpmPackage (finalAttrs: {
  pname = "mcp-qobuz";
  version = "1.0.1";

  src = fetchFromGitHub {
    owner = "kud";
    repo = "mcp-qobuz";
    tag = "v${finalAttrs.version}";
    hash = "sha256-D6DNtPrSJIvubYU7G6kzdzui+Ou/iekzlBhyyC52nZo=";
  };

  npmDepsHash = "sha256-JlmNtHhVUQ5QGCF3Qwswi3q1mXd8mILEXsqGwvY7um0=";
  inherit nodejs;
  env.npm_config_ignore_scripts = "true";
  npmRebuildFlags = [ "--ignore-scripts" ];

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    echo '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"check","version":"0"}}}' \
      | QOBUZ_TOKEN=check QOBUZ_APP_ID=check timeout 10 "$out/bin/mcp-qobuz" | grep -F '"serverInfo"'
    runHook postInstallCheck
  '';

  meta = {
    description = "MCP server for searching and browsing Qobuz";
    homepage = "https://github.com/kud/mcp-qobuz";
    license = lib.licenses.mit;
    mainProgram = "mcp-qobuz";
    platforms = lib.platforms.unix;
  };
})
