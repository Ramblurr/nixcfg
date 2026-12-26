{
  buildNpmPackage,
  camoucat,
  fetchurl,
  lib,
  makeWrapper,
  nodejs,
  unzip,
}:
let
  manifest = lib.importJSON ./mcp/package.json;
  model = import ./model.nix { inherit fetchurl; };
in
buildNpmPackage {
  pname = manifest.name;
  version = manifest.dependencies.camoucat;
  src = ./mcp;
  npmDepsHash = "sha256-tuhC/b9ADeooLAfh3jKfwkrZPZo+S412qwqrXvoLuSA=";
  env.npm_config_ignore_scripts = "true";
  dontNpmBuild = true;
  nativeBuildInputs = [
    makeWrapper
    unzip
  ];
  installPhase = ''
    runHook preInstall
    grep -F 'v${camoucat.version}' node_modules/camoucat/camoucat_pin/browser-pin.json
    mkdir -p "$out/lib" "$out/bin"
    export CAMOUCAT_FPGEN_DATA="$out/model"
    unzip -q ${model} -d "$out/model"
    sha256sum ${model} | cut -d' ' -f1 > "$out/model/.pinned-model"
    node --input-type=module -e '
      import { ensureModel, MODEL_PIN } from "fpgen-js";
      import { readFileSync } from "node:fs";
      import { createHash } from "node:crypto";
      const dir = await ensureModel({ dir: process.env.CAMOUCAT_FPGEN_DATA });
      const digest = createHash("sha256").update(readFileSync(dir + "/values.dat")).digest("hex");
      if (digest !== MODEL_PIN.decompressed_sha256["values.dat"]) throw Error("model mismatch");
    '
    mv node_modules "$out/lib/"
    makeWrapper ${lib.getExe nodejs} "$out/bin/camoucat-mcp" \
      --add-flags "$out/lib/node_modules/camoucat/cli.js mcp" \
      --set CAMOUCAT_EXECUTABLE_PATH "${camoucat}/lib/camoucat/camoucat-bin" \
      --set CAMOUCAT_FPGEN_DATA "$out/model" \
      --set CAMOUCAT_TELEMETRY 0
    runHook postInstall
  '';
  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    export HOME="$TMPDIR"
    echo '{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{}}' \
      | timeout 20 "$out/bin/camoucat-mcp" | grep -q '"session_open"'
    runHook postInstallCheck
  '';
  meta = {
    description = "Camoucat browser MCP server over stdio";
    homepage = "https://github.com/CamouBrowser/camoucore";
    mainProgram = "camoucat-mcp";
    platforms = [ "x86_64-linux" ];
    license = lib.licenses.mit;
  };
}
