{
  lib,
  fetchFromGitHub,
  makeWrapper,
  python313,
  stdenvNoCC,
}:
let
  fastmcpVersion = "4.1.6";
  fastmcpSrc = fetchFromGitHub {
    owner = "PrefectHQ";
    repo = "fastmcp";
    tag = "v${fastmcpVersion}";
    hash = "sha256-FzJkoFfmbgS/XQn+5JjegcrqMF7jTy8Wnq6jHcrCZK8=";
  };
  python = python313.override {
    self = python;
    packageOverrides = pyfinal: _pyprev: {
      fastmcp-slim = pyfinal.buildPythonPackage {
        pname = "fastmcp-slim";
        version = fastmcpVersion;
        pyproject = true;
        src = fastmcpSrc;
        sourceRoot = "${fastmcpSrc.name}/fastmcp_slim";
        build-system = [
          pyfinal.hatchling
          pyfinal.uv-dynamic-versioning
        ];
        pythonRelaxDeps = [ "openapi-pydantic" ];
        dependencies = [
          pyfinal.authlib
          pyfinal.certifi
          pyfinal.cyclopts
          pyfinal.exceptiongroup
          pyfinal.griffelib
          pyfinal.httpx2
          pyfinal.joserfc
          pyfinal.jsonref
          pyfinal.jsonschema-path
          pyfinal.mcp
          pyfinal.mcp-types
          pyfinal.openapi-pydantic
          pyfinal.opentelemetry-api
          pyfinal.packaging
          pyfinal.platformdirs
          pyfinal.py-key-value-aio
          pyfinal.pydantic
          pyfinal.pydantic-settings
          pyfinal.pyperclip
          pyfinal.python-dotenv
          pyfinal.python-multipart
          pyfinal.pyyaml
          pyfinal.rich
          pyfinal.starlette
          pyfinal.typing-extensions
          pyfinal.uncalled-for
          pyfinal.uvicorn
          pyfinal.watchfiles
          pyfinal.websockets
        ]
        ++ pyfinal.py-key-value-aio.optional-dependencies.filetree
        ++ pyfinal.py-key-value-aio.optional-dependencies.memory
        ++ pyfinal.pydantic.optional-dependencies.email;
        pythonImportsCheck = [ "fastmcp" ];
        meta.license = lib.licenses.asl20;
      };
      fastmcp = pyfinal.buildPythonPackage {
        pname = "fastmcp";
        version = fastmcpVersion;
        pyproject = true;
        src = fastmcpSrc;
        build-system = [
          pyfinal.hatchling
          pyfinal.uv-dynamic-versioning
        ];
        dependencies = [ pyfinal.fastmcp-slim ];
        doCheck = false;
        pythonImportsCheck = [ "fastmcp" ];
        meta.license = lib.licenses.asl20;
      };
    };
  };
  runtimePackages = ps: [
    ps.fastmcp
    ps.pillow
    ps.pydantic
    ps.pypdfium2
    ps.websockets
  ];
  pythonEnv = python.withPackages runtimePackages;
  checkEnv = python.withPackages (ps: runtimePackages ps ++ [ ps.pytest ]);
in
stdenvNoCC.mkDerivation {
  pname = "mcp-musescore";
  version = "0.1.0-unstable-2026-12-20";

  src = fetchFromGitHub {
    owner = "ghchen99";
    repo = "mcp-musescore";
    rev = "09253df5114a1b154b76d8ab00a1fe9e974a67f5";
    hash = "sha256-yYFqeivNaVFBHP60i/dUK2xZ0m5UpAEOs5KODSctD9w=";
  };

  patches = [ ./runtime-dir.patch ];

  nativeBuildInputs = [ makeWrapper ];

  dontBuild = true;

  doCheck = true;
  checkPhase = ''
    runHook preCheck
    HOME="$TMPDIR" XDG_STATE_HOME="$TMPDIR/state" MUSESCORE_BIN=none \
      ${checkEnv.interpreter} -m pytest -p no:cacheprovider tests
    runHook postCheck
  '';

  installPhase = ''
    runHook preInstall

    lib=$out/lib/mcp-musescore
    share=$out/share/mcp-musescore
    mkdir -p "$lib" "$share/skills"
    cp -r server.py src "$lib/"
    ${pythonEnv.interpreter} -m compileall -q --invalidation-mode unchecked-hash "$lib"

    install -Dm644 musescore-mcp-websocket.qml "$share/plugins/musescore-mcp-multi.qml"
    install -Dm644 -t "$share/plugins" mcp-dock-panel.qml MuseScoreBridgeState.js
    install -Dm644 -t "$share/extensions/mcp-autostart" autostart/manifest.json autostart/main.js
    cp -r skills/mcp-musescore skills/musescore-drum-chart "$share/skills/"
    for script in "$share"/skills/mcp-musescore/scripts/*.sh; do
      substituteInPlace "$script" \
        --replace-fail '$HOME/Downloads/mcp-musescore' "$lib" \
        --replace-fail '$repo_dir/.venv/bin/python' ${pythonEnv.interpreter}
    done
    substituteInPlace "$share/skills/mcp-musescore/scripts/check-mcp-musescore.sh" \
      --replace-fail '"$python_bin" -m compileall -q server.py src' \
        '[ ! -w "$repo_dir" ] || "$python_bin" -m compileall -q server.py src'

    makeWrapper ${pythonEnv.interpreter} $out/bin/mcp-musescore \
      --add-flags "-X utf8 $lib/server.py" \
      --set-default FASTMCP_CHECK_FOR_UPDATES off

    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    for file in \
      plugins/musescore-mcp-multi.qml plugins/mcp-dock-panel.qml plugins/MuseScoreBridgeState.js \
      extensions/mcp-autostart/manifest.json extensions/mcp-autostart/main.js \
      skills/mcp-musescore/SKILL.md skills/musescore-drum-chart/SKILL.md; do
      test -f "$out/share/mcp-musescore/$file"
    done
    HOME="$TMPDIR" XDG_STATE_HOME="$TMPDIR/state" \
      ${pythonEnv.interpreter} -I ${./install-check.py} "$out"
    runHook postInstallCheck
  '';

  passthru = { inherit pythonEnv; };

  meta = {
    description = "MCP server and MuseScore plugin for editing open scores";
    homepage = "https://github.com/ghchen99/mcp-musescore";
    license = lib.licenses.mit;
    mainProgram = "mcp-musescore";
    platforms = lib.platforms.unix;
  };
}
