{
  lib,
  stdenvNoCC,
  babashka,
  fetchurl,
  jetbrains-mono,
  makeWrapper,
  woff2,
}:
let
  datastarVersion = "1.0.5";
  datastar = fetchurl {
    url = "https://cdn.jsdelivr.net/gh/starfederation/datastar@v${datastarVersion}/bundles/datastar.js";
    hash = "sha256-c4DgNEt/k32ArXDt7aHChXgXMVfuR0i+GFCZFJHZEf0=";
  };
in
stdenvNoCC.mkDerivation {
  pname = "fleet-explorer";
  version = "0.1.0";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./assets
      ./src
      ./test
    ];
  };
  nativeBuildInputs = [
    babashka
    makeWrapper
    woff2
  ];
  dontConfigure = true;
  dontPatchShebangs = true;

  buildPhase = ''
    runHook preBuild
    ${babashka}/bin/bb --config /dev/null --classpath src \
      uberscript fleet-explorer.clj -m fleet-explorer.main
    cp "${jetbrains-mono}/share/fonts/truetype/JetBrainsMono[wght].ttf" font.ttf
    woff2_compress font.ttf
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    app="$out/share/fleet-explorer"
    install -Dm644 fleet-explorer.clj "$app/fleet-explorer.clj"
    install -Dm644 assets/style.css "$app/assets/style.css"
    install -Dm644 ${datastar} "$app/assets/datastar.js"
    install -Dm644 font.woff2 "$app/assets/font.woff2"
    makeWrapper ${babashka}/bin/bb "$out/bin/fleet-explorer" \
      --set FLEET_EXPLORER_ASSETS "$app/assets" \
      --add-flags "--config /dev/null $app/fleet-explorer.clj"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    ${babashka}/bin/bb --config /dev/null --classpath src:test \
      -e "(require 'clojure.test 'fleet-explorer.model-test 'fleet-explorer.page-test) (let [r (clojure.test/run-tests 'fleet-explorer.model-test 'fleet-explorer.page-test)] (System/exit (+ (:fail r) (:error r))))"
    "$out/bin/fleet-explorer" test/fleet.json "$TMPDIR/index.html"
    grep -q 'Datastar v${datastarVersion}' "$TMPDIR/index.html"
    grep -q 'data:font/woff2;base64,d09G' "$TMPDIR/index.html"
    runHook postInstallCheck
  '';

  meta = {
    description = "One self-contained HTML page over the fleet data";
    mainProgram = "fleet-explorer";
    platforms = lib.platforms.all;
  };
}
