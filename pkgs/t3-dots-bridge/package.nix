{
  lib,
  stdenvNoCC,
  babashka,
  clojure,
  sqlite,
  makeWrapper,
  zbar,
  clojureNixLocker,
  pkgs,
}:
let
  dependencySource = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./deps.edn
      (lib.fileset.maybeMissing ./deps.lock.json)
    ];
  };
  locked = (import "${clojureNixLocker}/default.nix" { inherit pkgs; }).lockfile {
    src = dependencySource;
    lockfile = "deps.lock.json";
  };
in
assert lib.assertMsg (lib.versionAtLeast babashka.version "1.13.226")
  "t3-dots-bridge requires Babashka 1.13.226 or newer";
stdenvNoCC.mkDerivation {
  pname = "t3-dots-bridge";
  version = "0.1.0";
  src = dependencySource;
  nativeBuildInputs = [
    clojure
    makeWrapper
  ];
  nativeInstallCheckInputs = [
    babashka
    zbar
  ];
  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    source ${locked.shellEnv}
    unset CLJ_CACHE CLJ_CONFIG XDG_CACHE_HOME XDG_CONFIG_HOME XDG_DATA_HOME
    clojure -J-Xmx1g -Srepro -Spath > classpath
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    app="$out/share/t3-dots-bridge"
    mkdir -p "$app/lib"
    cp -r ${./src} "$app/src"
    printf '{}\n' > "$app/bb.edn"
    IFS=: read -r -a entries < classpath
    classpath="$app/src"
    index=0
    for entry in "''${entries[@]}"; do
      if [ ! -e "$entry" ] || [ "$entry" = src ]; then continue; fi
      target="$app/lib/$index-$(basename "$entry")"
      cp -rL "$entry" "$target"
      classpath="$classpath:$target"
      index=$((index + 1))
    done
    printf '%s\n' "$classpath" > "$app/classpath"
    makeWrapper ${babashka}/bin/bb "$out/bin/t3-dots-bridge" \
      --prefix LD_LIBRARY_PATH : ${lib.makeLibraryPath [ sqlite ]} \
      --add-flags "--config $app/bb.edn --classpath $classpath -m t3-dots-bridge.core"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    export HOME="$TMPDIR/test-home"
    mkdir -p "$HOME"
    export LD_LIBRARY_PATH=${lib.makeLibraryPath [ sqlite ]}
    export T3_DOTS_BRIDGE_BIN="$out/bin/t3-dots-bridge"
    ${babashka}/bin/bb --config "$out/share/t3-dots-bridge/bb.edn" \
      --classpath "$(< "$out/share/t3-dots-bridge/classpath")" \
      ${../../tests/t3-dots-bridge_test.clj}
    runHook postInstallCheck
  '';

  passthru.locker = locked.commandLocker ''
    export HOME="$tmp/home"
    export GITLIBS="$HOME/.gitlibs"
    unset CLJ_CACHE CLJ_CONFIG XDG_CACHE_HOME XDG_CONFIG_HOME XDG_DATA_HOME
    ${clojure}/bin/clojure -J-Xmx1g -Srepro -P
  '';

  meta = {
    description = "Dots phone app gateway that chats with T3 Code threads";
    mainProgram = "t3-dots-bridge";
    platforms = lib.platforms.linux;
  };
}
