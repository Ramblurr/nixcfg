{
  lib,
  stdenv,
  stdenvNoCC,
  babashka,
  coreutils,
  fetchurl,
  fetchzip,
  git,
  libxcb,
  makeWrapper,
  nix,
  unzip,
  wayland,
}:
let
  brambleRev = "9caf8d781b880c148159d813bffd4cd0ab765be5";
  bramble = fetchzip {
    url = "https://git.outskirtslabs.com/ol/bramble/archive/${brambleRev}.tar.gz";
    hash = "sha256-0K3bCoC1sdwxhVh67xymrF/j2w2bQRZYv0WnWtXRrBk=";
  };
  opentui-native = stdenvNoCC.mkDerivation (finalAttrs: {
    pname = "opentui-native";
    version = "0.9.17";
    src = fetchurl {
      url = "https://github.com/anomalyco/opentui/releases/download/v${finalAttrs.version}/opentui-native-v${finalAttrs.version}-linux-x64.zip";
      hash = "sha256-GwtgghGSq+hDrLqFWdRTxi3fvfEWgMLL3200KQA5+xk=";
    };
    nativeBuildInputs = [ unzip ];
    sourceRoot = ".";
    dontStrip = true;
    dontPatchELF = true;
    installPhase = ''
      runHook preInstall
      install -Dm755 libopentui.so -t $out/lib
      install -Dm644 opentui.h -t $out/include
      runHook postInstall
    '';
  });
  opentuiLibPath = "${opentui-native}/lib/libopentui.so";
  nativeLibraryPath = lib.makeLibraryPath [
    stdenv.cc.cc.lib
    wayland
    libxcb
    opentui-native
  ];
  brambleClasspath = lib.concatStringsSep ":" [
    "${bramble}/libs/tendril/src"
    "${bramble}/libs/tendril/resources"
    "${bramble}/libs/bramble/src"
    "${bramble}/libs/briar/src"
    "${bramble}/libs/briar/resources"
  ];
  deploySrc = lib.fileset.toSource {
    root = ../deploy;
    fileset = ../deploy/src;
  };
in
stdenvNoCC.mkDerivation {
  pname = "tower";
  version = "0.2.0";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = ./src;
  };
  nativeBuildInputs = [ makeWrapper ];
  dontConfigure = true;
  dontBuild = true;
  installPhase = ''
    runHook preInstall
    mkdir -p "$out/share"
    cp -r src "$out/share/tower"
    makeWrapper ${babashka}/bin/bb "$out/bin/tower" \
      --set OPENTUI_LIB_PATH "${opentuiLibPath}" \
      --prefix LD_LIBRARY_PATH : "${nativeLibraryPath}" \
      --suffix PATH : ${
        lib.makeBinPath [
          coreutils
          git
          nix
        ]
      } \
      --add-flags "--config /dev/null --classpath $out/share/tower:${deploySrc}/src:${brambleClasspath} -m nixcfg.tower.main"
    runHook postInstall
  '';
  passthru = {
    inherit
      bramble
      brambleRev
      brambleClasspath
      deploySrc
      opentui-native
      opentuiLibPath
      nativeLibraryPath
      ;
  };
  meta = {
    description = "Fleet state service and terminal dashboard";
    mainProgram = "tower";
    platforms = lib.platforms.linux;
  };
}
