{
  lib,
  stdenv,
  fetchurl,
  unzip,
  autoPatchelfHook,
  patchelfUnstable,
  makeWrapper,
  gtk3,
  fontconfig,
  dejavu_fonts,
  alsa-lib,
  dbus-glib,
  libxtst,
  libglvnd,
  libgbm,
  libva,
  udev,
  pciutils,
  pipewire,
  curl,
}:
stdenv.mkDerivation (final: {
  pname = "camoucat";
  version = "159.0-beta.48";

  src = fetchurl {
    url = "https://github.com/daijro/camoucat/releases/download/v${final.version}/camoucat-${final.version}-lin.x86_64.zip";
    hash = "sha256-cS5rHHSF4ECsErN0RHMMWWI7eSdiYLmbt8dylaxtFws=";
  };

  nativeBuildInputs = [
    unzip
    autoPatchelfHook
    patchelfUnstable
    makeWrapper
  ];
  buildInputs = [
    gtk3
    alsa-lib
    dbus-glib
    libxtst
  ];
  patchelfFlags = [ "--no-clobber-old-sections" ];

  dontUnpack = true;
  dontBuild = true;
  dontConfigure = true;
  installPhase = ''
    runHook preInstall
    mkdir -p "$out/bin" "$out/lib"
    app="$out/lib/camoucat"
    unzip -q "$src" -x 'fonts/M/*' 'fonts/MW/*' 'fonts/W/*' -d "$app"
    ln -s "$app/camoucat" "$out/bin/camoucat"
    runHook postInstall
  '';

  postFixup = ''
    for program in camoucat-bin camoucat; do
      wrapProgram "$out/lib/camoucat/$program" \
        --prefix LD_LIBRARY_PATH : ${
          lib.makeLibraryPath [
            libglvnd
            libgbm
            libva
            udev
            pciutils
            pipewire
            curl
          ]
        }
    done
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    export HOME="$TMPDIR"
    export FONTCONFIG_FILE=${fontconfig.out}/etc/fonts/fonts.conf
    mkdir -p "$HOME/profile" "$HOME/.local/share/fonts"
    ln -s ${dejavu_fonts}/share/fonts "$HOME/.local/share/fonts/test"
    echo '<h1>Camoucat</h1>' > "$TMPDIR/test.html"
    "$out/bin/camoucat" --version
    timeout 60 "$out/bin/camoucat" --headless --no-remote --profile "$HOME/profile" \
      --screenshot "$TMPDIR/test.png" "file://$TMPDIR/test.html"
    test -s "$TMPDIR/test.png"
    runHook postInstallCheck
  '';

  meta = {
    description = "Camoucat Firefox-based browser without the automation launcher";
    homepage = "https://github.com/daijro/camoucat";
    mainProgram = "camoucat";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    license = [
      lib.licenses.mpl20
      lib.licenses.gpl3Plus
      lib.licenses.unfree
    ];
  };
})
