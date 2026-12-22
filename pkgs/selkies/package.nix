{
  lib,
  rustPlatform,
  buildNpmPackage,
  fetchFromGitHub,
  fetchFromGitLab,
  runCommand,
  pkg-config,
  cmake,
  nasm,
  perl,
  aws-lc,
  dav1d,
  libde265,
  libdrm,
  libgbm,
  libGL,
  libinput,
  libjpeg_turbo,
  libpulseaudio,
  libvpx,
  libxkbcommon,
  pixman,
  svt-av1,
  systemdLibs,
  wayland,
  x264,
  x265,
}:
let
  version = "2.3.1";

  tagged = fetchFromGitHub {
    owner = "selkies-project";
    repo = "selkies";
    tag = version;
    hash = "sha256-+T54UXIoqd7KVGVVzaxzVeKxzeezEkmE4UqlxOgyhsY=";
  };

  src = runCommand "selkies-${version}-source" { } ''
    cp -r ${tagged} $out
    chmod -R u+w $out
    sh $out/infra/packaging/stamp-version.sh $out ${version}
  '';

  x264-selkies = x264.overrideAttrs (old: {
    version = "0-unstable-selkies-${version}";
    src = fetchFromGitLab {
      domain = "code.videolan.org";
      owner = "videolan";
      repo = "x264";
      rev = "b35605ace3ddf7c1a5d67a2eb553f034aef41d55";
      hash = "sha256-hGfMPLiEP9X6O5GvlDDY8tALQuG7wuveN1SN5M5IKMs=";
    };
    postPatch = (old.postPatch or "") + ''
      for patch in ${src}/crates/pixelflux/patches/x264/*.patch; do
        patch -p1 < "$patch"
      done
    '';
  });

  webCore = buildNpmPackage {
    pname = "selkies-web-core";
    inherit version src;
    sourceRoot = "${src.name}/web/selkies-web-core";
    npmDepsHash = "sha256-8Tq8FRLGDhpY/v0Elj8Nt1LUf+AuOqe7LQ0VVuLRx6g=";
    npmRebuildFlags = [ "--ignore-scripts" ];
    npmBuildFlags = [ "--ignore-scripts" ];
    installPhase = ''
      runHook preInstall
      mkdir $out
      cp -r dist node_modules $out
      runHook postInstall
    '';
  };

  web = buildNpmPackage {
    pname = "selkies-web";
    inherit version src;
    sourceRoot = "${src.name}/web/selkies-dashboard";
    npmDepsHash = "sha256-M6K9Y2qmUwYXLDCWqoJhZOA9Kyq9KvM9QyDXD8CtYfo=";
    npmRebuildFlags = [ "--ignore-scripts" ];
    env.SELKIES_INJECT = "1";
    postUnpack = ''
      chmod -R u+w ${src.name}/web/selkies-web-core
      cp -r ${webCore}/dist ${src.name}/web/selkies-web-core/dist
      ln -s ${webCore}/node_modules ${src.name}/web/selkies-web-core/node_modules
    '';
    installPhase = ''
      runHook preInstall
      cp -r dist $out
      chmod -R u+w $out
      # The bundle carries Inter's font files, so it carries their OFL notice.
      cp node_modules/@fontsource-variable/inter/LICENSE $out/assets/inter-LICENSE.txt
      printf '%s' '{"name":"Selkies","short_name":"Selkies","display":"fullscreen","background_color":"#000000","theme_color":"#000000","icons":[{"src":"icon-512.png","type":"image/png","sizes":"512x512"}],"start_url":"."}' > $out/manifest.json
      cp ../../docs/assets/logo/icon-512x512.png $out/icon-512.png
      cp ../../docs/assets/logo/favicon.ico $out/favicon.ico
      runHook postInstall
    '';
  };
in
rustPlatform.buildRustPackage {
  pname = "selkies";
  inherit version src;

  cargoHash = "sha256-0q4hXa2FRuy/1V9SdM/I1zZ9/l9zu08lHjIf7JQvpLM=";
  cargoBuildFlags = [
    "--package"
    "selkies"
  ];

  nativeBuildInputs = [
    pkg-config
    cmake
    nasm
    perl
    rustPlatform.bindgenHook
  ];

  buildInputs = [
    aws-lc
    dav1d
    libde265
    libdrm
    libgbm
    libGL
    libinput
    libjpeg_turbo
    libpulseaudio
    libvpx
    libxkbcommon
    pixman
    svt-av1
    systemdLibs
    wayland
    x264-selkies
    x265
  ];

  dontUseCmakeConfigure = true;

  env.SELKIES_WEB_DIST = web;

  doCheck = false;

  postFixup = ''
    patchelf --add-rpath ${lib.makeLibraryPath [ wayland ]} $out/bin/selkies
  '';

  postInstall = ''
    install -Dm644 LICENSE $out/share/licenses/selkies/LICENSE
    install -Dm644 ${web}/assets/inter-LICENSE.txt $out/share/licenses/selkies/inter-LICENSE.txt
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    $out/bin/selkies --version | tee version.txt
    files=$(find ${web} -type f | wc -l)
    grep -qxF "selkies ${version} (pixelflux ${version} (software h264=x264,vp8=libvpx,vp9=libvpx,av1=svt-av1,h265=x265), pcmflux ${version})" version.txt
    grep -qxF "web client: embedded ($files files)" version.txt
    patchelf --print-needed $out/bin/selkies | grep -qx 'libx264.so.165'
    patchelf --print-rpath $out/bin/selkies | tr : '\n' | grep -qxF ${lib.getLib x264-selkies}/lib
    nm -D --defined-only ${lib.getLib x264-selkies}/lib/libx264.so.165 | grep -qw x264_encoder_release_input
    for notice in ${web}/assets/inter-LICENSE.txt $out/share/licenses/selkies/inter-LICENSE.txt; do
      grep -qF 'The Inter Project Authors' $notice
      grep -qF 'SIL OPEN FONT LICENSE Version 1.1' $notice
    done
    ls ${web}/assets/inter-*.woff2 > /dev/null
    runHook postInstallCheck
  '';

  passthru = {
    inherit web;
    x264 = x264-selkies;
  };

  meta = {
    description = "Low-latency Linux remote desktop streamed to a web browser";
    homepage = "https://github.com/selkies-project/selkies";
    license = [
      lib.licenses.mpl20
      lib.licenses.gpl2Plus
    ];
    mainProgram = "selkies";
    platforms = [ "x86_64-linux" ];
  };
}
