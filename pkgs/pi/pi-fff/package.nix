{
  buildNpmPackage,
  fetchurl,
  autoPatchelfHook,
  stdenv,
  lib,
}:

buildNpmPackage {
  pname = "pi-fff";
  version = "0.12.1";

  src = fetchurl {
    url = "https://registry.npmjs.org/@ff-labs/pi-fff/-/pi-fff-0.12.1.tgz";
    hash = "sha256-AXC26urqlzIJr/8EruMfLNFg2OrGfl6/aZOAR3ckB38=";
  };
  sourceRoot = "package";

  postPatch = ''
    cp ${./package-lock.json} package-lock.json
  '';
  npmDepsHash = "sha256-zmiY8INkzrgy6D3TF4mrGVts6v6qFj6hw/9Ko68Y5LY=";
  npmDepsFetcherVersion = 2;
  npmFlags = [ "--legacy-peer-deps" ];
  npmInstallFlags = [
    "--omit=dev"
    "--ignore-scripts"
  ];
  npmRebuildFlags = [ "--ignore-scripts" ];
  dontNpmBuild = true;

  # Both libfff_c and the ffi-rs Node addon are shipped as platform packages.
  nativeBuildInputs = [ autoPatchelfHook ];
  buildInputs = [ stdenv.cc.cc.lib ];

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    cp -r . "$out"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    node ${./smoke-test.mjs} "$out"
    runHook postInstallCheck
  '';

  meta = {
    description = "FFF-powered file search and autocomplete extension for Pi";
    homepage = "https://github.com/dmtrKovalenko/fff/tree/main/packages/pi-fff";
    license = lib.licenses.mit;
    platforms = [
      "x86_64-linux"
      "aarch64-linux"
    ];
  };
}
