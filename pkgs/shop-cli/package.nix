{
  lib,
  stdenvNoCC,
  fetchurl,
  nodejs,
  makeWrapper,
}:
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "shop-cli";
  version = "1.4.0";

  src = fetchurl {
    url = "https://registry.npmjs.org/@shopify/shop/-/shop-${finalAttrs.version}.tgz";
    hash = "sha256-GUWymMJVvOF3Lc6K88IF6Uca/E+81ZK8LIP+ZrQD6qE=";
  };

  nativeBuildInputs = [
    makeWrapper
  ];

  dontBuild = true;

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/lib/shop-cli"
    cp -r bin lib skills package.json README.md LICENSE "$out/lib/shop-cli/"
    makeWrapper ${lib.getExe nodejs} "$out/bin/shop" \
      --add-flags "$out/lib/shop-cli/bin/shop.mjs"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    "$out/bin/shop" --version | grep -F '${finalAttrs.version}'
    "$out/bin/shop" --help > /dev/null
    runHook postInstallCheck
  '';

  meta = {
    description = "Shop for agents: product discovery, checkout, and Shop order tracking across millions of stores";
    homepage = "https://github.com/Shopify/shop";
    license = lib.licenses.mit;
    mainProgram = "shop";
    platforms = lib.platforms.unix;
  };
})
