{
  lib,
  stdenvNoCC,
  babashka,
  fetchgit,
  makeWrapper,
}:
let
  source = import ./source.nix { inherit fetchgit; };
in
stdenvNoCC.mkDerivation {
  pname = "mycroft-mcp";
  inherit (source) version src;

  nativeBuildInputs = [ makeWrapper ];

  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    share="$out/share/mycroft-mcp"
    mkdir -p "$share" "$out/bin"
    install -m 0755 server/shim/mycroft-mcp "$share/mycroft-mcp"
    install -m 0644 server/shim/bb.edn "$share/bb.edn"
    makeWrapper "${babashka}/bin/bb" "$out/bin/mycroft-mcp" \
      --add-flags "--config" \
      --add-flags "$share/bb.edn" \
      --add-flags "$share/mycroft-mcp"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    "$out/bin/mycroft-mcp" --help | grep -q "Usage: mycroft-mcp"
    if "$out/bin/mycroft-mcp" >/dev/null 2>&1; then
      echo "expected mycroft-mcp without --port to fail" >&2
      exit 1
    fi
    runHook postInstallCheck
  '';

  meta = {
    description = "Babashka stdio MCP shim for the Mycroft server";
    homepage = "https://git.outskirtslabs.com/ramblurr/mycroft";
    license = lib.licenses.gpl3Only;
    mainProgram = "mycroft-mcp";
    platforms = lib.platforms.linux;
  };
}
