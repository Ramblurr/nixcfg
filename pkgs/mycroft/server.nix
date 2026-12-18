{
  lib,
  stdenvNoCC,
  clojure,
  coreutils,
  fetchgit,
  findutils,
  git,
  jdk27,
  makeWrapper,
  clojureNixLocker,
  pkgs,
}:
let
  source = import ./source.nix { inherit fetchgit; };
  clojureWithJdk27 = clojure.override { jdk = jdk27; };
  lockerPkgs = pkgs // {
    clojure = clojureWithJdk27;
  };
  locked = (import "${clojureNixLocker}/default.nix" { pkgs = lockerPkgs; }).lockfile {
    inherit (source) src;
    lockfile = "server/deps-lock.json";
    extraPrepInputs = [ git ];
  };
in
stdenvNoCC.mkDerivation {
  pname = "mycroft-server";
  inherit (source) version src;

  nativeBuildInputs = [
    clojureWithJdk27
    coreutils
    findutils
    git
    jdk27
    makeWrapper
  ];

  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    source ${locked.shellEnv}
    export GITLIBS="$HOME/.gitlibs"
    export JAVA_HOME="${jdk27.home}"
    export JAVA_CMD="${jdk27}/bin/java"
    export JAVA_TOOL_OPTIONS="$JAVA_TOOL_OPTIONS -Djava.io.tmpdir=$TMPDIR"
    export GIT_REV="${source.rev}"
    cd server
    clojure -Srepro -X:deps prep :aliases '[:dev :test]'
    clojure -Srepro -T:build uber
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    share="$out/share/mycroft-server"
    mkdir -p "$share" "$out/bin"
    jarPath="$(find target -type f -name '*standalone.jar' -print | head -n 1)"
    cp "$jarPath" "$share/mycroft-server.jar"
    makeWrapper "${jdk27}/bin/java" "$out/bin/mycroft-server" \
      --add-flags "--enable-native-access=ALL-UNNAMED" \
      --add-flags "-jar" \
      --add-flags "$share/mycroft-server.jar"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    unset JAVA_TOOL_OPTIONS
    tmp="$(mktemp -d)"
    export HOME="$tmp"
    "$out/bin/mycroft-server" --help | grep -q "Usage: mycroft-server"
    printf 'check-token\n' > "$tmp/phone-token"
    out_pair="$(MYCROFT_PHONE_TOKEN_FILE="$tmp/phone-token" \
      MYCROFT_PUBLIC_URL="https://check.example/mycroft" \
      "$out/bin/mycroft-server" pair)"
    printf '%s\n' "$out_pair" | head -n 1 | grep -q "^mycroft://pair?v=2&url=https%3A%2F%2Fcheck\.example%2Fmycroft&token=check-token$"
    if MYCROFT_PHONE_TOKEN_FILE="$tmp/phone-token" env -u MYCROFT_PUBLIC_URL "$out/bin/mycroft-server" pair >/dev/null 2>&1; then
      echo "expected pair without URL to fail" >&2
      exit 1
    fi
    "$out/bin/mycroft-server" pair --help | grep -q -- "--check-ready"
    if MYCROFT_SOCKET="$tmp/absent.sock" "$out/bin/mycroft-server" pair --check-ready >/dev/null 2>"$tmp/ready.err"; then
      echo "expected pair --check-ready without a server to fail" >&2
      exit 1
    fi
    grep -q "initial pairing is not ready" "$tmp/ready.err"
    runHook postInstallCheck
  '';

  passthru.supportsBackgroundTasks = true;

  meta = {
    description = "The Mycroft server: the backend the Mycroft Android app talks to";
    homepage = "https://git.outskirtslabs.com/ramblurr/mycroft";
    license = lib.licenses.gpl3Only;
    mainProgram = "mycroft-server";
    platforms = lib.platforms.linux;
  };
}
