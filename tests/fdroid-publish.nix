{ pkgs }:
let
  fixtures = "${pkgs.fdroidserver.src}/tests";
in
pkgs.runCommand "fdroid-publish"
  {
    nativeBuildInputs = [
      (pkgs.fdroid-publish.override { repoName = "Test Apps"; })
      pkgs.jq
      pkgs.apksigner
      pkgs.jdk_headless
      pkgs.util-linux
    ];
  }
  ''
    set -euo pipefail
    export HOME=$PWD/home XDG_RUNTIME_DIR=$PWD/run
    mkdir -p "$HOME" "$XDG_RUNTIME_DIR" bin remote secrets
    chmod 700 "$XDG_RUNTIME_DIR"

    keytool -genkeypair -keystore repo.jks -storetype JKS -storepass repo-secret-pass -keypass repo-secret-pass \
      -alias fdroid -keyalg RSA -keysize 2048 -validity 3650 -dname CN=repo 2>/dev/null
    keytool -genkeypair -keystore wrong.jks -storetype JKS -storepass repo-secret-pass -keypass repo-secret-pass \
      -alias fdroid -keyalg RSA -keysize 2048 -validity 3650 -dname CN=wrong 2>/dev/null
    fingerprint=$(keytool -exportcert -alias fdroid -keystore repo.jks -storepass repo-secret-pass | sha256sum | cut -c1-64 | tr a-f A-F)
    base64 -w0 repo.jks > secrets/keystore
    printf repo-secret-pass > secrets/password
    printf %s "$fingerprint" > secrets/fingerprint

    for key in app other; do
      keytool -genkeypair -keystore $key.jks -storepass $key-pass -keypass $key-pass \
        -alias $key -keyalg RSA -keysize 2048 -validity 3650 -dname CN=$key 2>/dev/null
    done
    sign() {
      apksigner sign --ks $1.jks --ks-pass pass:$1-pass --out $3 "''${@:4}" ${fixtures}/repo/com.politedroid_$2.apk
    }
    sign app 3 v3.apk
    sign app 4 v4.apk
    sign app 5 v5.apk
    sign app 5 v5-collision.apk --v3-signing-enabled false
    sign app 6 v6.apk
    sign other 6 v6-other.apk
    ! cmp -s v5.apk v5-collision.apk

    cat > bin/op <<EOF
    #!${pkgs.runtimeShell}
    cat "$PWD/secrets/\''${3##*/}"
    EOF
    cat > bin/ssh <<'EOF'
    #!${pkgs.runtimeShell}
    shift
    case "$*" in
      *rsync*) [ -e "$FAIL_RSYNC" ] && exit 12 ;;
      *promote*) if [ -e "$FAIL_ACK" ]; then ${pkgs.runtimeShell} -c "$*" && exit 13; fi ;;
    esac
    exec ${pkgs.runtimeShell} -c "$*"
    EOF
    chmod +x bin/*
    export PATH=$PWD/bin:$PATH FAIL_RSYNC=$PWD/fail-rsync FAIL_ACK=$PWD/fail-ack

    publish() {
      fdroid-publish --catalog "$PWD/catalog" --repo-url https://fdroid.example.test/repo \
        --remote dewey --remote-dir "$PWD/remote" "$@" > out.log 2>&1
    }
    rejects() {
      local message=$1
      shift
      cp catalog/state.json state.before
      if publish "$@" < /dev/null; then cat out.log; echo "accepted: $*"; exit 1; fi
      grep -F "$message" out.log || { cat out.log; exit 1; }
      cmp state.before catalog/state.json
    }
    current() { readlink remote/current; }

    echo no | publish v4.apk && exit 1
    grep -F "not confirmed" out.log
    test ! -e catalog/state.json
    test ! -e remote/current

    echo yes | publish v4.apk || { cat out.log; exit 1; }
    grep -F "APK signer" out.log
    grep -F "https://fdroid.example.test/repo?fingerprint=$fingerprint" out.log
    first=$(current)
    cp -r catalog stale

    rejects "lower than published 4" v3.apk
    publish v5.apk < /dev/null || { cat out.log; exit 1; }
    second=$(current)
    test "$second" != "$first"
    publish --catalog "$PWD/stale" v4.apk < /dev/null && exit 1
    grep -F 'differs from this catalog' out.log
    test "$(current)" = "$second"
    publish v5.apk < /dev/null || { cat out.log; exit 1; }
    rejects "already published with different bytes" v5-collision.apk
    rejects "does not match pinned signer" v6-other.apk
    rejects "DOES NOT VERIFY" ${fixtures}/urzip-badsig.apk

    printf 0000 > secrets/fingerprint
    rejects "does not match the item fingerprint" v6.apk
    base64 -w0 wrong.jks > secrets/keystore
    keytool -exportcert -alias fdroid -keystore wrong.jks -storepass repo-secret-pass | sha256sum | cut -c1-64 | tr a-f A-F | tr -d '\n' > secrets/fingerprint
    rejects "does not match pinned $fingerprint" v6.apk
    base64 -w0 repo.jks > secrets/keystore
    printf %s "$fingerprint" > secrets/fingerprint

    exec 9> catalog/lock
    flock 9
    rejects "locked by another fdroid-publish" v6.apk
    exec 9>&-

    before=$(current)
    touch fail-rsync
    publish v6.apk < /dev/null && exit 1
    grep -F "rsync failed" out.log
    test "$(current)" = "$before"
    grep -F '"6"' catalog/state.json
    grep -F "''${before#releases/}" catalog/state.json
    rm fail-rsync
    touch fail-ack
    publish v6.apk < /dev/null && exit 1
    grep -F "SSH promote failed" out.log
    test "$(current)" != "$before"
    rm fail-ack
    publish v6.apk < /dev/null || { cat out.log; exit 1; }
    test "$(current)" != "$before"
    grep -F "$(current | cut -d/ -f2)" catalog/state.json

    test -z "$(ls remote/staging)"
    test "$(ls remote/releases | wc -l)" = 3
    test ! -e catalog/stage
    test -z "$(ls "$XDG_RUNTIME_DIR")"
    (cd remote/current && sha256sum --quiet --strict -c SHA256SUMS)
    live=remote/current/repo
    ls $live/*.apk | sort > apks
    printf "$live/com.politedroid_%s.apk\n" 4 5 6 > expected
    diff expected apks
    jq -e '.repo.name["en-US"] == "Test Apps"' "$live/index-v2.json"
    test ! -e $live/status
    test -z "$(find -L remote/current ! -type f ! -type d)"
    ! find remote catalog \( -name '*.jks' -o -name config.yml \) | grep .
    ! grep -rlF repo-secret-pass remote catalog
    keytool -printcert -jarfile $live/entry.jar | tr -d : | grep -F "SHA256 $fingerprint"
    grep -F "https://fdroid.example.test/repo?fingerprint=$fingerprint" $live/index.html
    oldest=remote/releases/$(ls remote/releases | head -1)
    test "$(stat -c %i $live/com.politedroid_4.apk)" = "$(stat -c %i $oldest/repo/com.politedroid_4.apk)"
    touch $out
  ''
