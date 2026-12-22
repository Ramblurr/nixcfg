{
  lib,
  stdenvNoCC,
  fetchgit,
  makeWrapper,
  camoucat-launcher,
  fontconfig,
  dejavu_fonts,
}:
let
  source = import ./source.nix { inherit fetchgit; };
  inherit (camoucat-launcher.passthru)
    camoucat
    executablePath
    python3
    pythonPackage
    ;
  mycroftBrowserLib = python3.pkgs.buildPythonPackage {
    pname = "mycroft-browser";
    inherit (source) version src;
    sourceRoot = "${source.src.name}/browser";
    pyproject = true;
    build-system = [ python3.pkgs.setuptools ];
    dependencies = [ pythonPackage ];
    pythonImportsCheck = [
      "mycroft_browser"
      "mycroft_browser.cli"
      "mycroft_browser.daemon"
    ];
    checkPhase = ''
      runHook preCheck
      python -m unittest discover -s tests/unit -t . -v
      runHook postCheck
    '';
  };
  pythonEnv = python3.withPackages (_: [ mycroftBrowserLib ]);
in
stdenvNoCC.mkDerivation {
  pname = "mycroft-browser";
  inherit (source) version src;
  sourceRoot = "${source.src.name}/browser";

  nativeBuildInputs = [ makeWrapper ];

  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/bin"
    ln -s "${pythonEnv}/bin/browser" "$out/bin/browser"
    makeWrapper "${pythonEnv}/bin/browser-daemon" "$out/bin/browser-daemon" \
      --set CAMOUCAT_EXECUTABLE_PATH "${executablePath}"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    unset PYTHONPATH NIX_PYTHONPATH
    "$out/bin/browser" --help | grep -q "usage: browser"
    "$out/bin/browser-daemon" --help | grep -q "usage: browser-daemon"
    export HOME="$TMPDIR/home"
    export FONTCONFIG_FILE=${fontconfig.out}/etc/fonts/fonts.conf
    export MYCROFT_BROWSER_STATE_DIR="$TMPDIR/s"
    export MYCROFT_BROWSER_RUNTIME_DIR="$TMPDIR/r"
    export MYCROFT_BROWSER_WORKSPACE_DIR="$TMPDIR/w"
    mkdir -p "$HOME/.local/share/fonts" "$MYCROFT_BROWSER_WORKSPACE_DIR"
    chmod 0700 "$MYCROFT_BROWSER_WORKSPACE_DIR"
    ln -s ${dejavu_fonts}/share/fonts "$HOME/.local/share/fonts/test"
    timeout 90 ${python3.interpreter} - "$out/bin/browser-daemon" "$out/bin/browser" "$MYCROFT_BROWSER_RUNTIME_DIR/browser.sock" "$MYCROFT_BROWSER_WORKSPACE_DIR" <<'PY'
    import json
    import re
    import signal
    import socket
    import stat
    import subprocess
    import sys
    import time
    from pathlib import Path
    from tests.live.site import Site

    daemon_bin, cli_bin, sock_path, workspace = sys.argv[1:5]
    ws = Path(workspace)
    payload = b"nix-install-check-upload-payload"
    (ws / "upload.txt").write_bytes(payload)

    def run_cli(*args):
        res = subprocess.run([cli_bin, *args], cwd=ws, capture_output=True, text=True, timeout=30)
        if res.returncode != 0:
            raise AssertionError(f"browser {args} failed ({res.returncode}): {res.stdout}\n{res.stderr}")
        return res.stdout

    def ref_for(snap, role, name):
        m = re.search(rf'- {role} "{re.escape(name)}"[^\n]*\[ref=((?:f\d+)?e\d+)\]', snap)
        assert m, f'missing {role} "{name}" in:\n{snap}'
        return "@" + m[1]

    site = Site()
    daemon = subprocess.Popen([daemon_bin, "--headless"], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    try:
        deadline = time.monotonic() + 30
        while time.monotonic() < deadline:
            if daemon.poll() is not None:
                out = daemon.stdout.read()
                raise AssertionError(f"daemon exited {daemon.returncode}: {out}")
            try:
                with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as s:
                    s.connect(sock_path)
                break
            except OSError:
                time.sleep(0.1)
        else:
            raise AssertionError("timed out waiting for browser-daemon socket")

        run_cli("open", f"{site.url}/transfer/smoke")
        title = run_cli("get", "title").strip()
        assert title == "transfer smoke", f"unexpected title: {title!r}"
        snap = run_cli("snapshot")
        dl = json.loads(run_cli("--json", "download", ref_for(snap, "link", "Download report"), "report.csv"))
        assert dl["success"], dl
        downloaded = ws / "report.csv"
        assert downloaded.read_bytes() == b"name,value\nsmoke,42\n"
        assert stat.S_IMODE(downloaded.stat().st_mode) == 0o600
        run_cli("upload", ref_for(snap, "button", "Single"), "upload.txt")
        run_cli("click", ref_for(snap, "button", "Send"))
        run_cli("wait", "--url", "**/upload/smoke")
        assert run_cli("get", "title").strip() == "uploaded smoke"
        assert len(site.uploads) == 1 and payload in site.uploads[0][2]
    finally:
        site.close()
        daemon.send_signal(signal.SIGTERM)
        try:
            out, _ = daemon.communicate(timeout=20)
        except subprocess.TimeoutExpired:
            daemon.kill()
            daemon.communicate()
            raise AssertionError("browser-daemon did not exit cleanly on SIGTERM")
        if daemon.returncode != 0:
            raise AssertionError(f"browser-daemon exited {daemon.returncode}: {out}")
    PY
    runHook postInstallCheck
  '';

  meta = {
    description = "Persistent Camoucat browser daemon and CLI for Mycroft wrights";
    homepage = "https://git.outskirtslabs.com/ramblurr/mycroft";
    license = lib.licenses.gpl3Only;
    mainProgram = "browser";
    platforms = camoucat.meta.platforms;
  };
}
