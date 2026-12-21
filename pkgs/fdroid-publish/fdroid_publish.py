"""Publish a signed APK to the private F-Droid repository."""

import argparse
import base64
import fcntl
import hashlib
import json
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

from fdroidserver import common, index
from fdroidserver.exception import FDroidException

OP_ITEM = "op://home-ops-prod/fdroid-repo"
KEY_ALIAS = "fdroid"
PASSWORD_ENV = "FDROID_KEYSTORE_PASS"

REMOTE_SCRIPT = r"""
set -eu
root=$2
cd "$root"
exec 9>.publish-lock
flock -x 9
current=none
if [ -L current ]; then current=$(readlink current); fi
if [ "$current" != "$3" ] && [ "$current" != "$4" ]; then
  echo "Remote release $current differs from this catalog. Restore the latest catalog before publishing." >&2
  exit 1
fi
case $1 in
prepare)
  mkdir -p staging releases
  printf '%s\n' "$current"
  ;;
promote)
  id=$5
  cd "$root/staging/$id"
  test -z "$(find . ! -type f ! -type d)"
  test "$(find . -type f ! -path ./SHA256SUMS | cut -c3- | sort)" = "$(cut -c67- SHA256SUMS | sort)"
  sha256sum --quiet --strict -c SHA256SUMS
  cd "$root"
  mv -T "staging/$id" "releases/$id"
  ln -sfn "releases/$id" current.new
  mv -T current.new current
  find releases -mindepth 1 -maxdepth 1 -type d -name '????????T??????Z-????????????' |
    sort | head -n -3 | while read -r old; do
      [ "$old" = "releases/$id" ] || rm -rf "$old"
    done
  find staging -mindepth 1 -maxdepth 1 -type d -name '????????T??????Z-????????????' -mtime +1 -exec rm -rf {} +
  readlink current
  ;;
esac
"""


class PublishError(Exception):
    pass


def sha256_file(path):
    digest = hashlib.sha256()
    with open(path, "rb") as f:
        for block in iter(lambda: f.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


def write_atomic(path, data):
    tmp = path.with_name(path.name + ".tmp")
    with open(tmp, "wb") as f:
        f.write(data)
        f.flush()
        os.fsync(f.fileno())
    os.replace(tmp, path)


def run(args, **kwargs):
    result = subprocess.run(args, capture_output=True, **kwargs)
    if result.returncode != 0:
        stderr = result.stderr.decode(errors="replace").strip()
        raise PublishError(f"{args[0]} failed: {stderr}")
    return result.stdout


def read_state(catalog):
    path = catalog / "state.json"
    if not path.exists():
        return {"repo_fingerprint": None, "apps": {}, "published": None}
    return json.loads(path.read_text())


def write_state(catalog, state):
    write_atomic(catalog / "state.json", json.dumps(state, indent=2, sort_keys=True).encode() + b"\n")


def inspect_apk(path):
    run(["apksigner", "verify", str(path)])
    apk = common.get_androguard_APK(str(path))
    if apk.get_attribute_value("manifest", "split") or apk.get_attribute_value(
        "manifest", "isSplitRequired"
    ) in ("true", True):
        raise PublishError(f"{path}: split APKs are not supported, publish a standalone APK")
    appid, version_code, version_name = common.get_apk_id(str(path))
    signer = common.apk_signer_fingerprint(str(path))
    if not signer:
        raise PublishError(f"{path}: no single signing certificate found")
    return {
        "appid": appid,
        "version_code": int(version_code),
        "version_name": version_name,
        "signer": signer,
        "sha256": sha256_file(path),
    }


def classify(state, apk):
    app = state["apps"].get(apk["appid"])
    if app is None:
        return "new app"
    if apk["signer"] != app["signer"]:
        raise PublishError(
            f"{apk['appid']}: signer {apk['signer']} does not match pinned signer {app['signer']}"
        )
    known = app["versions"].get(str(apk["version_code"]))
    if known is not None:
        if known["sha256"] != apk["sha256"]:
            raise PublishError(
                f"{apk['appid']} versionCode {apk['version_code']} is already published with different bytes"
            )
        return "retry"
    newest = max(int(code) for code in app["versions"])
    if apk["version_code"] < newest:
        raise PublishError(
            f"{apk['appid']}: versionCode {apk['version_code']} is lower than published {newest}"
        )
    return "new version"


def op_read(field):
    return run(["op", "read", "--no-newline", f"{OP_ITEM}/{field}"]).decode().strip()


def load_repo_key(secret_dir):
    password = op_read("password")
    expected = "".join(op_read("fingerprint").split()).replace(":", "").upper()
    keystore = secret_dir / "keystore.jks"
    fd = os.open(keystore, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(fd, "wb") as f:
        f.write(base64.b64decode(op_read("keystore")))
    env = {**os.environ, PASSWORD_ENV: password}
    cert = run(
        ["keytool", "-exportcert", "-alias", KEY_ALIAS, "-keystore", str(keystore), "-storepass:env", PASSWORD_ENV],
        env=env,
    )
    actual = hashlib.sha256(cert).hexdigest().upper()
    if actual != expected:
        raise PublishError(f"keystore certificate {actual} does not match the item fingerprint {expected}")
    return keystore, env, actual


def confirm(apk, fingerprint, state, kind):
    print(f"Package     {apk['appid']}", file=sys.stderr)
    print(f"Version     {apk['version_code']} ({apk['version_name']}), {kind}", file=sys.stderr)
    print(f"APK signer  {apk['signer']}", file=sys.stderr)
    print(f"Repo key    {fingerprint}", file=sys.stderr)
    if kind != "new app" and state["repo_fingerprint"]:
        return
    print("This pins the signer and repository key above. Type 'yes' to continue: ", end="", file=sys.stderr, flush=True)
    if sys.stdin.readline().strip() != "yes":
        raise PublishError("not confirmed")


def stage_repo(stage, catalog, state, apk, apk_path, keystore, env, repo_url):
    (stage / "repo").mkdir(parents=True)
    shutil.copytree(catalog / "metadata", stage / "metadata")
    pin = stage / "metadata" / f"{apk['appid']}.yml"
    if not pin.exists():
        pin.write_text(metadata(apk))
    for appid, app in state["apps"].items():
        for code, version in app["versions"].items():
            name = f"{appid}_{code}.apk"
            source = apk_path if (appid, int(code)) == (apk["appid"], apk["version_code"]) else catalog / "apks" / name
            if sha256_file(source) != version["sha256"]:
                raise PublishError(f"{source}: catalog digest mismatch")
            shutil.copy2(source, stage / "repo" / name)
    config = {
        "repo_url": repo_url,
        "repo_name": os.environ["FDROID_PUBLISH_REPO_NAME"],
        "repo_description": "Private household apps",
        "repo_keyalias": KEY_ALIAS,
        "keystore": str(keystore),
        "keystorepass": {"env": PASSWORD_ENV},
        "keypass": {"env": PASSWORD_ENV},
        "archive_older": 0,
    }
    fd = os.open(stage / "config.yml", os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(fd, "w") as f:
        json.dump(config, f)
    result = subprocess.run(["fdroid", "update", "--create-metadata", "--rename-apks"], cwd=stage, env=env)
    if result.returncode != 0:
        raise PublishError("fdroid update failed")


def validate(repo, fingerprint, repo_url, state):
    entry, _, signed_by = index.get_index_from_jar(str(repo / "entry.jar"), fingerprint)
    index.get_index_from_jar(str(repo / "index-v1.jar"), fingerprint, allow_deprecated=True)
    index_path = repo / entry["index"]["name"].lstrip("/")
    if sha256_file(index_path) != entry["index"]["sha256"]:
        raise PublishError("index-v2.json does not match the signed entry")
    packages = json.loads(index_path.read_text())["packages"]
    published = {
        (appid, v["manifest"]["versionCode"], v["file"]["sha256"], tuple(v["manifest"]["signer"]["sha256"]))
        for appid, package in packages.items()
        for v in package["versions"].values()
    }
    expected = {
        (appid, int(code), version["sha256"], (app["signer"],))
        for appid, app in state["apps"].items()
        for code, version in app["versions"].items()
    }
    if published != expected:
        raise PublishError(f"index does not list exactly the catalog: missing {expected - published}, extra {published - expected}")
    listed = {v["file"]["name"].lstrip("/") for package in packages.values() for v in package["versions"].values()}
    present = {str(p.relative_to(repo)) for p in repo.rglob("*.apk")}
    if listed != present:
        raise PublishError(f"unlisted or missing APKs in repo: {sorted(listed ^ present)}")
    if f"{repo_url}?fingerprint={signed_by}" not in (repo / "index.html").read_text():
        raise PublishError("index.html does not point at the repository URL and fingerprint")
    return entry["index"]["sha256"]


def export(repo, out):
    lines = []
    for path in sorted(repo.rglob("*")):
        rel = path.relative_to(repo)
        if rel.parts[0] == "status" or path.is_symlink() or not path.is_file():
            continue
        dest = out / "repo" / rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        os.link(path, dest)
        lines.append(f"{sha256_file(dest)}  repo/{rel}")
    (out / "SHA256SUMS").write_text("\n".join(lines) + "\n")


def remote(host, *args):
    command = ["ssh", host, "sh", "-s", "--", *map(shlex.quote, args)]
    result = subprocess.run(command, input=REMOTE_SCRIPT.encode(), stdout=subprocess.PIPE)
    if result.returncode:
        raise PublishError(f"SSH {args[0]} failed on {host}")
    return result.stdout.decode().strip()


def release_path(record):
    return "releases/" + record["release"] if record else "none"


def prepare(host, remote_dir, state):
    last = release_path(state["published"])
    pending = state.get("pending")
    candidate = release_path(pending) if pending else last
    current = remote(host, "prepare", remote_dir, last, candidate)
    if current == candidate and pending:
        state["published"] = pending
    elif current != last:
        raise PublishError(f"unexpected remote release: {current}")
    return current


def promote(out, host, remote_dir, release, previous):
    run([
        "rsync", "-r", "--checksum", "--perms", "--chmod=D755,F644",
        f"--link-dest={remote_dir}/current/",
        f"{out}/", f"{host}:{remote_dir}/staging/{release}/",
    ])
    current = remote(host, "promote", remote_dir, previous, previous, release)
    if current != f"releases/{release}":
        raise PublishError(f"{host}:{remote_dir}/current points at {current}, expected releases/{release}")


def metadata(apk):
    return f"AllowedAPKSigningKeys: {apk['signer']}\n"


def commit_catalog(catalog, state, apk, apk_path, kind):
    if kind == "new app":
        write_atomic(catalog / "metadata" / f"{apk['appid']}.yml", metadata(apk).encode())
    if kind != "retry":
        write_atomic(catalog / "apks" / f"{apk['appid']}_{apk['version_code']}.apk", apk_path.read_bytes())
    write_state(catalog, state)


def publish(args):
    catalog = args.catalog
    for sub in ("apks", "metadata"):
        (catalog / sub).mkdir(parents=True, exist_ok=True)
    lock = open(catalog / "lock", "w")
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError:
        raise PublishError(f"{catalog} is locked by another fdroid-publish")
    state = read_state(catalog)
    apk_path = args.apk.resolve()
    apk = inspect_apk(apk_path)
    kind = classify(state, apk)
    stage = catalog / "stage"
    shutil.rmtree(stage, ignore_errors=True)
    stage.mkdir(mode=0o700)
    try:
        with tempfile.TemporaryDirectory(dir=os.environ.get("XDG_RUNTIME_DIR")) as secret_dir:
            keystore, env, fingerprint = load_repo_key(Path(secret_dir))
            if state["repo_fingerprint"] not in (None, fingerprint):
                raise PublishError(f"repository key {fingerprint} does not match pinned {state['repo_fingerprint']}")
            confirm(apk, fingerprint, state, kind)
            new_state = json.loads(json.dumps(state))
            new_state["repo_fingerprint"] = fingerprint
            app = new_state["apps"].setdefault(apk["appid"], {"signer": apk["signer"], "versions": {}})
            app["versions"][str(apk["version_code"])] = {"sha256": apk["sha256"]}
            stage_repo(stage / "work", catalog, new_state, apk, apk_path, keystore, env, args.repo_url)
            index_sha256 = validate(stage / "work" / "repo", fingerprint, args.repo_url, new_state)
        release = time.strftime("%Y%m%dT%H%M%SZ", time.gmtime()) + "-" + index_sha256[:12]
        out = stage / "export"
        export(stage / "work" / "repo", out)
        previous = prepare(args.remote, args.remote_dir, new_state)
        new_state["pending"] = {"release": release, "index_sha256": index_sha256}
        staged_apk = out / "repo" / f"{apk['appid']}_{apk['version_code']}.apk"
        commit_catalog(catalog, new_state, apk, staged_apk, kind)
        promote(out, args.remote, args.remote_dir, release, previous)
        new_state["published"] = new_state.pop("pending")
        write_state(catalog, new_state)
    finally:
        shutil.rmtree(stage, ignore_errors=True)
    print(f"Published {apk['appid']} {apk['version_code']} as {release}")
    print(f"{args.repo_url}?fingerprint={fingerprint}")


def main():
    data_home = Path(os.environ.get("XDG_DATA_HOME") or Path.home() / ".local/share")
    parser = argparse.ArgumentParser(prog="fdroid-publish", description=__doc__)
    parser.add_argument("apk", type=Path, help="signed standalone release APK")
    parser.add_argument("--catalog", type=Path, default=data_home / "fdroid-publish", help="persistent catalog directory (default: %(default)s)")
    parser.add_argument("--repo-url", default=os.environ.get("FDROID_PUBLISH_REPO_URL"), help="repository URL ending in /repo (default: $FDROID_PUBLISH_REPO_URL)")
    parser.add_argument("--remote", default="dewey", help="SSH host that serves the repository (default: %(default)s)")
    parser.add_argument("--remote-dir", default="/var/lib/fdroid", help="repository directory on the remote (default: %(default)s)")
    args = parser.parse_args()
    if not Path(args.remote_dir).is_absolute() or Path(args.remote_dir) == Path("/"):
        parser.error("--remote-dir must be an absolute repository directory")
    if not args.repo_url or not args.repo_url.endswith("/repo"):
        parser.error("--repo-url or FDROID_PUBLISH_REPO_URL must be set and end in /repo")
    common.config = {"jarsigner": shutil.which("jarsigner")}
    try:
        publish(args)
    except (PublishError, FDroidException) as e:
        print(f"fdroid-publish: {e}", file=sys.stderr)
        sys.exit(1)


if __name__ == "__main__":
    main()
