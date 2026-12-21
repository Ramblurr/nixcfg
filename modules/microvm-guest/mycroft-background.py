"""Prepare the member server's runtime manifest from a reviewed prompt file."""

import hashlib
import json
import os
import sys
import tempfile
from pathlib import Path


def main():
    source, expected, zone = sys.argv[1:]
    destination = Path(os.environ["MYCROFT_BACKGROUND_TASKS_FILE"])
    limit = 64 * 1024
    try:
        fd = os.open(source, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
        with os.fdopen(fd, "rb") as stream:
            raw = stream.read(limit + 1)
        if len(raw) > limit or hashlib.sha256(raw).hexdigest() != expected:
            raise ValueError
        prompts = json.loads(raw)
        if not isinstance(prompts, dict) or prompts.keys() != {
            "dreamerPrompt",
            "reflectionPrompt",
            "mailPrompt",
        }:
            raise ValueError
        tasks = {**prompts, "timeZone": zone}
        if not all(isinstance(v, str) and v and v == v.strip() for v in tasks.values()):
            raise ValueError

        with tempfile.TemporaryDirectory(dir=destination.parent) as tmp:
            manifest = Path(tmp) / destination.name
            manifest.write_text(json.dumps(tasks), encoding="utf-8")
            manifest.chmod(0o400)
            manifest.replace(destination)
    except (OSError, ValueError, RecursionError):
        # A configured but missing manifest blocks pairing without stopping phone delivery.
        destination.unlink(missing_ok=True)
        print("Mycroft background prompts unavailable or unverified", file=sys.stderr)


if __name__ == "__main__":
    main()
