"""Select the pilot guide only when every relevant Git comparison agrees."""

import json
import os
from pathlib import Path
import re
import subprocess


# Dune, opam core archives, pilot overlays and the docs build all exclude this guide.
GUIDE = "pilots/README.md"


def git(*args):
    return subprocess.check_output(["git", *args])


def commit(value):
    if not re.fullmatch(r"[0-9a-f]{40}", value) or value == "0" * 40:
        raise ValueError("missing event commit")
    return value


def guide_edit(before, after):
    change = git("diff", "--no-renames", "--name-status", "-z", before, after)
    if change.split(b"\0") != [b"M", GUIDE.encode(), b""]:
        return False
    for revision in (before, after):
        entry = git("ls-tree", revision, "--", GUIDE)
        if not entry.startswith(b"100644 blob "):
            return False
        content = git("show", f"{revision}:{GUIDE}").decode("utf-8")
        if not content.strip() or "\0" in content:
            return False
    return True


def guide_only(event_name, event, checkout):
    if event_name == "push":
        before, after = commit(event["before"]), commit(event["after"])
        if checkout != after or git("merge-base", before, after).decode().strip() != before:
            return False
        return guide_edit(before, after)
    if event_name == "pull_request":
        pr = event["pull_request"]
        base, head = commit(pr["base"]["sha"]), commit(pr["head"]["sha"])
        parents = git("show", "-s", "--format=%P", checkout).decode().split()
        if parents != [base, head]:
            return False
        bases = git("merge-base", "--all", base, head).decode().split()
        return len(bases) == 1 and guide_edit(bases[0], head) and guide_edit(base, checkout)
    return False


if __name__ == "__main__":
    try:
        event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())
        checkout = git("rev-parse", "HEAD").decode().strip()
        slim = checkout == commit(os.environ["GITHUB_SHA"]) and guide_only(
            os.environ["GITHUB_EVENT_NAME"], event, checkout
        )
    except (KeyError, OSError, TypeError, ValueError, subprocess.CalledProcessError) as error:
        print(f"Cannot establish a pilot-guide-only change ({error}). Running full CI.")
        slim = False

    suite = "guide" if slim else "full"
    print(f"Selected suite: {suite}")
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        print(f"suite={suite}", file=output)
