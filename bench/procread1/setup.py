#!/usr/bin/env python3
"""Create the deterministic procread1 Git and payload fixtures."""
from __future__ import annotations

import os
import pathlib
import subprocess
import sys


OUT = pathlib.Path(sys.argv[1]).resolve()
FIXTURE = OUT / "fixture"
FIXTURE.mkdir(parents=True, exist_ok=False)
HOME = pathlib.Path(os.environ["HOME"])
TMP = pathlib.Path(os.environ["TMPDIR"])
HOME.mkdir(parents=True, exist_ok=True)
TMP.mkdir(parents=True, exist_ok=True)

env = {
    **os.environ,
    "HOME": str(HOME),
    "TMPDIR": str(TMP),
    "GIT_CONFIG_NOSYSTEM": "1",
    "GIT_CONFIG_GLOBAL": os.devnull,
    "LC_ALL": "C",
}


def git(*args: str) -> bytes:
    return subprocess.check_output(["git", *args], cwd=FIXTURE, env=env)


git("init", "-q")
git("config", "user.name", "Fixture")
git("config", "user.email", "fixture@example.invalid")

for index in range(300):
    path = FIXTURE / f"d{index // 15:02d}" / f"f{index:03d}"
    path.parent.mkdir(exist_ok=True)
    path.write_text(f"file {index}\n", encoding="ascii")
git("add", ".")
git("commit", "-qm", "one")
for number in (2, 3):
    (FIXTURE / "d00/f000").write_text(f"commit {number}\n", encoding="ascii")
    git("add", ".")
    git("commit", "-qm", str(number))
for index in range(18):
    path = FIXTURE / f"d{index // 15:02d}" / f"f{index:03d}"
    path.write_text(path.read_text(encoding="ascii") + "modified\n", encoding="ascii")
for index in range(5):
    (FIXTURE / f"untracked{index}").write_text("new\n", encoding="ascii")
git("add", "d00/f000", "d00/f001", "d00/f002")
status = git("status", "--porcelain=v2")
(OUT / "status.expected").write_bytes(status)
rows = status.decode("ascii").splitlines()
assert sum(row.startswith("1 .M ") for row in rows) == 15
assert sum(row.startswith("1 M. ") for row in rows) == 3
assert sum(row.startswith("? ") for row in rows) == 5
assert git("rev-list", "--count", "HEAD").strip() == b"3"
with (OUT / "payload").open("wb") as stream:
    block = b"abcdefghi\n" * 5000
    for _ in range(100):
        stream.write(block)
assert (OUT / "payload").stat().st_size == 5_000_000
