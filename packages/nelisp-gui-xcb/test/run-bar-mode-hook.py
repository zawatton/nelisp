#!/usr/bin/env python3
"""Compare the bar modes after a `setq' of their hooks with GNU Emacs 31.1.

run-bar-mode-hook.py EDITOR            compare with bar-mode-hook.gnu
run-bar-mode-hook.py --write GNU-EMACS  write bar-mode-hook.gnu
"""
import os
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
GOLDEN = HERE / "bar-mode-hook.gnu"


def run(editor):
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        env = dict(os.environ, HOME=home, TMPDIR=home, XDG_RUNTIME_DIR=home,
                   BMH_OUT=str(out))
        subprocess.run(["timeout", "150", "xvfb-run", "-a", "-s",
                        "-screen 0 1280x900x24", str(Path(editor).resolve()), "-Q",
                        "-l", str(HERE / "bar-mode-hook.el")], cwd=home, env=env,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                       check=False)
        return out.read_text().splitlines() if out.exists() else []


def main():
    if sys.argv[1] == "--write":
        lines = run(sys.argv[2])
        assert lines and lines[-1] == "done", lines[-3:]
        GOLDEN.write_text("\n".join(lines) + "\n")
        return
    gnu = GOLDEN.read_text().splitlines()
    ours = run(sys.argv[1])
    bad = [(a, b) for a, b in zip(gnu, ours + ["missing"] * len(gnu)) if a != b]
    for wanted, got in bad:
        print(f"GNU {wanted} | ours {got}")
    print(f"bar-mode-hook: {'FAIL' if bad else 'PASS'}, "
          f"{len(bad)} of {len(gnu)} differ")
    sys.exit(bool(bad))


if __name__ == "__main__":
    main()
