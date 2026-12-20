#!/usr/bin/env python3
"""Compare window starts after a jump with GNU Emacs 31.1.

run-centered-start.py EDITOR            compare with centered-start.gnu
run-centered-start.py --write GNU-EMACS  write centered-start.gnu

The rows depend on the CJK fallback font, so the golden file names it, and the
check is skipped (status 77) where fontconfig does not offer that font.
"""
import os
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
GOLDEN = HERE / "centered-start.gnu"


def run(editor):
    with tempfile.TemporaryDirectory() as home:
        out = Path(home) / "out"
        env = dict(os.environ, HOME=home, TMPDIR=home, XDG_RUNTIME_DIR=home,
                   CS_OUT=str(out))
        subprocess.run(["timeout", "150", "xvfb-run", "-a", "-s",
                        "-screen 0 1280x900x24", str(Path(editor).resolve()), "-Q",
                        "-l", str(HERE / "centered-start.el")], cwd=home, env=env,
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
    family = gnu[0].split(" ", 1)[1]
    fonts = subprocess.run(["fc-list", ":", "family"], capture_output=True,
                           text=True, check=False).stdout
    if family not in fonts:
        print(f"centered-start: SKIP, font {family} is not installed")
        sys.exit(77)
    ours = run(sys.argv[1])
    bad = [(a, b) for a, b in zip(gnu[1:], ours[1:] + ["missing"] * len(gnu)) if a != b]
    for wanted, got in bad[:20]:
        print(f"GNU {wanted} | ours {got}")
    print(f"centered-start: {'FAIL' if bad else 'PASS'}, "
          f"{len(bad)} of {len(gnu) - 1} differ")
    sys.exit(bool(bad))


if __name__ == "__main__":
    main()
