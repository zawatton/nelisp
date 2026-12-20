#!/usr/bin/env python3
"""Check C-n straight after org-overview, with colours on, in a GUI frame.

run-folded-motion.py EDITOR

As in GNU Emacs, only what becomes visible may be fontified.  The window does
not scroll here, so the steps after the first must fontify nothing, and from
the third on each may retire at most LIMIT_M million user instructions.  Needs
xvfb-run and permission to count the instructions of an own process
(kernel.perf_event_paranoid <= 2); without that the check fails.
"""
import ctypes
import os
import struct
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
LIMIT_M = 60
STEPS = 12


def open_counter(pid):
    attr = bytearray(128)
    # Hardware instructions, without the kernel and the hypervisor.
    struct.pack_into("<IIQQQQQ", attr, 0, 0, 128, 1, 0, 0, 0, (1 << 5) | (1 << 6))
    libc = ctypes.CDLL(None, use_errno=True)
    fd = libc.syscall(298, (ctypes.c_char * 128).from_buffer(attr), pid, -1, -1, 0)
    if fd < 0:
        sys.exit(f"cannot count instructions: {os.strerror(ctypes.get_errno())}")
    return fd


def main():
    editor = str(Path(sys.argv[1]).resolve())
    with tempfile.TemporaryDirectory() as home:
        out, mark = Path(home) / "out", Path(home) / "mark"
        out.touch()
        env = {"PATH": os.environ["PATH"], "HOME": home, "TMPDIR": home,
               "XDG_RUNTIME_DIR": home, "LANG": "C.UTF-8",
               "FM_OUT": str(out), "FM_MARK": str(mark)}
        if "NELISP_GNU_LISP" in os.environ:
            env["NELISP_GNU_LISP"] = os.environ["NELISP_GNU_LISP"]
        process = subprocess.Popen(
            ["timeout", "120", "xvfb-run", "-a", "-s", "-screen 0 1280x900x24",
             editor, "-Q", "-l", str(HERE / "folded-motion.el")],
            cwd=home, env=env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        seen, counter, counts = "", None, {}
        while process.poll() is None:
            time.sleep(0.002)
            text = mark.read_text() if mark.exists() else ""
            if not text or text == seen:
                continue
            # Let the editor reach its sleep.
            time.sleep(0.01)
            seen = mark.read_text()
            if seen.startswith("pid "):
                counter = open_counter(int(seen[4:]))
            elif counter is not None:
                counts[seen] = struct.unpack("<Q", os.read(counter, 8))[0]
        lines = out.read_text(encoding="utf-8").splitlines()
    if lines[-1:] != ["DONE"] or lines[0] != "colours t":
        sys.exit(f"the probe did not finish with colours: {lines[:1]} {lines[-1:]}")
    failed = 0
    for i, line in enumerate(lines[1:-1]):
        if f"{i} a" not in counts or f"{i} b" not in counts:
            sys.exit(f"step {i} was not counted")
        work = (counts[f"{i} b"] - counts[f"{i} a"]) / 1e6
        calls = int(line.split()[-1])
        bad = (i >= 1 and calls > 0) or (i >= 2 and work > LIMIT_M)
        failed += bad
        print(f"{line}, {work:.1f}M instructions{'  FAIL' if bad else ''}")
    if len(lines) != STEPS + 2:
        sys.exit(f"{len(lines) - 2} of {STEPS} steps")
    print(f"folded-motion: {'FAIL' if failed else 'PASS'}, {failed} of {STEPS} steps bad")
    sys.exit(bool(failed))


if __name__ == "__main__":
    main()
