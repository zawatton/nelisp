#!/usr/bin/env python3
"""Measure the first native-compile-async call in fresh processes."""
import argparse
import json
import os
from pathlib import Path
import statistics
import subprocess
import tempfile


NO_CACHE = "Cannot find suitable directory for output in"


def measure(command, reinit, writable):
    with tempfile.TemporaryDirectory(prefix="nca-") as home:
        source = Path(home, "nca.el")
        source.write_text("(defun nca-leaf () 17)\n;" + "x" * (512 * 1024) + "\n")
        cache = Path(home, "cache")
        cache.mkdir(mode=0o755 if writable else 0o555)
        if os.access(cache, os.W_OK) != writable:
            raise RuntimeError(f"Cannot set up cache permissions for {cache}")
        expected = "nil" if writable else json.dumps(NO_CACHE)
        form = f"""
(progn {reinit}
  (let* ((native-comp-eln-load-path (list {json.dumps(str(cache))}))
         (start (float-time))
         (result (condition-case err
                     (native-compile-async {json.dumps(str(source))})
                   (error (cadr err))))
         (elapsed (- (float-time) start))
         (expected {expected}))
    (unless (if expected (and (stringp result) (string-prefix-p expected result))
              (null result))
      (error "Unexpected enqueue result %S" result))
    (princ (format "%.9f" elapsed))
    (terpri))
  (kill-emacs 0))
"""
        env = dict(os.environ, HOME=home, TMPDIR=home,
                   XDG_CACHE_HOME=home, XDG_CONFIG_HOME=home, XDG_DATA_HOME=home)
        output = subprocess.check_output([*command, "--eval", form], env=env,
                                         stdin=subprocess.DEVNULL, text=True, timeout=30)
        return float(output.strip())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--gnu", required=True, type=Path)
    parser.add_argument("--reader", required=True, type=Path)
    parser.add_argument("--dump", required=True, type=Path)
    parser.add_argument("--samples", type=int, default=7)
    args = parser.parse_args()
    if args.samples < 1:
        parser.error("--samples must be positive")
    slow = False
    for writable in (False, True):
        gnu, nelisp = [], []
        for _ in range(args.samples):
            gnu.append(measure([str(args.gnu.resolve()), "-Q", "--batch"], "", writable))
            nelisp.append(measure([str(args.reader.resolve()), "--cold-load-from",
                                   str(args.dump.resolve())], "(nemacs-runtime-dump-reinit)",
                                  writable))
        gnu_ms = 1000 * statistics.median(gnu)
        nelisp_ms = 1000 * statistics.median(nelisp)
        mode = "writable" if writable else "unwritable"
        print(f"nca {mode}: GNU {gnu_ms:.2f} ms, NeLisp {nelisp_ms:.2f} ms, "
              f"{nelisp_ms / gnu_ms:.2f}x ({args.samples} fresh processes each)")
        slow |= nelisp_ms > 2 * gnu_ms
    return slow


if __name__ == "__main__":
    raise SystemExit(main())
