#!/usr/bin/env python3
"""Measure the first native-compile-async call in fresh processes."""
import argparse
import json
import os
from pathlib import Path
import statistics
import subprocess
import tempfile


def measure(command, reinit):
    with tempfile.TemporaryDirectory(prefix="nca-") as home:
        source = Path(home, "nca.el")
        source.write_text(";;; -*- lexical-binding: t; -*-\n(defun nca-leaf () 17)\n")
        form = f"""
(progn {reinit}
  (let* ((start (float-time))
         (result (native-compile-async {json.dumps(str(source))}))
         (elapsed (- (float-time) start)))
    (unless (null result) (error "Unexpected enqueue result %S" result))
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
    gnu, nelisp = [], []
    for _ in range(args.samples):
        gnu.append(measure([str(args.gnu.resolve()), "-Q", "--batch"], ""))
        nelisp.append(measure([str(args.reader.resolve()), "--cold-load-from",
                               str(args.dump.resolve())], "(nemacs-runtime-dump-reinit)"))
    gnu_ms = 1000 * statistics.median(gnu)
    nelisp_ms = 1000 * statistics.median(nelisp)
    print(f"nca GNU {gnu_ms:.2f} ms, NeLisp {nelisp_ms:.2f} ms, "
          f"{nelisp_ms / gnu_ms:.2f}x ({args.samples} fresh processes each)")
    return nelisp_ms > 2 * gnu_ms


if __name__ == "__main__":
    raise SystemExit(main())
