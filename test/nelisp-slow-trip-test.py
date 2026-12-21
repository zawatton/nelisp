#!/usr/bin/env python3
"""Slow-path tripwire (NELISP_SLOW_TRIP): off by default, log and error modes.

Run from the tree root after a build: python3 test/nelisp-slow-trip-test.py
"""
import os, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# A closure defined here runs on FX after a few calls and on the tree before.
PROBE = """
(defun slow-trip-probe (x) (let ((y (1+ x))) (* y 2)))
(dotimes (_ 50) (slow-trip-probe 3))
(princ "PROBE-DONE\\n")
"""

def run(env_extra, logfile=None):
    env = {k: v for k, v in os.environ.items() if not k.startswith("NELISP_SLOW_TRIP")}
    env.update(env_extra)
    env["NELISP_HOME"] = ROOT
    with tempfile.NamedTemporaryFile("w", suffix=".el", dir=os.path.join(ROOT, ".lane-tmp"),
                                     delete=False) as f:
        f.write(PROBE)
        probe = f.name
    try:
        p = subprocess.run(
            ["bash", "-c", "ulimit -v 8388608; exec target/nelisp --cold-load-from "
             "build/nemacs-runtime.dump --load " + probe],
            cwd=ROOT, env=env, capture_output=True, text=True, timeout=120, stdin=subprocess.DEVNULL)
    finally:
        os.unlink(probe)
    return p

def main():
    fails = []
    with tempfile.TemporaryDirectory(dir=os.path.join(ROOT, ".lane-tmp")) as d:
        log = os.path.join(d, "trip.log")
        p = run({})
        if "PROBE-DONE" not in p.stdout or p.stderr.strip():
            fails.append("default run not silent/clean: %r" % p.stderr[:200])
        p = run({"NELISP_SLOW_TRIP": "log", "NELISP_SLOW_TRIP_FILE": log})
        text = open(log).read() if os.path.exists(log) else ""
        lines = text.splitlines()
        if "PROBE-DONE" not in p.stdout:
            fails.append("log mode run failed: %r" % p.stderr[:200])
        if not any(l.startswith("fx ") or l.startswith("tree ") for l in lines):
            fails.append("log mode recorded no slow path")
        if any(l.startswith("fx ") for l in lines) and len(lines) != len(set(lines)):
            fails.append("log mode repeated a name")
        if not any(l == "tree slow-trip-probe" or l == "fx slow-trip-probe" for l in lines):
            fails.append("log mode did not name slow-trip-probe: %r" % lines[:10])
        p = run({"NELISP_SLOW_TRIP": "error"})
        if "slow path entered" not in p.stderr + p.stdout:
            fails.append("error mode did not signal: %r" % (p.stderr[:200],))
    print("SLOW-TRIP", "PASS" if not fails else "FAIL")
    for f in fails:
        print(" ", f)
    return 1 if fails else 0

if __name__ == "__main__":
    sys.exit(main())
