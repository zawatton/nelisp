#!/usr/bin/env python3
"""Run a command and report every child that a signal killed.

    python3 tools/ai/child-exit-report.py [--timeout S] [--binary ELF] -- CMD...

A `thread-spawn' or `nelisp-thread-spawn' worker is a clone without
CLONE_THREAD: when it dies of a fault, only it dies, the shell never sees a
status and the joiner waits for ever.  This runner follows every clone and
fork with strace and prints one line per process that a signal ended:

    child-exit-report: pid 812 killed by SIGSEGV addr=0x1536aa400000
        ip=0x227a4c7 nl_gc_conserv_scan_range+391

(one line in the output).  The symbol needs `nm' and --binary (default:
$NEMACS_NELISP).  After --timeout seconds the whole process group is killed,
which also ends workers that outlived their parent.

Exit status: 3 if a signal killed a child of the command, else 124 on
timeout, else the command's own status.  77 if strace is missing.
"""

import argparse
import bisect
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile

FAULT = re.compile(r"^(\d+)\s+(?:\[\s*([0-9a-f?]+)\]\s+)?--- (SIG\w+) \{(.*)\} ---")
KILLED = re.compile(r"^(\d+)\s+(?:\[\s*[0-9a-f?]+\]\s+)?\+\+\+ killed by (SIG\w+)")
ADDR = re.compile(r"si_addr=(0x[0-9a-f]+|NULL)")


def symbols(binary):
    if not binary or not shutil.which("nm"):
        return [], []
    out = subprocess.run(["nm", "-n", "--defined-only", binary],
                         capture_output=True, text=True).stdout
    table = []
    for line in out.splitlines():
        parts = line.split()
        if len(parts) == 3 and parts[1] in "tTwW":
            table.append((int(parts[0], 16), parts[2]))
    return [a for a, _ in table], [n for _, n in table]


def symbolize(ip, addresses, names):
    i = bisect.bisect_right(addresses, ip) - 1
    return "%s+%d" % (names[i], ip - addresses[i]) if i >= 0 else "?"


def report(log, binary):
    """Return one line for each process in LOG that a signal killed."""
    faults, killed = {}, []
    with open(log, errors="replace") as lines:
        for line in lines:
            m = FAULT.match(line)
            if m:
                faults[(m.group(1), m.group(3))] = (m.group(2), m.group(4))
                continue
            m = KILLED.match(line)
            if m:
                killed.append((m.group(1), m.group(2)))
    addresses, names = symbols(binary)
    result = []
    for pid, sig in killed:
        text = "pid %s killed by %s" % (pid, sig)
        ip, info = faults.get((pid, sig), (None, ""))
        address = ADDR.search(info)
        if address:
            text += " addr=%s" % address.group(1)
        if ip and "?" not in ip:
            text += " ip=0x%x" % int(ip, 16)
            if addresses:
                text += " " + symbolize(int(ip, 16), addresses, names)
        result.append((int(pid), sig, text))
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--timeout", type=float, default=600)
    parser.add_argument("--binary", default=os.environ.get("NEMACS_NELISP"))
    parser.add_argument("command", nargs=argparse.REMAINDER)
    options = parser.parse_args()
    command = options.command[1:] if options.command[:1] == ["--"] else options.command
    if not command:
        parser.error("no command")
    if not shutil.which("strace"):
        print("child-exit-report: SKIPPED, no strace", file=sys.stderr)
        return 77
    with tempfile.TemporaryDirectory(prefix="child-exit-") as work:
        log = os.path.join(work, "strace.log")
        process = subprocess.Popen(
            ["strace", "-f", "-i", "-qq", "-e", "trace=none", "-o", log, "--"]
            + command, start_new_session=True)
        timed_out = False
        try:
            status = process.wait(options.timeout)
        except subprocess.TimeoutExpired:
            timed_out = True
        # Read the log before the clean-up adds its own SIGKILLs to it.
        ended = report(log, options.binary) if os.path.exists(log) else []
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        process.wait()
    for _, _, text in ended:
        print("child-exit-report: " + text, file=sys.stderr)
    if timed_out:
        print("child-exit-report: timeout after %gs" % options.timeout, file=sys.stderr)
    if ended:
        return 3
    if timed_out:
        return 124
    return status if status >= 0 else 128 - status


if __name__ == "__main__":
    sys.exit(main())
