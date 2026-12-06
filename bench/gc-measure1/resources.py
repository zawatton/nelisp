#!/usr/bin/env python3
"""Run a single command and record elapsed wall time and child max RSS."""

import resource
import subprocess
import sys
import time

path, *command = sys.argv[1:]
start = time.monotonic()
result = subprocess.run(command, check=False)
elapsed = time.monotonic() - start
rss = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
with open(path, "w", encoding="utf-8") as stream:
    print(f"wall={elapsed:.6f} peak_rss_kib={rss}", file=stream)
sys.exit(result.returncode)
