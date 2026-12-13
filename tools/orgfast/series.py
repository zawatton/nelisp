"""Time a fresh process per journal, also count non-stolen CPU ticks on its vCPU."""
import os
import pathlib
import subprocess
import sys
import tempfile
import time

cpu = "3"


def ticks():
    with open("/proc/stat") as stat:
        row = next(line.split() for line in stat if line.startswith(f"cpu{cpu} "))
    return sum(map(int, row[1:4]))


for fixture in sys.argv[2:]:
    with tempfile.TemporaryDirectory() as d:
        mark = pathlib.Path(d) / "active"
        p = subprocess.Popen(["taskset", "-c", cpu, "bash", "tools/orgfast/run.sh",
                              sys.argv[1], fixture], env=dict(os.environ, MARK=str(mark)))
        start = None
        while p.poll() is None:
            active = mark.exists()
            if active and start is None:
                start = ticks()
            if not active and start is not None:
                print(fixture, "busy s", (ticks()-start)/os.sysconf("SC_CLK_TCK"), flush=True)
                start = None
            time.sleep(.005)
        if p.returncode:
            sys.exit(p.returncode)
