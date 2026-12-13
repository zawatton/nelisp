"""Sample only our own child's instruction pointer on Linux x86-64."""
import ctypes
import os
import pathlib
import random
import struct
import subprocess
import sys
import tempfile
import time

lib = ctypes.CDLL(None, use_errno=True)
regs = (ctypes.c_ulong * 27)()


def trace(request, data=0):
    if lib.ptrace(request, child.pid, 0, data) == -1:
        raise OSError(ctypes.get_errno(), "ptrace")


with tempfile.TemporaryDirectory() as tmp:
    mark = pathlib.Path(tmp, "active")
    child = subprocess.Popen(sys.argv[1:], env=dict(os.environ, MARK=str(mark)),
                             stdout=sys.stderr)
    try:
        while not mark.exists():
            if child.poll() is not None:
                raise RuntimeError("No parse marker")
            time.sleep(.001)
        trace(0x4206)  # SEIZE
        pathlib.Path(os.environ["MAPS"]).write_text(
            pathlib.Path(f"/proc/{child.pid}/maps").read_text())
        memory = os.open(f"/proc/{child.pid}/mem", os.O_RDONLY) if os.getenv("STACK") else None
        while mark.exists():
            trace(0x4207)  # INTERRUPT
            status = os.waitpid(child.pid, 0)[1]
            if not os.WIFSTOPPED(status):
                raise RuntimeError(status)
            trace(12, ctypes.byref(regs))  # GETREGS
            signal = 0 if status >> 16 == 128 else os.WSTOPSIG(status)
            stack = []
            if memory is not None:
                bp = regs[4]
                for level in range(8):
                    if not regs[19] <= bp < regs[19] + 1048576:
                        break
                    try:
                        bp, address = struct.unpack("QQ", os.pread(memory, 16, bp))
                    except (OSError, struct.error):
                        break
                    stack.append(hex(address))
            trace(7, signal)  # CONT
            print(hex(regs[16]), regs[1] & 255, *stack)
            time.sleep(random.uniform(.0004, .0012))
        trace(0x4207)
        os.waitpid(child.pid, 0)
        trace(17)
        sys.exit(child.wait())
    finally:
        if child.poll() is None:
            child.kill()
            child.wait()
