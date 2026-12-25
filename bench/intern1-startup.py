#!/usr/bin/env python3
"""Record Linux startup timings, end-of-startup residency, or image occupancy."""

import argparse
import ctypes
import os
import signal
import statistics
import struct
import subprocess
import time
from pathlib import Path

ARENA = 0x200000000000
SLOTS = 0x200040000000
TABLE_BYTES = 1 << 24
PAGE = os.sysconf("SC_PAGE_SIZE")
PRESENT = 1 << 63
EXCLUSIVE = 1 << 56
FILE_OR_SHARED = 1 << 61
TOMBSTONE = 1 << 62


def check_status(status):
    if status:
        raise RuntimeError(f"process exit status {os.waitstatus_to_exitcode(status)}")


def evict(path):
    """Advise away a file's clean cache and count any pages still resident."""
    libc = ctypes.CDLL(None, use_errno=True)
    libc.mmap.restype = ctypes.c_void_p
    with open(path, "rb") as stream:
        fd = stream.fileno()
        length = os.fstat(fd).st_size
        if not length:
            return 0
        os.posix_fadvise(fd, 0, 0, os.POSIX_FADV_DONTNEED)
        mapped = libc.mmap(None, ctypes.c_size_t(length), 1, 2, fd, 0)
        if mapped == ctypes.c_void_p(-1).value:
            raise OSError(ctypes.get_errno(), f"mmap {path}")
        try:
            residency = ctypes.create_string_buffer((length + PAGE - 1) // PAGE)
            if libc.mincore(ctypes.c_void_p(mapped), ctypes.c_size_t(length), residency):
                raise OSError(ctypes.get_errno(), f"mincore {path}")
            return sum(value & 1 for value in residency.raw)
        finally:
            libc.munmap(ctypes.c_void_p(mapped), ctypes.c_size_t(length))


def timings(command, count, eviction_files=()):
    rows = []
    before_start = {path: [] for path in eviction_files}
    for _ in range(count):
        for path, pages in before_start.items():
            pages.append(evict(path))
        start = time.monotonic_ns()
        with subprocess.Popen(command, stdout=subprocess.DEVNULL) as child:
            _, status, usage = os.wait4(child.pid, 0)
            child.returncode = os.waitstatus_to_exitcode(status)
            check_status(status)
        rows.append(((time.monotonic_ns() - start) / 1e6, usage.ru_stime * 1000,
                     usage.ru_minflt, usage.ru_majflt, usage.ru_maxrss))
    print("wall_ms sys_ms minflt majflt maxrss_KiB")
    print(*(round(statistics.median(column), 3) for column in zip(*rows)))
    for path, pages in before_start.items():
        print(f"resident before exec {path}: median={statistics.median(pages)} max={max(pages)}")


def image(path):
    with open(path, "rb") as stream:
        magic, heap_bytes = struct.unpack("<2Q", stream.read(16))
        stream.seek(64)
        submagic, _, _, heap_offset = struct.unpack("<4Q", stream.read(32))
        if magic != 1179407692 or submagic not in (0x35425553, 0x36425553):
            raise ValueError(f"{path}: expected a Linux v5 or v6 cold image")
        stream.seek(heap_offset + heap_bytes)
        sentinel, count = struct.unpack("<2Q", stream.read(16))
        if sentinel != 1397773107:
            raise ValueError(f"{path}: expected sparse intern records")
        records = list(struct.iter_unpack("<3Q", stream.read(count * 24)))
        if len(records) != count:
            raise ValueError(f"{path}: incomplete intern records")
        live = sum(0 < word0 < TOMBSTONE for _, word0, _ in records)
        pages = len({index * 16 // PAGE for index, _, _ in records})
        print(f"{path}: live={live} records={count} slot_pages={pages}")


def pagemap(pid):
    """Read pagemap before reading process data, which can itself fault pages."""
    proc = Path("/proc") / str(pid)
    groups = {name: [0, 0, 0] for name in ("slots", "intern_other", "rest")}
    slot_pages = []
    file_mappings = set()
    with (proc / "pagemap").open("rb", buffering=0) as stream:
        for line in (proc / "maps").read_text().splitlines():
            columns = line.split(maxsplit=5)
            if columns[-1] in ("[vsyscall]", "[vvar]", "[vvar_vclock]"):
                continue
            first, end = (int(address, 16) for address in columns[0].split("-"))
            stream.seek(first // PAGE * 8)
            for offset, (entry,) in enumerate(
                    struct.iter_unpack("<Q", stream.read((end - first) // PAGE * 8))):
                if not entry & PRESENT:
                    continue
                address = first + offset * PAGE
                group = "rest"
                if SLOTS <= address < SLOTS + TABLE_BYTES:
                    group = "slots"
                    slot_pages.append(address)
                elif SLOTS <= address < SLOTS + 80748544:
                    group = "intern_other"
                groups[group][0] += 1
                groups[group][1] += bool(entry & EXCLUSIVE)
                groups[group][2] += bool(entry & FILE_OR_SHARED)
            if len(columns) == 6 and columns[5].endswith((".cold", ".dump")):
                file_mappings.add(columns[5])
    print(f"mapped images: {', '.join(sorted(file_mappings))}")
    print("region present exclusive file_or_shared")
    for name, counts in groups.items():
        print(name, *counts)
    with (proc / "mem").open("rb", buffering=0) as memory:
        memory.seek(ARENA + 832)
        base, _ = struct.unpack("<2Q", memory.read(16))
        if base != SLOTS:
            raise ValueError(f"unexpected intern base {base:#x}")
        live = removed = 0
        for address in slot_pages:
            memory.seek(address)
            for word0, _ in struct.iter_unpack("<2Q", memory.read(PAGE)):
                live += 0 < word0 < TOMBSTONE
                removed += bool(word0 & TOMBSTONE)
    print(f"resident_live={live} resident_removed={removed}")


def at_exit(command):
    """Stop before exit/exit_group so pagemap sees the actual startup command."""
    libc = ctypes.CDLL(None, use_errno=True)
    libc.ptrace.restype = ctypes.c_long

    def trace(request, pid, addr=0, data=0):
        if libc.ptrace(request, pid, addr, data) == -1:
            code = ctypes.get_errno()
            raise OSError(code, os.strerror(code))

    pid = os.fork()
    if pid == 0:
        try:
            trace(0, 0)  # PTRACE_TRACEME
            os.execvp(command[0], command)
        finally:
            os._exit(127)

    try:
        _, status = os.waitpid(pid, 0)
        if not os.WIFSTOPPED(status):
            check_status(status)
            raise RuntimeError("child did not stop at exec")
        trace(0x4200, pid, 0, 0x11)  # PTRACE_O_TRACESYSGOOD | PTRACE_O_TRACEEXEC
        syscall_info = ctypes.create_string_buffer(128)
        pending = 0
        while True:
            trace(24, pid, 0, pending)  # PTRACE_SYSCALL
            _, status = os.waitpid(pid, 0)
            if not os.WIFSTOPPED(status):
                check_status(status)
                raise RuntimeError("child exited before measurement")
            pending = os.WSTOPSIG(status)
            if pending == signal.SIGTRAP and status >> 16 == 4:  # PTRACE_EVENT_EXEC
                pending = 0
                continue
            if pending == (signal.SIGTRAP | 0x80):
                pending = 0
                trace(0x420E, pid, len(syscall_info), syscall_info)
                if syscall_info[0] == b"\x01":
                    syscall, code = struct.unpack_from("<2Q", syscall_info, 24)
                    if syscall in (60, 231):  # x86-64 exit and exit_group
                        if code:
                            raise RuntimeError(f"startup requested exit {code}")
                        pagemap(pid)
                        trace(17, pid)  # PTRACE_DETACH
                        check_status(os.waitpid(pid, 0)[1])
                        return
    except BaseException:
        try:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
        except (ProcessLookupError, ChildProcessError):
            pass
        raise


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=["time", "pages", "image"])
    parser.add_argument("--runs", type=int, default=31)
    parser.add_argument("--evict", action="append", default=[], metavar="FILE",
                        help="advise away FILE from the page cache before each timed run")
    parser.add_argument("args", nargs="+")
    args = parser.parse_intermixed_args()
    if args.mode == "time":
        timings(args.args, args.runs, args.evict)
    elif args.mode == "pages":
        at_exit(args.args)
    else:
        for name in args.args:
            image(name)
