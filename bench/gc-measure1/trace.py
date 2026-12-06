#!/usr/bin/env python3
"""Trace GC phase boundaries in a stock, symbol-bearing Linux x86-64 reader."""

import argparse
import ctypes
import json
import os
import re
import signal
import struct
import subprocess
import sys
import time

LIBC = ctypes.CDLL(None, use_errno=True)
LIBC.ptrace.restype = ctypes.c_long
TRACEME, PEEKTEXT, POKETEXT, CONT, STEP, GETREGS, SETREGS = 0, 1, 4, 7, 9, 12, 13
SETOPTIONS, EXITKILL = 0x4200, 0x00100000
RIP, RSP = 16, 19
MASK = (1 << 64) - 1
PHASES = {
    "nl_gc_index_prepare": "start",
    "nl_gc_conserv_scan": "conservative_scan",
    "nl_gc_sweep": "sweep",
    "nl_gc_sweep_merge_chunks": "arena_sweep",
    "nl_boot_clear_marks": "image_bitmap_clear",
    "nl_gc_time_finish": "end",
}
RETURN_PHASES = {
    "start": "precise",
    "conservative_scan": "conservative_scan_end",
    "arena_sweep": "arena_sweep_end",
    "image_bitmap_clear": "image_bitmap_clear_end",
}


def ptrace(request, pid, address=0, data=0):
    ctypes.set_errno(0)
    result = LIBC.ptrace(request, pid, ctypes.c_void_p(address), ctypes.c_void_p(data))
    if result == -1 and ctypes.get_errno():
        raise OSError(ctypes.get_errno(), os.strerror(ctypes.get_errno()))
    return result & MASK


def wait(pid):
    _, status = os.waitpid(pid, 0)
    return status


def words(memory, address, count=1):
    return struct.unpack(f"<{count}Q", os.pread(memory, 8 * count, address))


def arena(memory, symbols, census):
    base, = words(memory, symbols["nl_arena_base"])
    chunk, = words(memory, base + 704)
    cursor, = words(memory, base)
    pools = []
    blocks = {}
    seen = set()
    while chunk:
        if chunk in seen:
            raise RuntimeError("Cycle in arena chunk descriptors")
        base, reserved, used, start, _, _, successor = words(memory, chunk, 7)
        end = base + (cursor if not seen else used)
        seen.add(chunk)
        if not base <= start <= end <= base + reserved:
            raise RuntimeError(f"Invalid arena range {start:#x}..{end:#x}")
        pools.append((reserved, end - start))
        if census:
            bounds = [(start, end)]
            if len(seen) == 1:
                state = symbols["nl_typed_alloc"]
                image_end, = words(memory, state + 208)
                if not image_end:
                    image_end, = words(memory, symbols["nl_gc_stats"] + 56)
                if start < image_end <= end:
                    boundaries, length = words(memory, state + 248, 2)
                    runs = words(memory, boundaries, length * 2) if length else ()
                    bounds = list(zip(runs[::2], runs[1::2], strict=True))
                    bounds.append((image_end, end))
            for lo, hi in bounds:
                scan_arena(memory, lo, hi, blocks)
        chunk = successor
    return {
        "reserved": sum(item[0] for item in pools),
        "span": sum(item[1] for item in pools),
    }, blocks


def scan_arena(memory, start, end, blocks):
    payload = os.pread(memory, end - start, start)
    if len(payload) != end - start:
        raise RuntimeError("Short read of arena range")
    offset = 0
    while offset < len(payload):
        header, = struct.unpack_from("<Q", payload, offset)
        size = header & 0xfffffff8
        if size < 16 or offset + size > len(payload):
            raise RuntimeError(f"Invalid arena block at {start + offset:#x}")
        if header & 7 != 2:
            blocks[start + offset] = size
        offset += size



def allocation_counters(memory, symbols):
    typed = symbols["nl_typed_alloc"]
    floats = symbols["nl_float_state"]
    strings = symbols["nl_strings_state"]
    return {"cons": words(memory, typed + 88)[0],
            "symbol": words(memory, typed + 440)[0],
            "float": words(memory, floats + 48)[0],
            "string": words(memory, strings + 88)[0]}


def cell_census(memory, symbols):
    typed = symbols["nl_typed_alloc"]
    floats = symbols["nl_float_state"]
    strings = symbols["nl_strings_state"]
    cells = {}
    for name, state, offset, size, capacity, tag_offset, dead in (
        ("cons", typed, 8, 16, 2030, 0, 0xdead0),
        ("symbol", typed, 400, 48, 682, 24, 0xdead0),
        ("float", floats, 8, 16, 2046, 0, 0),
    ):
        cell_map = {}
        block, limit = words(memory, state + offset, 2)
        while block:
            data = words(memory, block, 4093)
            for i in range(limit):
                if data[(i * size + tag_offset) // 8] != dead:
                    cell_map[block + i * size] = size
            block, limit = data[4092], capacity
        cells[name] = cell_map

    cells["string"] = cell_map = {}
    block, = words(memory, strings)
    while block:
        data = words(memory, block, 4094)
        for i in range(1023):
            chars, size, _, pointer = data[i * 4:i * 4 + 4]
            if pointer:
                if size >> 63:
                    size = chars & ((1 << 63) - 1)
                aligned_data = (max(16, size + 9) + 7) & ~7
                cell_map[block + i * 32] = 32 + aligned_data
        block = data[4093]
    return cells


def summaries(cells):
    return {kind: {"occupied": sum(blocks.values()), "objects": len(blocks)}
            for kind, blocks in cells.items()}


def cohorts(previous, before, after):
    result = {}
    for kind, blocks in before.items():
        young = blocks.keys() - previous[kind].keys()
        survivors = young & after[kind].keys()
        result[kind] = {
            "bytes": sum(blocks[key] for key in young),
            "objects": len(young),
            "retained_bytes": sum(after[kind][key] for key in survivors),
            "retained_objects": len(survivors),
        }
    return result


def cpu_clock(pid):
    with open(f"/proc/{pid}/schedstat", encoding="utf-8") as stat:
        return int(stat.read().split()[0])


def virtual_bytes(pid):
    with open(f"/proc/{pid}/statm", encoding="utf-8") as stat:
        return int(stat.read().split()[0]) * os.sysconf("SC_PAGE_SIZE")


def page_faults(pid):
    # Skip comm, which is parenthesized and may contain spaces or ')'.
    with open(f"/proc/{pid}/stat", encoding="utf-8") as stat:
        fields = stat.read().rsplit(")", 1)[1].split()
    return {"minor": int(fields[7]), "major": int(fields[9])}


MAPPING_HEADER = re.compile(r"^([0-9a-f]+)-([0-9a-f]+)\s+(.*)$")
MAPPING_METRICS = {"Rss", "Private_Clean", "Private_Dirty", "Shared_Clean",
                   "Shared_Dirty", "Anonymous"}


def image_smaps(pid, memory, symbols):
    typed = symbols["nl_typed_alloc"]
    image_lo, image_hi, marks, starts, size = words(memory, typed + 200, 5)
    if not image_lo:
        base, = words(memory, symbols["nl_arena_base"])
        chunk, = words(memory, base + 704)
        image_lo, = words(memory, chunk + 24)
        image_hi, = words(memory, symbols["nl_gc_stats"] + 56)
    ranges = {"image_arena": (image_lo, image_hi),
              "image_marks": (marks, marks + size) if marks else (0, 0),
              "image_starts": (starts, starts + size) if starts else (0, 0),
              "image_string_headers": words(memory, symbols["nl_strings_state"] + 160, 2)}
    mappings = []
    with open(f"/proc/{pid}/smaps", encoding="ascii", errors="replace") as stream:
        for line in stream:
            header = MAPPING_HEADER.match(line)
            if header:
                lo, hi = (int(field, 16) for field in header.group(1, 2))
                descriptor = header[3].split(maxsplit=4)
                mapping = {"lo": lo, "hi": hi, "permissions": descriptor[0],
                           "file_offset": int(descriptor[1], 16),
                           "path": descriptor[4] if len(descriptor) == 5 else "",
                           "overlap": [name for name, (a, b) in ranges.items()
                                       if a < b and lo < b and a < hi]}
                mappings.append(mapping)
            else:
                key, _, value = line.partition(":")
                if key in MAPPING_METRICS:
                    mapping[key] = int(value.split()[0])
    return {"ranges": ranges, "mappings_kib": mappings}


def trace(command, output, census, sweep_details, smaps=False):
    symbols = {}
    for line in subprocess.check_output(["nm", command[0]], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3:
            symbols[fields[2]] = int(fields[0], 16)
    probe_points = dict(PHASES)
    return_phases = dict(RETURN_PHASES)
    if sweep_details:
        probe_points["nl_os_discard_free_pages"] = "discard"
        probe_points["nl_gc_sweep_link_run"] = "relink"
        return_phases.update(discard="discard_end", relink="relink_end")
        for symbol in ("nl_sweep_conses", "nl_sweep_symbols", "nl_sweep_floats",
                       "nl_gc_clear_freelist_buckets"):
            probe_points[symbol] = symbol
            if symbol != "nl_gc_clear_freelist_buckets":
                return_phases[symbol] = symbol + "_end"
    missing = (probe_points.keys() | {"nl_arena_base", "nl_gc_stats", "nl_gc_policy", "nl_typed_alloc", "nl_float_state", "nl_strings_state"}) - symbols.keys()
    if missing:
        raise RuntimeError(f"Missing reader symbols: {sorted(missing)}")
    phases = {symbols[name]: phase for name, phase in probe_points.items()}
    pid = os.fork()
    if pid == 0:
        try:
            ptrace(TRACEME, 0)
            os.execv(command[0], command)
        except Exception as error:
            print(error, file=sys.stderr, flush=True)
            os._exit(127)

    memory = None
    try:
        if not os.WIFSTOPPED(wait(pid)):
            raise RuntimeError("Reader did not stop after exec")
        ptrace(SETOPTIONS, pid, data=EXITKILL)
        memory = os.open(f"/proc/{pid}/mem", os.O_RDONLY)
        original = {addr: ptrace(PEEKTEXT, pid, addr) for addr in phases}
        for addr, word in original.items():
            ptrace(POKETEXT, pid, addr, (word & ~255) | 0xcc)
        registers = (ctypes.c_ulonglong * 27)()
        returns = {}
        entry = None
        previous = None
        previous_counts = None
        excluded = 0
        deliver = 0
        active_subphases = {}
        while True:
            ptrace(CONT, pid, data=deliver)
            status = wait(pid)
            stopped = time.monotonic_ns()
            if os.WIFEXITED(status):
                return os.WEXITSTATUS(status)
            if os.WIFSIGNALED(status):
                return 128 + os.WTERMSIG(status)
            deliver = os.WSTOPSIG(status)
            if deliver != signal.SIGTRAP:
                continue
            ptrace(GETREGS, pid, data=ctypes.addressof(registers))
            addr = registers[RIP] - 1
            on_return = addr in returns
            if on_return:
                phase = returns.pop(addr)
            elif addr in phases:
                phase = phases[addr]
                if phase in return_phases and (entry is not None or phase == "start"):
                    return_addr, = words(memory, registers[RSP])
                    if return_addr in original:
                        if returns.get(return_addr) != return_phases[phase]:
                            raise RuntimeError(f"Overlapping GC probes at {return_addr:#x}")
                    else:
                        old_word = ptrace(PEEKTEXT, pid, return_addr)
                        original[return_addr] = old_word
                        ptrace(POKETEXT, pid, return_addr, (old_word & ~255) | 0xcc)
                        returns[return_addr] = return_phases[phase]
            else:
                continue
            deliver = 0
            if phase == "start":
                debt, limit, live, count = words(memory, symbols["nl_gc_stats"], 4)
                policy = words(memory, symbols["nl_gc_policy"], 10)
                typed = symbols["nl_typed_alloc"]
                float_state = symbols["nl_float_state"]
                string_state = symbols["nl_strings_state"]
                logical = (16 * words(memory, typed + 88)[0]
                           + 48 * words(memory, typed + 440)[0]
                           + 8 * words(memory, float_state + 48)[0]
                           + words(memory, string_state + 88)[0] + policy[5])
                maps_before = image_smaps(pid, memory, symbols) if smaps else None
                before, fresh = arena(memory, symbols, census)
                entry = {
                    "start_ns": stopped, "start_cpu_ns": cpu_clock(pid),
                    "number": count + 1, "raw_debt": debt,
                    "logical_debt": logical - policy[4],
                    "pressure_limit": policy[9], "virtual_bytes": virtual_bytes(pid),
                    "limit": limit, "previous_live": live, "before": before,
                    "phases_ns": {}, "phases_cpu_ns": {}, "faults_before": page_faults(pid),
                    "sweep_detail": {},
                }
                if smaps:
                    entry["smaps"] = {"before": maps_before}
                if census:
                    fresh_counts = allocation_counters(memory, symbols)
                    fresh = {"arena": fresh, **cell_census(memory, symbols)}
                    entry["before"]["occupied"] = summaries(fresh)
                excluded = 0
                active_subphases.clear()
            elif entry is not None:
                offset = stopped - entry["start_ns"] - excluded
                cpu_offset = cpu_clock(pid) - entry["start_cpu_ns"]
                if smaps and phase in ("precise", "sweep", "end"):
                    entry["smaps"][phase] = image_smaps(pid, memory, symbols)
                if phase == "end":
                    debt, limit, live, count = words(memory, symbols["nl_gc_stats"], 4)
                    if count != entry["number"]:
                        raise RuntimeError("GC counter and trace disagree")
                    after, survivors = arena(memory, symbols, census)
                    native_start, = words(memory, symbols["nl_gc_policy"] + 48)
                    entry.update(end_ns=stopped, pause_ns=offset, pause_cpu_ns=cpu_offset, after=after,
                                 native_window_ns=stopped - native_start, faults_after=page_faults(pid),
                                 sweep_live_bytes=live)
                    if census:
                        survivors = {"arena": survivors, **cell_census(memory, symbols)}
                        after["occupied"] = summaries(survivors)
                        if previous is not None:
                            entry["cohorts"] = cohorts(previous, fresh, survivors)
                            for kind, value in fresh_counts.items():
                                allocated = value - previous_counts[kind]
                                if kind == "string":
                                    entry["cohorts"][kind]["allocated_bytes"] = allocated
                                else:
                                    sizes = {"cons": 16, "symbol": 48, "float": 16}
                                    entry["cohorts"][kind]["allocated_objects"] = allocated
                                    entry["cohorts"][kind]["allocated_bytes"] = allocated * sizes[kind]
                        previous = survivors
                        previous_counts = allocation_counters(memory, symbols)
                    print(json.dumps(entry), file=output, flush=True)
                    entry = None
                else:
                    if phase in ("discard", "relink"):
                        active_subphases[phase] = offset
                    elif phase in ("discard_end", "relink_end"):
                        name = phase.removesuffix("_end")
                        subphase = entry["sweep_detail"].setdefault(name, {"ns": 0, "calls": 0})
                        subphase["ns"] += offset - active_subphases.pop(name)
                        subphase["calls"] += 1
                    else:
                        entry["phases_ns"].setdefault(phase, offset)
                        entry["phases_cpu_ns"].setdefault(phase, cpu_offset)
                    if phase in ("precise", "sweep"):
                        entry[f"faults_at_{phase}"] = page_faults(pid)
                    if phase == "sweep" and census:
                        _, _, marks, starts, length, image = words(memory, symbols["nl_typed_alloc"] + 200, 6)
                        entry["image"] = {
                            "bytes": image,
                            "objects": int.from_bytes(os.pread(memory, length, starts), "little").bit_count(),
                            "marked_objects": int.from_bytes(os.pread(memory, length, marks), "little").bit_count(),
                        }
            ptrace(POKETEXT, pid, addr, original[addr])
            registers[RIP] = addr
            ptrace(SETREGS, pid, data=ctypes.addressof(registers))
            ptrace(STEP, pid)
            step_status = wait(pid)
            if not (os.WIFSTOPPED(step_status) and os.WSTOPSIG(step_status) == signal.SIGTRAP):
                raise RuntimeError(f"Single-step failed at {addr:#x}: {step_status}")
            if on_return:
                del original[addr]
            else:
                ptrace(POKETEXT, pid, addr, (original[addr] & ~255) | 0xcc)
            excluded += time.monotonic_ns() - stopped
    finally:
        if memory is not None:
            os.close(memory)
        try:
            os.kill(pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        try:
            os.waitpid(pid, 0)
        except ChildProcessError:
            pass


def trace_gnu(command, output):
    """Trace GNU 31.1's exported GC entry and local sweep symbols."""
    addresses = {}
    for line in subprocess.check_output(["nm", command[0]], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3:
            addresses[fields[2]] = int(fields[0], 16)
    symbols = {"garbage_collect": "start", "sweep_strings": "sweep",
               "pdumper_clear_marks_impl": "clear"}
    if symbols.keys() - addresses.keys():
        raise RuntimeError("Expected GNU Emacs 31.1 symbols in the executable")

    pid = os.fork()
    if pid == 0:
        try:
            ptrace(TRACEME, 0)
            os.execv(command[0], command)
        except Exception as error:
            print(error, file=sys.stderr, flush=True)
            os._exit(127)
    try:
        if not os.WIFSTOPPED(wait(pid)):
            raise RuntimeError("GNU Emacs did not stop after exec")
        ptrace(SETOPTIONS, pid, data=EXITKILL)
        with open(f"/proc/{pid}/maps", encoding="utf-8") as maps:
            base, = (int(fields[0].split("-")[0], 16)
                     for line in maps if len(fields := line.split()) == 6
                     and fields[2] == "00000000" and fields[5] == os.path.realpath(command[0]))
        phases = {base + addresses[key]: value for key, value in symbols.items()}
        original = {addr: ptrace(PEEKTEXT, pid, addr) for addr in phases}
        for addr, word in original.items():
            ptrace(POKETEXT, pid, addr, (word & ~255) | 0xcc)
        registers = (ctypes.c_ulonglong * 27)()
        entry = None
        excluded = 0
        deliver = 0
        while True:
            ptrace(CONT, pid, data=deliver)
            status = wait(pid)
            stopped = time.monotonic_ns()
            if os.WIFEXITED(status):
                return os.WEXITSTATUS(status)
            if os.WIFSIGNALED(status):
                return 128 + os.WTERMSIG(status)
            deliver = os.WSTOPSIG(status)
            if deliver != signal.SIGTRAP:
                continue
            ptrace(GETREGS, pid, data=ctypes.addressof(registers))
            addr = registers[RIP] - 1
            if addr not in phases:
                continue
            deliver = 0
            phase = phases[addr]
            if phase == "start":
                entry = {"start_ns": stopped, "start_cpu_ns": cpu_clock(pid)}
                excluded = 0
            elif entry is not None:
                offset = stopped - entry["start_ns"] - excluded
                cpu_offset = cpu_clock(pid) - entry["start_cpu_ns"]
                if phase == "sweep":
                    entry["mark_ns"] = offset
                    entry["mark_cpu_ns"] = cpu_offset
                elif "mark_ns" in entry:
                    entry["sweep_ns"] = offset - entry["mark_ns"]
                    entry["sweep_cpu_ns"] = cpu_offset - entry["mark_cpu_ns"]
                    print(json.dumps(entry), file=output, flush=True)
                    entry = None
            ptrace(POKETEXT, pid, addr, original[addr])
            registers[RIP] = addr
            ptrace(SETREGS, pid, data=ctypes.addressof(registers))
            ptrace(STEP, pid)
            step_status = wait(pid)
            if not (os.WIFSTOPPED(step_status) and os.WSTOPSIG(step_status) == signal.SIGTRAP):
                raise RuntimeError(f"GNU single-step failed at {addr:#x}: {step_status}")
            ptrace(POKETEXT, pid, addr, (original[addr] & ~255) | 0xcc)
            excluded += time.monotonic_ns() - stopped
    finally:
        try:
            os.kill(pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        try:
            os.waitpid(pid, 0)
        except ChildProcessError:
            pass


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--smaps", action="store_true", help="capture image VMA residency at GC phases")
    parser.add_argument("--gnu", action="store_true", help="trace GNU Emacs 31.1")
    parser.add_argument("--census", action="store_true", help="snapshot headered arena (separate pass)")
    parser.add_argument("--sweep-details", action="store_true",
                        help="time free-run linking and page discard (can be intrusive)")
    parser.add_argument("output", help="JSONL trace file")
    parser.add_argument("command", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    if not args.command:
        parser.error("expected an executable and its arguments")
    args.command[0] = os.path.abspath(args.command[0])
    with open(args.output, "w", encoding="utf-8") as output:
        if args.gnu:
            return trace_gnu(args.command, output)
        return trace(args.command, output, args.census, args.sweep_details, args.smaps)


if __name__ == "__main__":
    sys.exit(main())
