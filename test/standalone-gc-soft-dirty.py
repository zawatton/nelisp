#!/usr/bin/env python3
"""Check restored GC roots and emulate retaining stale dump mark bits."""

import ctypes
import os
from pathlib import Path
import platform
import signal
import struct
import subprocess
import sys
import tempfile


DUMP_SETUP = """
(progn
  (setq sd-cons (cons 12345673 35601951)
        sd-stage (vector 52962131 41277543)
        sd-vector (vector 18876742 19473625)
        sd-symbol nil
        sd-weak-key (vector 67334537 93661429)
        sd-weak-table (make-hash-table :test 'eq :weakness 'key))
  (puthash sd-weak-key 'weak-value sd-weak-table)
  (unless (> (nelisp--arena-dump-image-stream (getenv "SD_TEST_DUMP")) 0)
    (error "Could not write the soft-dirty test image"))
  (kill-emacs 0))
"""


def word(data, offset=0):
    return struct.unpack_from("<Q", data, offset)[0]


def matches(image, needle):
    """Return every byte offset of NEEDLE in the serialized image payload."""
    offset = image.find(needle)
    while offset >= 0:
        yield offset
        offset = image.find(needle, offset + 1)


def locate_slots(dump):
    header = dump.read_bytes()
    low = word(header, 72) + 1024
    content = word(header, 88)
    image = header[content:content + word(header, 8)]
    slots = {}

    # The distinct fixnum pairs identify the cons payload and vector slots.
    for name, first, second in (
        ("cons", 12345673, 35601951),
        ("stage", 52962131, 41277543),
        ("vector", 18876742, 19473625),
        ("weak-key", 67334537, 93661429),
    ):
        needle = struct.pack("<QQ", first * 4 + 1, second * 4 + 1)
        offsets = list(matches(image, needle))
        if len(offsets) != 1:
            raise RuntimeError(f"Could not uniquely locate the dumped {name}")
        slots[name] = low + offsets[0]

    # Find the symbol object through its name string header in the image.
    name = b"sd-symbol"
    owners = set()
    for chars in matches(image, name + b"\0"):
        for data_slot in matches(image, struct.pack("<Q", low + chars)):
            string = data_slot - 24
            if string < 0 or string % 8 or word(image, string) != len(name):
                continue
            name_word = struct.pack("<Q", low + string + 4)
            for name_slot in matches(image, name_word):
                owner = name_slot - 8
                if owner >= 0 and owner % 8 == 0 and word(image, owner) & 63 in (4, 16):
                    owners.add(low + owner)
    if len(owners) != 1:
        raise RuntimeError("Could not uniquely locate the dumped symbol")
    slots["symbol"] = owners.pop()
    return slots


class Registers(ctypes.Structure):
    _fields_ = [(field, ctypes.c_ulonglong) for field in (
        "r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi orig_rax "
        "rip cs eflags rsp ss fs_base gs_base ds es fs gs"
    ).split()]


def simulate_clean_pages(command, env, symbols, slots, round_to_change, scenario, output):
    """Preserve selected previous marks before one real full collection."""
    libc = ctypes.CDLL(None, use_errno=True)
    libc.ptrace.restype = ctypes.c_long

    with output.open("wb") as transcript:
        pid = os.fork()
        if pid == 0:
            os.dup2(transcript.fileno(), 1)
            os.dup2(transcript.fileno(), 2)
            if libc.ptrace(0, 0, 0, 0) != 0:
                os._exit(125)
            os.execve(command[0], command, env)

    def ptrace(request, address=0, data=0):
        ctypes.set_errno(0)
        arg = ctypes.c_void_p(data) if isinstance(data, int) else data
        result = libc.ptrace(request, pid, ctypes.c_void_p(address), arg)
        if result == -1 and ctypes.get_errno():
            raise OSError(ctypes.get_errno(), os.strerror(ctypes.get_errno()))
        return result

    def breakpoint(address, name):
        if address in breakpoints:
            raise RuntimeError(f"Duplicate breakpoint at {address:#x}")
        original = ptrace(1, address)  # PTRACE_PEEKTEXT
        ptrace(4, address, (original & ~255) | 0xCC)
        breakpoints[address] = name, original

    def read_word(address):
        return word(os.pread(memory, 8, address))

    def mark_locations():
        low, high, bitmap = struct.unpack("<QQQ", os.pread(memory, 24, symbols["nl_typed_alloc"] + 200))
        for owner in owners:
            if not low <= owner < high or owner % 8:
                raise RuntimeError(f"Test owner is outside the boot range: {owner:#x}")
            grain = (owner - low) // 8
            yield bitmap + 8 * (grain // 64), 1 << (grain % 64)

    if scenario == "weak-key":
        owners = [slots["weak-key"] - 8]
        watched = [slots["weak-key"]]
    else:
        owners = [slots["cons"], slots["vector"] - 8, slots["symbol"]]
        watched = [slots["cons"], slots["vector"], slots["symbol"] + 16]

    if not os.WIFSTOPPED(os.waitpid(pid, 0)[1]):
        raise RuntimeError("Cannot trace the standalone reader")
    ptrace(0x4200, data=0x100000)  # PTRACE_O_EXITKILL
    memory = os.open(f"/proc/{pid}/mem", os.O_RDONLY)
    breakpoints = {}
    for symbol, name in (("nl_gc_stats_run", "entry"),
                         ("nl_gc_index_prepare", "prepare"),
                         ("nl_gc_sweep", "sweep")):
        breakpoint(symbols[symbol], name)

    collection = 0
    active = injected = False
    previous = None
    pending_signal = 0
    try:
        while True:
            ptrace(7, data=pending_signal)  # PTRACE_CONT
            _, status = os.waitpid(pid, 0)
            if not os.WIFSTOPPED(status):
                if not injected:
                    raise RuntimeError(f"{scenario}: probe did not reach the injection point")
                return os.waitstatus_to_exitcode(status)
            pending_signal = os.WSTOPSIG(status)
            if pending_signal != signal.SIGTRAP:
                continue
            regs = Registers()
            ptrace(12, data=ctypes.byref(regs))  # PTRACE_GETREGS
            address = regs.rip - 1
            if address not in breakpoints:
                continue
            pending_signal = 0
            name, original = breakpoints.pop(address)
            ptrace(4, address, original)
            regs.rip = address
            ptrace(13, data=ctypes.byref(regs))  # PTRACE_SETREGS

            if name == "entry":
                collection += 1
                active = True
                breakpoint(read_word(regs.rsp), "gc-return")
            elif name == "gc-return":
                if collection == round_to_change - 1:
                    previous = [read_word(slot) for slot in watched]
                active = False
            elif name == "sweep" and active and collection == round_to_change - 1:
                if not all(read_word(addr) & mask for addr, mask in mark_locations()):
                    raise RuntimeError("The previous collection did not mark the test owners")
            elif (name == "prepare" and active and collection == round_to_change
                  and not injected):
                breakpoint(read_word(regs.rsp), "prepare-return")
            elif name == "prepare-return":
                actual = [read_word(slot) for slot in watched]
                if regs.rax != 1 or previous is None:
                    raise RuntimeError("Could not prepare the test collection")
                if scenario == "all-clean" and not all(
                        old != new for old, new in zip(previous[:2], actual[:2])):
                    raise RuntimeError("The test did not install the fresh values")
                if scenario == "clean-next" and actual != previous:
                    raise RuntimeError("The test modified an owner between collections")
                for addr, mask in mark_locations():
                    mark = read_word(addr)
                    if mark & mask:
                        raise RuntimeError("The current collection already marked a test owner")
                    ptrace(5, addr, mark | mask)  # PTRACE_POKEDATA
                injected = True

            ptrace(9)  # PTRACE_SINGLESTEP
            _, status = os.waitpid(pid, 0)
            if not os.WIFSTOPPED(status) or os.WSTOPSIG(status) != signal.SIGTRAP:
                raise RuntimeError("Could not resume after the probe breakpoint")
            if not name.endswith("-return"):
                breakpoint(address, name)
    finally:
        os.close(memory)


def main():
    if platform.system() != "Linux" or platform.machine() != "x86_64":
        print("Soft-dirty GC probe requires a Linux x86-64 reader")
        return 77
    binary = Path(sys.argv[1] if len(sys.argv) > 1 else "target/nelisp").resolve(strict=True)
    workload = Path(__file__).with_suffix(".el")
    symbols = {
        fields[2]: int(fields[0], 16)
        for line in subprocess.check_output(["nm", "-n", binary], text=True).splitlines()
        if len(fields := line.split()) == 3
    }
    with tempfile.TemporaryDirectory(prefix="nelisp-soft-dirty-") as directory:
        work = Path(directory)
        home = work / "home"
        home.mkdir()
        dump = work / "small.dump"
        locations = work / "locations.el"
        env = dict(os.environ, HOME=str(home), SD_TEST_DUMP=str(dump),
                   SD_TEST_LOCATIONS=str(locations))
        subprocess.run([binary, "--eval", DUMP_SETUP], env=env, check=True)
        slots = locate_slots(dump)
        locations.write_text("".join(f"(defconst sd-{name}-slot {value})\n"
                                     for name, value in slots.items()))

        command = [binary, "--cold-load-from", dump, "--load", workload]
        for mode in ("roots", "weak", "fork"):
            output = subprocess.check_output(command, env=dict(env, SD_TEST_MODE=mode), text=True)
            if "SD-GC-COMPLETE\n" not in output:
                raise RuntimeError(f"{mode}: missing completion marker")
            if mode == "fork" and "FORK-GC-CHILD-PASS\n" not in output:
                raise RuntimeError("Child did not complete the collection")
            print(f"{mode} control: {output.splitlines()[0]}")

        for scenario, mode, collection, expected, message in (
            ("all-clean", "roots", 2, "ROOTS raw-cons/vector/symbol (nil nil t)",
             "A restored root lost its fresh value"),
            ("clean-next", "roots", 3, "ROOTS raw-cons/vector/symbol (nil nil nil)",
             "A restored root lost its fresh value"),
            ("weak-key", "weak", 2, "WEAK after dropping strong root 1",
             "An unreachable dumped key stayed in the weak table"),
        ):
            log = work / f"{scenario}.log"
            rc = simulate_clean_pages(command, dict(env, SD_TEST_MODE=mode), symbols,
                                      slots, collection, scenario, log)
            output = log.read_text()
            if rc != 1 or expected not in output or message not in output:
                raise RuntimeError(f"{scenario}: expected injected failure, got exit {rc}\n{output}")
            print(f"{scenario} red: {expected}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
