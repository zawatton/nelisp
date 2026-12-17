#!/usr/bin/env python3
"""Regression smoke for the small-string block leak in the standalone reader.

A conservative stack word into string storage used to make
`nl_compact_small_strings' return early, so the loop that unmaps empty 8 KiB
sblocks never ran and RSS grew by about 1.3 MiB per batch of dead strings.
The collector now records the pinned sblocks and still unmaps every empty block
that is not pinned.

Check A (leak): 60 REPL-driven batches of 5000 `(make-string 256 65)', each
held, collected, dropped and collected again.  After a 5-batch warm-up the RSS
dynamic RSS growth over the remaining batches must stay under the bound below (the leaking
build grows about 1.3 MiB per batch, i.e. 20 MiB).
Check A2 (REPL retention): live arena bytes after `(garbage-collect)' (field 4
of `nelisp--arena-stats') must stay flat over 40 batches.  The REPL always
holds a conservative stack pin, so the moving compaction that invalidates the
macro-expansion cache never runs; without a per-line invalidation every line's
wrapped form and its literal strings stay cached and live (about 1 KiB per
eval, and one whole 8 KiB string block per batch).
Check B (correctness): survivors of a half-dropped vector of strings keep their
contents across collections, a string held only by a `let' local survives, and
strings created before and after are intact.

Usage: nelisp-string-block-leak-smoke.py BINARY
"""
import os
import re
import struct
import subprocess
import sys

BATCHES = 60
WARMUP = 5
BOUND_KIB = 1280
LIVE_BATCHES = 40
LIVE_BOUND_BYTES = 16384


def elf_image_ranges(binary, maps):
    """Return page-rounded PT_LOAD ranges, including fixed zero-fill BSS.

    Unknown ELF layouts retain the original total-RSS check. A VMA must
    fit wholly inside these ranges before any of its RSS is excluded.
    """
    page = os.sysconf("SC_PAGE_SIZE")
    with open(binary, "rb") as f:
        header = f.read(64)
        if len(header) != 64 or header[:6] != b"\x7fELF\x02\x01":
            return []
        kind = struct.unpack_from("<H", header, 16)[0]
        offset = struct.unpack_from("<Q", header, 32)[0]
        size, count = struct.unpack_from("<HH", header, 54)
        if kind not in (2, 3) or size < 56 or count > 256:
            return []
        segments = []
        for i in range(count):
            f.seek(offset + i * size)
            ph = f.read(56)
            if len(ph) != 56:
                return []
            tag, _, file_offset, address, _, _, memory, _ = struct.unpack("<IIQQQQQQ", ph)
            if tag == 1 and memory:
                segments.append((file_offset, address, memory))
    bias = 0
    if kind == 3:
        path = os.path.realpath(binary)
        starts = [a for off, a, _ in segments if off == 0]
        mapping = None
        for line in maps.splitlines():
            fields = line.split(None, 5)
            if (len(fields) == 6 and int(fields[2], 16) == 0
                    and fields[5].removesuffix(" (deleted)") == path):
                mapping = int(fields[0].split("-", 1)[0], 16)
                break
        if mapping is None or not starts:
            return []
        bias = mapping - (min(starts) // page * page)
    ranges = sorted(((bias + a) // page * page,
                     (bias + a + n + page - 1) // page * page)
                    for _, a, n in segments)
    merged = []
    for low, high in ranges:
        if merged and low <= merged[-1][1]:
            merged[-1] = (merged[-1][0], max(high, merged[-1][1]))
        else:
            merged.append((low, high))
    return merged


def mapping_rss(smaps, image_ranges):
    """Return (TOTAL, FIXED_IMAGE) resident KiB from a Linux smaps snapshot."""
    total = image = 0
    fixed = False
    for line in smaps.splitlines():
        match = re.match(r"^([0-9a-f]+)-([0-9a-f]+)\s", line)
        if match:
            start, end = (int(x, 16) for x in match.groups())
            fixed = any(low <= start and end <= high for low, high in image_ranges)
        elif line.startswith("Rss:"):
            rss = int(line.split()[1])
            total += rss
            if fixed:
                image += rss
    if total <= 0:
        raise ValueError("smaps contained no resident pages")
    return total, image


def main():
    if len(sys.argv) != 2:
        sys.exit("usage: nelisp-string-block-leak-smoke.py BINARY")
    proc = subprocess.Popen([sys.argv[1], "--repl", "--no-prompt", "--no-print"],
                            stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                            stderr=subprocess.DEVNULL, bufsize=0)
    with open("/proc/%d/maps" % proc.pid) as f:
        image_ranges = elf_image_ranges("/proc/%d/exe" % proc.pid, f.read())


    def rss_kib():
        # The fixed ELF image can fault in code and zero-fill BSS long after
        # startup. It cannot grow; count the dynamic mappings that own sblocks.
        with open("/proc/%d/smaps" % proc.pid) as f:
            total, image = mapping_rss(f.read(), image_ranges)
        return total - image


    def run(form):
        proc.stdin.write((form + "\n").encode())
        proc.stdin.flush()
        out = b""
        while not out.endswith(b"\n"):
            c = proc.stdout.read(1)
            if not c:
                raise SystemExit("FAIL: reader died")
            out += c
        return out.decode().strip()


    ok = True
    batch = ('(progn (setq nl-sb-junk nil nl-sb-i 0)'
             ' (while (< nl-sb-i 5000)'
             '  (setq nl-sb-junk (cons (make-string 256 65) nl-sb-junk)'
             '        nl-sb-i (1+ nl-sb-i)))'
             ' (garbage-collect) (setq nl-sb-junk nil) (garbage-collect)'
             ' (nelisp--write-stdout-bytes "B\\n"))')
    live_probe = ('(progn (garbage-collect)'
                  ' (nelisp--write-stdout-bytes'
                  '  (format "L %d\\n" (nth 4 (nelisp--arena-stats)))))')
    rss = []
    live = []
    for i in range(BATCHES):
        if run(batch) != "B":
            sys.exit("FAIL: batch %d gave no marker" % i)
        got = run(live_probe)
        if not got.startswith("L "):
            sys.exit("FAIL: live-bytes probe answered %r" % got)
        live.append(int(got[2:]))
        rss.append(rss_kib())
    growth = rss[-1] - rss[WARMUP - 1]
    print("leak: dynamic rss after warm-up %d KiB, final %d KiB, growth %d KiB over %d batches (bound %d KiB)"
          % (rss[WARMUP - 1], rss[-1], growth, BATCHES - WARMUP, BOUND_KIB))
    if growth >= BOUND_KIB:
        print("FAIL: leak -- empty string blocks are not returned to the OS")
        ok = False

    live_growth = live[WARMUP - 1 + LIVE_BATCHES] - live[WARMUP - 1]
    print("live: arena live bytes %d -> %d, growth %d B over %d batches (bound %d B)"
          % (live[WARMUP - 1], live[WARMUP - 1 + LIVE_BATCHES], live_growth,
             LIVE_BATCHES, LIVE_BOUND_BYTES))
    if live_growth > LIVE_BOUND_BYTES:
        print("FAIL: REPL lines are retained (macro-expansion cache never invalidated)")
        ok = False

    setup = ('(progn (setq nl-sb-keep (make-vector 2000 nil) nl-sb-i 0)'
             ' (while (< nl-sb-i 2000)'
             '  (aset nl-sb-keep nl-sb-i (make-string 100 (+ 65 (% nl-sb-i 26))))'
             '  (setq nl-sb-i (1+ nl-sb-i)))'
             ' (setq nl-sb-i 1)'
             ' (while (< nl-sb-i 2000) (aset nl-sb-keep nl-sb-i nil) (setq nl-sb-i (+ nl-sb-i 2)))'
             ' (garbage-collect)'
             ' (nelisp--write-stdout-bytes "S\\n"))')
    check = ('(progn (setq nl-sb-bad 0 nl-sb-i 0)'
             ' (while (< nl-sb-i 2000)'
             '  (if (aref nl-sb-keep nl-sb-i)'
             '      (if (equal (aref nl-sb-keep nl-sb-i) (make-string 100 (+ 65 (% nl-sb-i 26)))) nil'
             '        (setq nl-sb-bad (1+ nl-sb-bad))) nil)'
             '  (setq nl-sb-i (1+ nl-sb-i)))'
             ' (let ((s (make-string 300 66)))'
             '   (garbage-collect)'
             '   (if (equal s (make-string 300 66)) nil (setq nl-sb-bad (+ nl-sb-bad 1000))))'
             ' (nelisp--write-stdout-bytes (format "C %d\\n" nl-sb-bad)))')
    if run(setup) != "S":
        sys.exit("FAIL: correctness setup")
    for rnd in range(3):
        got = run(check)
        if got != "C 0":
            print("FAIL: correctness round %d answered %r" % (rnd, got))
            ok = False
        run(batch)
    proc.stdin.close()
    proc.terminate()
    # tools/ai/nelisp-ai.sh gate reads this line; without it a passing run is
    # reported as "ran 0, failed 1".
    print("GATE-COUNT checked=3 findings=%d" % (0 if ok else 1))
    print("string-block leak smoke: %s" % ("PASS" if ok else "FAIL"))
    sys.exit(0 if ok else 1)


if __name__ == "__main__":
    main()
