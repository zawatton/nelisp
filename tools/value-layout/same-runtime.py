#!/usr/bin/env python3
"""Prove that two runtimes differ only in what they record about their sources.

  same-runtime.py BASE NEW

A runtime embeds three SHA-256 values that change with any source edit: the
identity of the build sources, the expected hash of the startup evidence and the
build digest.  Everything else must be equal byte for byte.  Build both with the
same checkout path and NELISP_REPRODUCIBLE_BUILD=1, NELISP_VERSION and
NELISP_SOURCE_REVISION, which are embedded as well.
"""
from pathlib import Path
import re
import sys

FIELDS = (("build source identity",
           re.compile(rb'nelisp-native-cache--build-source-identity "([0-9a-f]{64})"')),
          ("startup evidence hash", re.compile(rb'\(expected-hash "([0-9a-f]{64})"\)')),
          ("build digest", re.compile(rb"\x7fNELISP-BLDDGST\x01(.{32})", re.S)))


def masked(data):
    """DATA with the recorded hashes zeroed, and their names in file order."""
    out, names = bytearray(data), []
    for name, pattern in FIELDS:
        for m in pattern.finditer(data):
            out[m.start(1):m.end(1)] = bytes(m.end(1) - m.start(1))
            names.append(name)
    return bytes(out), names


def main():
    if len(sys.argv) != 3:
        raise SystemExit(__doc__)
    base, new = (Path(p).read_bytes() for p in sys.argv[1:])
    (left, names), (right, others) = masked(base), masked(new)
    same = left == right and names == others and len(set(names)) == len(FIELDS)
    raw = sum(a != b for a, b in zip(base, new)) if len(base) == len(new) else "all"
    print(f"SAME-RUNTIME bytes={len(base)}/{len(new)} differing={raw} "
          f"recorded-hashes={len(names)} other={0 if same else 'YES'} {'PASS' if same else 'FAIL'}")
    return not same


if __name__ == "__main__":
    raise SystemExit(main())
