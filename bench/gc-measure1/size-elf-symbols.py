#!/usr/bin/env python3
"""Fill zero ELF64 function symbol sizes on a profiling copy of the reader."""

import argparse
import bisect
import os
import shutil
import struct
from pathlib import Path

ELF_HEADER = struct.Struct("<16sHHIQQQIHHHHHH")
SECTION = struct.Struct("<IIQQQQIIQQ")
SYMBOL = struct.Struct("<IBBHQQ")
SYMTAB = 2
FUNC = 2
EXECINSTR = 4


def sized_copy(source, destination):
    data = bytearray(source.read_bytes())
    ident, _, machine, _, _, _, table, _, _, _, _, stride, count, _ = ELF_HEADER.unpack_from(data)
    if ident[:6] != b"\x7fELF\x02\x01" or machine != 62 or stride != SECTION.size:
        raise ValueError("Expected a little-endian Linux x86-64 ELF")
    sections = [SECTION.unpack_from(data, table + stride * index) for index in range(count)]
    changed = 0
    for _, kind, _, _, start, size, _, _, _, sym_stride in sections:
        if kind != SYMTAB or sym_stride != SYMBOL.size:
            continue
        functions = {}
        for index in range(start, start + size, sym_stride):
            _, info, _, section, address, old_size = SYMBOL.unpack_from(data, index)
            if section < len(sections) and sections[section][2] & EXECINSTR and info & 15 == FUNC:
                functions.setdefault(section, []).append((address, index, old_size))
        for section, entries in functions.items():
            text = sections[section]
            addresses = sorted({entry[0] for entry in entries} | {text[3] + text[5]})
            for address, index, old_size in entries:
                if not old_size:
                    end = addresses[bisect.bisect_right(addresses, address)]
                    struct.pack_into("<Q", data, index + 16, end - address)
                    changed += 1
    if not changed:
        raise ValueError("Did not find unsized functions")
    with destination.open("xb") as output:
        output.write(data)
    shutil.copymode(source, destination)
    print(f"Sized {changed} profiling symbols")


parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("source", type=Path)
parser.add_argument("destination", type=Path)
args = parser.parse_args()
sized_copy(args.source, args.destination)
