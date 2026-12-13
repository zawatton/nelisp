"""Symbolize sample.py output using the matching maps file and unstripped ELF."""
import bisect
import collections
import sys
from elftools.elf.elffile import ELFFile

regions = []
for line in open(sys.argv[1]):
    extent, mode, offset, *extra = line.split()
    if "x" not in mode or len(extra) != 3 or not extra[-1].startswith("/"):
        continue
    lo, hi = [int(s, 16) for s in extent.split("-")]
    path = extra[-1]
    with open(path, "rb") as binary:
        elf = ELFFile(binary)
        bias = 0 if elf.header.e_type == "ET_EXEC" else lo - int(offset, 16)
        symbols = elf.get_section_by_name(".symtab") or elf.get_section_by_name(".dynsym")
        rows = sorted((s.entry.st_value + bias, s.name) for s in symbols.iter_symbols()
                      if s.entry.st_value and s.name and s.entry.st_shndx != "SHN_ABS"
                      and s.entry.st_info.type in ("STT_FUNC", "STT_NOTYPE"))
        regions.append((lo, hi, path.split("/")[-1], rows))

counts = collections.Counter()
for line in sys.stdin:
    pc = int(line.split()[0], 16)
    name = "unknown"
    for lo, hi, obj, rows in regions:
        if lo <= pc < hi:
            i = bisect.bisect_right(rows, (pc, "\uffff")) - 1
            name = rows[i][1] if i >= 0 else obj
            break
    counts[name] += 1
for name, n in counts.most_common():
    print(n, name)
