#!/usr/bin/env python3
"""Controls for excluding bounded ELF demand paging from the leak gauge."""
import importlib.util
import os
from pathlib import Path
import struct
import tempfile
import unittest

spec = importlib.util.spec_from_file_location(
    "string_leak", Path(__file__).with_name("nelisp-string-block-leak-smoke.py"))
leak = importlib.util.module_from_spec(spec)
spec.loader.exec_module(leak)


def smaps(text, bss, heap):
    return (f"00400000-00500000 r-xp 00000000 00:00 1 /native\nRss: {text} kB\n"
            f"00600000-00800000 rw-p 00000000 00:00 0\nRss: {bss} kB\n"
            f"200000000000-200000400000 rw-p 00000000 00:00 0\nRss: {heap} kB\n")


def dynamic(snapshot, ranges):
    total, image = leak.mapping_rss(snapshot, ranges)
    return total - image


class ResidentGauge(unittest.TestCase):
    ranges = [(0x400000, 0x500000), (0x600000, 0x800000)]

    def test_code_and_bss_warming_is_not_a_string_leak(self):
        before = smaps(4, 4, 16)
        after = smaps(900, 1040, 16)
        old_growth = leak.mapping_rss(after, [])[0] - leak.mapping_rss(before, [])[0]
        self.assertGreaterEqual(old_growth, leak.BOUND_KIB)  # old gauge is red
        self.assertEqual(dynamic(after, self.ranges) - dynamic(before, self.ranges), 0)

    def test_actual_dynamic_growth_remains_red(self):
        before = smaps(4, 4, 16)
        after = smaps(900, 1040, 2064)
        growth = dynamic(after, self.ranges) - dynamic(before, self.ranges)
        self.assertEqual(growth, 2048)
        self.assertGreaterEqual(growth, leak.BOUND_KIB)

    def test_mapping_crossing_image_boundary_is_not_subtracted(self):
        snapshot = "007ff000-00900000 rw-p 00000000 00:00 0\nRss: 1024 kB\n"
        self.assertEqual(leak.mapping_rss(snapshot, self.ranges), (1024, 0))

    def test_empty_snapshot_cannot_pass(self):
        with self.assertRaises(ValueError):
            leak.mapping_rss("", self.ranges)

    def test_unknown_image_keeps_total_rss(self):
        with tempfile.NamedTemporaryFile() as f:
            f.write(b"unknown executable")
            f.flush()
            self.assertEqual(leak.elf_image_ranges(f.name, ""), [])
        self.assertEqual(leak.mapping_rss(smaps(4, 4, 16), []), (24, 0))

    def elf(self, path, kind, address):
        page = os.sysconf("SC_PAGE_SIZE")
        header = bytearray(64)
        header[:6] = b"\x7fELF\x02\x01"
        struct.pack_into("<H", header, 16, kind)
        struct.pack_into("<Q", header, 32, 64)
        struct.pack_into("<HH", header, 54, 56, 1)
        ph = struct.pack("<IIQQQQQQ", 1, 6, 0, address, 0, page, page * 3, page)
        path.write_bytes(header + ph)
        return page

    def test_load_memory_extent_includes_bss(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "native"
            page = self.elf(path, 2, 0x400000)
            self.assertEqual(leak.elf_image_ranges(path, ""),
                             [(0x400000, 0x400000 + 3 * page)])

    def test_pie_bias_comes_from_this_executable(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "native spaced"
            page = self.elf(path, 3, 0)
            base = 0x700000000000
            maps = ("600000000000-600000001000 r--p 00000000 00:00 1 /another/native\n"
                    f"{base:x}-{base+page:x} r--p 00000000 00:00 2 {path}\n")
            self.assertEqual(leak.elf_image_ranges(path, maps), [(base, base + 3 * page)])

    def test_real_process_image_is_a_bounded_part_of_rss(self):
        ranges = leak.elf_image_ranges("/proc/self/exe", Path("/proc/self/maps").read_text())
        total, image = leak.mapping_rss(Path("/proc/self/smaps").read_text(), ranges)
        self.assertGreater(image, 0)
        self.assertGreater(total, image)


if __name__ == "__main__":
    unittest.main()
