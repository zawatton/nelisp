#!/usr/bin/env python3
"""Against-the-checker controls; run under ulimit -v 8388608."""
import copy
import gzip
import importlib.util
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('accept', ROOT / 'tools/ai/native-kit-accept.py')
accept = importlib.util.module_from_spec(spec)
spec.loader.exec_module(accept)


def fixture():
    data = bytearray(5120 + 32 + 16 + 48 + 16)
    def put(off, value):
        struct.pack_into('<Q', data, off, value)
    for off, value in [(0, (1 << 32) | 1179407692), (8, 32), (64, 0x35425553),
                       (72, 0x200000000000), (80, 0x200040000000), (88, 5120),
                       (5120, 32), (5128, 21754191157611598), (5136, 8), (5144, 8),
                       (5152, 1397773107), (5168, 1195655758), (5176, 5),
                       (5216, 1380732981)]:
        put(off, value)
    return data


class Controls(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(dir=ROOT / 'target')
        self.addCleanup(self.tmp.cleanup)
        self.a, self.b = [Path(self.tmp.name) / n for n in ('a', 'b')]
        self.a.write_bytes(fixture())
        self.b.write_bytes(fixture())

    def test_legacy_dump_is_readable_for_comparison(self):
        data = bytearray(fixture())
        struct.pack_into('<Q', data, 0, 1179407692)
        struct.pack_into('<Q', data, 5216, 1380732980)
        self.a.write_bytes(data)
        image, sections, pointers, count = accept.diff.image(self.a)
        try:
            self.assertEqual(len(sections), 5)
            self.assertEqual(count, 0)
            self.assertEqual(list(pointers), [0] * 4)
        finally:
            image.close()

    def test_identity_and_digest(self):
        r = accept.diff.compare(self.a, self.b)
        self.assertEqual(len(r['sections']), 5)
        self.assertTrue(all(s['equal'] for s in r['sections']))
        self.assertEqual(r['image_sha256'][0], r['image_sha256'][1])
        self.assertEqual([], accept.validate(r, r))

    def test_new_header_and_trailer_noise_rejected(self):
        base = accept.diff.compare(self.a, self.b)
        for off in (96, 5184):
            data = fixture()
            data[off] ^= 1
            self.b.write_bytes(data)
            result = accept.diff.compare(self.a, self.b)
            self.assertTrue(accept.validate(base, result))

    def test_unknown_kind_rejected(self):
        base = accept.diff.compare(self.a, self.b)
        for kind, n in [('size=24,tag=3', 1), ('size=32,tag=63', 2)]:
            r = copy.deepcopy(base)
            r['left_only']['kinds'][kind] = n
            self.assertTrue(accept.validate(base, r))

    def test_malformed_relocation_refused(self):
        data = fixture()
        struct.pack_into('<Q', data, 24, 1)
        self.b.write_bytes(data)
        with self.assertRaisesRegex(ValueError, 'relocation count'):
            accept.diff.compare(self.a, self.b)

    def test_mapped_slots_and_exact_file_end(self):
        data = fixture()
        slots_off = (len(data) + 4095) & -4096
        struct.pack_into('<Q', data, 64, 0x36425553)
        struct.pack_into('<2Q', data, 96, slots_off, 1 << 24)
        struct.pack_into('<Q', data, 5176, 6)
        self.b.write_bytes(data)
        with self.b.open('r+b') as stream:
            stream.truncate(slots_off + (1 << 24))
        result = accept.diff.compare(self.a, self.b)
        self.assertEqual(result['sections'][-1]['name'], 'slots')
        self.assertEqual(result['sections'][-1]['length_delta'], 1 << 24)
        with self.b.open('r+b') as stream:
            stream.truncate(self.b.stat().st_size - 1)
        with self.assertRaisesRegex(ValueError, 'mapped intern extent'):
            accept.diff.compare(self.a, self.b)

    def test_code_comparison_is_streamed_and_exact(self):
        self.assertTrue(accept.identical(self.a, self.b))
        with self.b.open('ab') as f:
            f.write(b'changed code')
        self.assertFalse(accept.identical(self.a, self.b))

    def test_cli_closes_compressed_regions(self):
        path = Path(self.tmp.name) / 'regions.csv.gz'
        data = fixture()
        data[96] = 1
        self.b.write_bytes(data)
        subprocess.run([sys.executable, str(ROOT / 'tools/ai/native-kit-dump-diff.py'),
                        str(self.a), str(self.b), '--regions', str(path)],
                       stdout=subprocess.DEVNULL, check=True)
        with gzip.open(path, 'rt') as stream:
            self.assertIn('header,96,97,96,97', stream.read())


if __name__ == '__main__':
    unittest.main()
