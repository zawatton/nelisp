#!/usr/bin/env python3
"""The row profiler must retain small functions, call edges and contexts."""
import importlib.util
from pathlib import Path
import tempfile
import unittest
from unittest import mock

MODULE = Path(__file__).resolve().parents[1] / 'tools/ai/callgrind-row-delta.py'
spec = importlib.util.spec_from_file_location('callgrind_row_delta', MODULE)
delta = importlib.util.module_from_spec(spec)
spec.loader.exec_module(delta)


class CallgrindRowDeltaTest(unittest.TestCase):
    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.path = Path(self.directory.name) / 'profile'
        self.binary = Path('fixture-elf')
        symbols = '0000000000402000 T nc_42\n0000000000403000 T _fini\n'
        patch = mock.patch.object(delta.subprocess, 'check_output', return_value=symbols)
        patch.start()
        self.addCleanup(patch.stop)

    def write(self, summary=19):
        self.path.write_text(f'''events: Ir
positions: line
summary: {summary}
fn=(1) 0x0000000000402000
0 10
cfn=(2) small
calls=1 0
0 3
fn=(2)
0 3
fn=(3) 0x0000000000402000'2
0 6
''')

    def test_self_inclusive_and_contexts(self):
        self.write()
        total, result = delta.profile(self.path, self.binary)
        self.assertEqual(total, 19)
        self.assertEqual(dict(result), {'nc_42': [16, 19], 'small': [3, 3]})

    def test_incomplete_profile_is_rejected(self):
        self.write(summary=20)
        with self.assertRaisesRegex(ValueError, 'self Ir sum differs'):
            delta.profile(self.path, self.binary)

    def test_instruction_positions_include_absolute_hex_addresses(self):
        self.path.write_text('events: Ir\npositions: instr line\nsummary: 19\n'
                             'fn=(1) 0x0000000000402000\n0x402000 0 10\n'
                             'cfn=(2) small\ncalls=1 0x403000 0\n+4 * 3\n'
                             'fn=(2)\n0x403000 0 3\n'
                             "fn=(3) 0x0000000000402000'2\n0x402000 0 6\n")
        total, result = delta.profile(self.path, self.binary)
        self.assertEqual(total, 19)
        self.assertEqual(dict(result), {'nc_42': [16, 19], 'small': [3, 3]})

    def test_absolute_order_keeps_a_disappearing_native_owner(self):
        base = delta.collections.defaultdict(lambda: [0, 0], {'FX:replace-match': [10, 100]})
        candidate = delta.collections.defaultdict(lambda: [0, 0], {'VM:call': [30, 50]})
        self.assertEqual(delta.ranked_names(base, candidate, 1, 'absolute')[0],
                         'FX:replace-match')
        self.assertEqual(delta.ranked_names(base, candidate, 1, 'increase')[0], 'VM:call')

    def test_setup_cancels_and_owner_is_named(self):
        self.write()
        zero = self.path.with_suffix('.zero')
        zero.write_text('events: Ir\npositions: line\nsummary: 4\nfn=nc_42\n0 4\n')
        total, result = delta.slope(self.path, zero, self.binary, {'nc_42': 'pinned'})
        self.assertEqual(total, 15)
        self.assertEqual(result['FX:pinned'], [12, 15])
        self.assertEqual(result['runtime:small'], [3, 3])

    def test_direct_entry_and_interior_address_keep_the_row_owner(self):
        self.path.write_text('events: Ir\npositions: line\nsummary: 4\n'
                             'fn=nc_d_42\n0 3\nfn=0x0000000000402001\n0 1\n')
        zero = self.path.with_suffix('.zero')
        zero.write_text('events: Ir\npositions: line\nsummary: 0\nfn=nc_d_42\n0 0\n')
        total, result = delta.slope(self.path, zero, self.binary, {'nc_42': 'pinned'})
        self.assertEqual(total, 4)
        self.assertEqual(result['AOT:pinned [nc_d_42]'], [3, 3])
        self.assertEqual(result['FX:pinned+0x1'], [1, 1])


if __name__ == '__main__':
    unittest.main()
