#!/usr/bin/env python3
"""A fresh reference must fail closed on incomplete or stale evidence."""
import copy
import importlib.util
from pathlib import Path
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('control_ir', ROOT / 'tools/ai/selfgate/control-ir.py')
control = importlib.util.module_from_spec(spec)
spec.loader.exec_module(control)


class ControlIRTest(unittest.TestCase):
    expected = [('first', 2, '90'), ('second', 1, '80')]
    raw = '1\tfirst\t2\t90\t100\t1\t30\t230\n1\tsecond\t1\t80\t70\t2\t20\t90\n'

    def setUp(self):
        self.identity = dict(root='base', commit='a' * 40, tree='b' * 40,
                             binary_sha256='binary', dump_sha256='dump')
        self.record = dict(format=control.FORMAT, complete=True, runtime=self.identity,
                           harness_sha256='harness', configuration={'work_dir': 'fixed'}, raw_tsv=self.raw)
        for name, result in [('runtime_identity', self.identity), ('harness_digest', 'harness'),
                             ('configuration', {'work_dir': 'fixed'}), ('expected_rows', self.expected)]:
            patch = mock.patch.object(control, name, return_value=result)
            patch.start(); self.addCleanup(patch.stop)

    def test_complete_control_keeps_real_positive_counts(self):
        rows = control.validate(self.record, 'a' * 40)
        self.assertEqual([(row['name'], row['per']) for row in rows], [('first', 100), ('second', 70)])

    def test_missing_duplicate_and_reordered_rows_are_rejected(self):
        lines = self.raw.splitlines(keepends=True)
        for raw in (lines[0], lines[0] * 2, ''.join(reversed(lines))):
            with self.subTest(raw=raw), self.assertRaises(ValueError):
                control.parse_rows(raw, self.expected)

    def test_counter_arithmetic_and_iterations_are_checked(self):
        for raw in (self.raw.replace('\t100\t', '\t99\t'),
                    self.raw.replace('first\t2\t', 'first\t3\t'),
                    self.raw.replace('230\n', '0\n'),
                    self.raw.replace('1\tsecond', '2\tsecond')):
            with self.subTest(raw=raw), self.assertRaises(ValueError):
                control.parse_rows(raw, self.expected)

    def test_wrong_base_and_incomplete_record_are_rejected(self):
        with self.assertRaisesRegex(ValueError, 'requested base'):
            control.validate(self.record, 'c' * 40)
        record = copy.deepcopy(self.record); record['complete'] = False
        with self.assertRaisesRegex(ValueError, 'incomplete'):
            control.validate(record, 'a' * 40)

    def test_changed_runtime_artifact_is_rejected(self):
        record = copy.deepcopy(self.record); record['runtime']['dump_sha256'] = 'another dump'
        with self.assertRaisesRegex(ValueError, 'artifact identity'):
            control.validate(record, 'a' * 40)

    def test_changed_harness_or_inputs_are_rejected(self):
        for key, value in [('harness_sha256', 'other'), ('configuration', {'work_dir': 'random'})]:
            record = copy.deepcopy(self.record); record[key] = value
            with self.subTest(key=key), self.assertRaises(ValueError):
                control.validate(record, 'a' * 40)


if __name__ == '__main__':
    unittest.main()
