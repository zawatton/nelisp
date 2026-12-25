"""Streaming profile parser controls for instruction+line positions."""
import importlib.util
import os
from pathlib import Path
import tempfile
import unittest

module_path = Path(os.getenv('RX_CALLGRIND_MODULE',
                            str(Path(__file__).resolve().parents[1] /
                                'tools/ai/rxnative/callgrind-diff.py')))
spec = importlib.util.spec_from_file_location('rx_callgrind_diff', module_path)
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)


class ProfileControls(unittest.TestCase):
    def read_profile(self, body):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / 'profile.cg'
            path.write_text(body)
            return module.profile(path, Path(__file__),
                                  ([0x1000], [(0x1000, 'entry')]))

    def test_instruction_line_positions_and_copied_artifact(self):
        costs, calls = self.read_profile('''cmd: target/nelisp --eval test
positions: instr line
events: Ir
ob=(1) /frozen/pin/target/nelisp
fn=(1) 0x1000
0x1000 0 3
+1 * 2
cfn=(2) leaf
calls=2 0x1004 1
* * 6
totals: 11
''')
        self.assertEqual(costs['entry'], 11)
        self.assertEqual(calls['leaf'], 2)

    def test_line_only_profile(self):
        costs, _ = self.read_profile('''positions: line
events: Ir
ob=(1) /library.so
fn=(1) leaf
1 7
totals: 7
''')
        self.assertEqual(costs['leaf'], 7)


if __name__ == '__main__':
    unittest.main()
