"""Anonymous context reporting preserves measured self-time accounting."""
import importlib.util
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('profiler', ROOT / 'tools/dev/nelisp-profiler.py')
profiler = importlib.util.module_from_spec(spec)
spec.loader.exec_module(profiler)

class ContextTest(unittest.TestCase):
    def test_small_anonymous_edge_survives_top_edge_limit(self):
        functions = [('[unattributed]', 1, 7, 9, [0, 0, 0, 7, 0])]
        edges = [(f'large-{i}', 'named', 1, 1000) for i in range(301)]
        edges += [('small-caller', '[unattributed]', 1, 9)]
        with tempfile.TemporaryDirectory() as tmp:
            report = Path(tmp) / 'report'
            with patch.object(profiler, 'read_profile', return_value=(functions, edges, 1, 0, 0, 10, 0, 0)), patch.object(profiler, 'row_names', return_value=set()):
                profiler.render(Path(tmp) / 'unused', report)
            text = report.read_text()
            self.assertIn('small-caller\t[unattributed]\t1\t9', text)
            self.assertIn('inclusive edges; overlapping', text)
            table = Path(str(report) + '.tsv').read_text()
            self.assertIn('function\t[unattributed]\t\t1\t7\t9\tnative', table)
            self.assertEqual(table.count('edge\t[unattributed]\tsmall-caller'), 1)

if __name__ == '__main__':
    unittest.main()
