#!/usr/bin/env python3
"""The async completion budget is bounded and leaves other par rows intact."""
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[1]


class ParBudgetTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        (self.root/'test').mkdir()
        for row in ('par-native-comp-async-responsive', 'par-simple'):
            (self.root/'test'/f'{row}.el').write_text(';; fixture\n')
            (self.root/'test'/f'{row}.gnu').write_text('(t t 39)\n')
        binary = self.root/'fake-nelisp'
        binary.write_text('''#!/usr/bin/env python3
import os, pathlib
pathlib.Path(os.environ['TMPDIR'], 'observed-budget').write_text(os.environ.get('PAR_ASYNC_COMPLETION_TIMEOUT', 'none'))
print('(t t 39)')
print('NEMLSPAR-END')
''')
        binary.chmod(0o755)
        self.command = ['python3', str(REPO/'tools/ai/selfgate/run-par-dump-rows.py'),
                        '--tag', 'test', '--root', str(self.root), '--binary', str(binary),
                        '--dump', str(self.root/'unused.dump'), '--evidence', str(self.root/'evidence')]

    def run_tool(self, value):
        env = dict(os.environ, SELFGATE_ASYNC_COMPLETION_TIMEOUT=value,
                   SELFGATE_CPUS=str(min(os.sched_getaffinity(0))))
        env.pop('PAR_ASYNC_COMPLETION_TIMEOUT', None)
        return subprocess.run(self.command, env=env, capture_output=True, text=True, timeout=20)

    def test_only_async_row_gets_a_larger_outer_and_inner_budget(self):
        r = self.run_tool('400')
        self.assertEqual(r.returncode, 0, r.stdout+r.stderr)
        evidence = self.root/'evidence/test'
        summary = json.loads((evidence/'summary.json').read_text())
        self.assertEqual(len(summary), 2)
        self.assertEqual(summary['par-native-comp-async-responsive']['timeout_seconds'], 430)
        self.assertEqual(summary['par-simple']['timeout_seconds'], 180)
        self.assertTrue(all(v['matches_gnu'] and v['completed'] and v['exit']==0 for v in summary.values()))
        self.assertEqual((evidence/'tmp/par-native-comp-async-responsive/observed-budget').read_text(), '400')
        self.assertEqual((evidence/'tmp/par-simple/observed-budget').read_text(), 'none')

    def test_invalid_or_unbounded_budget_refuses_before_execution(self):
        for value in ('bad', '0', '901'):
            with self.subTest(value=value):
                r = self.run_tool(value)
                self.assertEqual(r.returncode, 2, r.stdout+r.stderr)
                self.assertFalse((self.root/'evidence').exists())


if __name__ == '__main__':
    unittest.main()
