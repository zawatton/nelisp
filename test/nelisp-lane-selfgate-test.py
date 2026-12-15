#!/usr/bin/env python3
"""Exercise gate selection and receipt isolation with two instrumented Ir rows."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[1]


class IterationGateTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        def write(name, text, executable=False):
            p = self.root / name
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(text)
            if executable:
                p.chmod(0o755)
        self.write = write
        write('target/nelisp', '#!/bin/sh\nexit 0\n', True)
        write('build/nemacs-runtime.dump', 'dump\n')
        write('vendor/emacs-lisp/emacs-lisp/a.elc', 'bytecode\n')
        write('tools/ai/selfgate/ir-baseline.tsv', 'x\t1\t100\ny\t1\t100\n')
        write('tools/ai/selfgate/size-unsafe-baseline.tsv', 'payload\t0\nunsafe-files\t0\n')
        write('tools/ai/selfgate/run-bare-boot-rows.sh', '#!/bin/sh\necho PASS stub\n')
        write('tools/ai/selfgate/gen-sk-fixture.py', 'import sys\n')
        write('tools/ai/selfgate/run-par-dump-rows.py', '''import json, pathlib, sys
args = sys.argv
out = pathlib.Path(args[args.index('--evidence')+1])/'cand'
out.mkdir(parents=True)
(out/'summary.json').write_text(json.dumps({'row': dict(exit=0, completed=True, matches_gnu=True)}))
print('ROWS=1 MATCH=1')
''')
        write('bin/emacs', '#!/bin/sh\necho "GNU Emacs 31.1"\n', True)
        write('bin/make', '#!/bin/sh\necho PASS\n', True)
        write('bin/taskset', '#!/bin/sh\nshift 2\nexec "$@"\n', True)
        write('bin/valgrind', '''#!/bin/sh
echo "$SELFGATE_ROW $SELFGATE_N" >> calls
echo "I refs: $((1000 + SELFGATE_N * 100))"
''', True)
        write('tools/ai/lane-selfgate.sh', (REPO / 'tools/ai/lane-selfgate.sh').read_text())
        self.env = dict(os.environ, PATH=str(self.root/'bin')+':'+os.environ['PATH'],
                        SELFGATE_EMACS=str(self.root/'bin/emacs'))
        subprocess.run(['git', 'init', '-q'], cwd=self.root, check=True)
        subprocess.run(['git', 'add', '.'], cwd=self.root, check=True)
        subprocess.run(['git', '-c', 'user.name=Test', '-c', 'user.email=test@example.invalid',
                        'commit', '-qm', 'fixture'], cwd=self.root, check=True)

    def run_gate(self, *args):
        return subprocess.run(['bash', 'tools/ai/lane-selfgate.sh', 'HEAD', *args],
            cwd=self.root, env=self.env, text=True, capture_output=True, timeout=30)

    def test_quick_runs_par_and_preserves_full_receipt(self):
        self.write('bench/selfgate/receipt.txt', 'formal sentinel\n')
        r = self.run_gate('--quick')
        self.assertEqual(r.returncode, 0, r.stdout+r.stderr)
        receipt = (self.root/'bench/selfgate/iteration-receipt.txt').read_text()
        self.assertIn('selfgate-iteration-receipt v1', receipt)
        self.assertIn('ok par (ROWS=1 MATCH=1)', receipt)
        self.assertFalse((self.root/'calls').exists())
        self.assertEqual((self.root/'bench/selfgate/receipt.txt').read_text(), 'formal sentinel\n')

    def test_selected_row_regression_check_does_not_demand_improvement(self):
        r = self.run_gate('--rows', 'x')
        self.assertEqual(r.returncode, 0, r.stdout+r.stderr)
        self.assertEqual((self.root/'calls').read_text().splitlines(), ['x 0', 'x 1'])
        receipt = (self.root/'bench/selfgate/iteration-receipt.txt').read_text()
        self.assertIn('  x\t100\t100\t+0.00', receipt)
        self.assertNotIn('  y\t', receipt)

    def test_unknown_row_fails_before_measurement(self):
        r = self.run_gate('--rows', 'unknown')
        self.assertEqual(r.returncode, 2, r.stdout+r.stderr)
        self.assertIn('unknown Ir row', r.stderr)
        self.assertFalse((self.root/'calls').exists())
        self.assertFalse((self.root/'bench/selfgate/receipt.txt').exists())

    def test_full_mode_still_checks_every_row(self):
        r = self.run_gate()
        self.assertEqual(r.returncode, 0, r.stdout+r.stderr)
        self.assertEqual((self.root/'calls').read_text().splitlines(), ['x 0', 'x 1', 'y 0', 'y 1'])
        receipt = (self.root/'bench/selfgate/receipt.txt').read_text()
        self.assertTrue(receipt.startswith('selfgate-receipt v1'))
        self.assertIn('  y\t100\t100\t+0.00', receipt)

    def test_missing_or_empty_par_evidence_is_not_green(self):
        for code in ('raise SystemExit(7)\n',
                     "import pathlib, sys\np=pathlib.Path(sys.argv[sys.argv.index('--evidence')+1])/'cand'\np.mkdir(parents=True)\n(p/'summary.json').write_text('{}')\n"):
            with self.subTest(code=code):
                self.write('tools/ai/selfgate/run-par-dump-rows.py', code)
                r = self.run_gate('--quick')
                self.assertEqual(r.returncode, 1, r.stdout+r.stderr)
                self.assertIn('FAIL par: runner failed or produced no valid rows', r.stdout)

    def test_full_receipt_refuses_uncommitted_source(self):
        self.write('tools/ai/selfgate/ir-baseline.tsv', 'changed\n')
        r = self.run_gate()
        self.assertEqual(r.returncode, 2, r.stdout+r.stderr)
        self.assertIn('commit source changes', r.stderr)

    def test_rows_requires_a_row(self):
        r = self.run_gate('--rows')
        self.assertEqual(r.returncode, 2)
        self.assertIn('--rows requires at least one', r.stderr)

    def test_failed_ir_process_cannot_pass_with_callgrind_failure_counts(self):
        self.write('bin/valgrind', '#!/bin/sh\necho "I refs: 1000"\nexit 17\n', True)
        r = self.run_gate('--rows', 'x')
        self.assertEqual(r.returncode, 1, r.stdout+r.stderr)
        self.assertIn('FAIL ir: x did not run', r.stdout)
        evidence = Path(next(line.split(': ', 1)[1] for line in r.stdout.splitlines()
                             if line.startswith('evidence: ')))
        self.assertIn('I refs: 1000', (evidence / 'ir-x-0.log').read_text())

    def test_nonpositive_ir_delta_is_not_a_performance_improvement(self):
        self.write('bin/valgrind', '#!/bin/sh\necho "I refs: 1000"\n', True)
        r = self.run_gate('--rows', 'x')
        self.assertEqual(r.returncode, 1, r.stdout+r.stderr)
        self.assertIn('non-positive instruction delta', r.stdout)


if __name__ == '__main__':
    unittest.main()
