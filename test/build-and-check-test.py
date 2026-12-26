#!/usr/bin/env python3
"""Test tools/ai/build-and-check.py with a small fake tree and fake runtime."""
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

TOOL = Path(__file__).resolve().parents[1] / 'tools/ai/build-and-check.py'

# Called as `nelisp --cold-load-from DUMP --eval FORM'.  It prints "ok" for a
# row unless the dump's text names the row as broken.
RUNTIME = r'''#!/bin/sh
case "$4" in *BASE-PAIR-OK*)
  if grep -qx other-binary "$2"; then exit 1; fi
  echo BASE-PAIR-OK; exit 0;;
esac
row=$(printf '%s' "$4" | grep -o 'par-[a-z]*\.el' | tail -1)
if grep -qx "${row%.el}" "$2"; then echo broken; else echo ok; fi
echo NEMLSPAR-END
'''

MAKEFILE = '''standalone-reader-dynamic:
\t@echo compiling; test ! -e fail-build || { echo 'BOOM in unit x.o'; exit 1; }
'''

BAKE = '''bake-runtime-dump:
\t@test ! -e fail-bake || { echo 'BAKE BOOM'; exit 1; }; cp dump-content $(NEMACS_RUNTIME_DUMP)
'''


class BuildAndCheck(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        for name in ('test', 'target', 'build', 'mk'):
            (self.root / name).mkdir()
        for row in ('par-one', 'par-two', 'par-three'):
            (self.root / 'test' / f'{row}.el').write_text(';;\n')
            (self.root / 'test' / f'{row}.gnu').write_text('ok\n')
        self.binary = self.root / 'target/nelisp-dynamic'
        self.binary.write_text(RUNTIME)
        self.binary.chmod(0o755)
        (self.root / 'Makefile').write_text(MAKEFILE)
        (self.root / 'mk/emacs-lib.mk').write_text(BAKE)

    def run_tool(self, *options):
        return subprocess.run([sys.executable, str(TOOL), '--root', str(self.root), *options],
                              capture_output=True, text=True)

    def test_only_new_failures_are_listed(self):
        dump = self.root / 'build/nemacs-runtime.dump'
        dump.write_text('par-two\n')
        saved = self.run_tool('--save-base')
        self.assertEqual(saved.returncode, 0, saved.stderr)
        (self.root / 'dump-content').write_text('par-two\npar-three\n')
        done = self.run_tool('--shards', '2')
        self.assertEqual(done.returncode, 1, done.stdout + done.stderr)
        self.assertIn('NEW FAILURE par-three', done.stdout)
        self.assertNotIn('NEW FAILURE par-two', done.stdout)
        self.assertNotIn('NEW FAILURE par-one', done.stdout)
        self.assertIn('new failures: 1', done.stdout)
        # The same rows with nothing newly broken pass.
        (self.root / 'dump-content').write_text('par-two\n')
        done = self.run_tool()
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        self.assertIn('new failures: 0', done.stdout)

    def test_save_base_wants_a_pair_that_loads(self):
        (self.root / 'build/nemacs-runtime.dump').write_text('other-binary\n')
        done = self.run_tool('--save-base')
        self.assertEqual(done.returncode, 2)
        self.assertIn('loads in none of', done.stderr)
        self.assertFalse((self.root / 'build/base/nelisp').exists())
        # The older binary that does load it is taken instead of the new one.
        older = self.root / 'target/nelisp'
        older.write_text(RUNTIME.replace('other-binary', 'nothing'))
        older.chmod(0o755)
        done = self.run_tool('--save-base')
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual((self.root / 'build/base/nelisp').read_text(), older.read_text())

    def test_stops_at_the_failing_stage(self):
        (self.root / 'dump-content').write_text('')
        (self.root / 'fail-build').touch()
        done = self.run_tool()
        self.assertEqual(done.returncode, 2)
        self.assertIn('stage build failed', done.stderr)
        self.assertIn('BOOM in unit x.o', done.stderr)
        self.assertNotIn('# bake', done.stdout)
        (self.root / 'fail-build').unlink()
        (self.root / 'fail-bake').touch()
        done = self.run_tool()
        self.assertEqual(done.returncode, 2)
        self.assertIn('BAKE BOOM', done.stderr)
        self.assertNotIn('# rows', done.stdout)

    def test_refuses_to_overwrite_the_base_and_unknown_rows(self):
        dump = self.root / 'build/nemacs-runtime.dump'
        dump.write_text('')
        done = self.run_tool('--base-binary', str(self.binary), '--base-dump', str(dump))
        self.assertEqual(done.returncode, 2)
        self.assertIn('overwritten', done.stderr)
        done = self.run_tool('--no-build', '--no-bake', '--row', 'par-none')
        self.assertEqual(done.returncode, 2)
        self.assertIn('par-none', done.stderr)


if __name__ == '__main__':
    unittest.main()
