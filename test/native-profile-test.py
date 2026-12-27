#!/usr/bin/env python3
"""Test tools/ai/native-profile.py on the built runtime (needs valgrind)."""
import hashlib
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
TOOL = ROOT / 'tools/ai/native-profile.py'
BINARY = next((p for p in (ROOT / 'target/nelisp-dynamic', ROOT / 'target/nelisp') if p.exists()), None)
DUMP = ROOT / 'build/nemacs-runtime.dump'


def profile(form, *options):
    return subprocess.run([sys.executable, str(TOOL), form, '-n', '200', '--warm', '50', '--top', '0', *options],
                          cwd=ROOT, capture_output=True, text=True)


def total(output):
    return float(re.search(r'([-\d.]+) instructions/op', output)[1])


@unittest.skipUnless(BINARY and DUMP.exists() and shutil.which('valgrind'),
                     'needs a built runtime, its dump and valgrind')
class NativeProfile(unittest.TestCase):
    def test_names_and_subtraction(self):
        digest = hashlib.sha256(BINARY.read_bytes()).hexdigest()
        called = profile('(natnump 3)')
        self.assertEqual(called.returncode, 0, called.stderr)
        self.assertRegex(called.stdout, r'fxir\s+natnump \(nc_\d+\)')
        self.assertNotRegex(called.stdout, r'0x[0-9a-f]{6}')
        empty = profile('nil')
        self.assertEqual(empty.returncode, 0, empty.stderr)
        self.assertLess(abs(total(empty.stdout)), 60)  # run-to-run noise at n=200
        self.assertGreater(total(called.stdout), 300)
        # Negative control: the row check above rejects a form that never calls natnump.
        self.assertNotRegex(empty.stdout, r'fxir\s+natnump \(nc_')
        self.assertEqual(hashlib.sha256(BINARY.read_bytes()).hexdigest(), digest)

    def test_builtin_arm_is_named(self):
        done = profile('(make-string 3 97)')
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertRegex(done.stdout, r'builtin\s+nl_apply_builtin_(?:frame_)?leaf_\d+_w \(make-string\)')

    def test_stripped_binary_fails(self):
        with tempfile.TemporaryDirectory() as tmp:
            stripped = Path(tmp) / 'nelisp'
            subprocess.run(['strip', '-o', str(stripped), str(BINARY)], check=True)
            done = profile('(natnump 3)', '--binary', str(stripped))
        self.assertEqual(done.returncode, 1)
        self.assertIn('no function symbols', done.stderr)

    def test_signalling_form_fails(self):
        done = profile('(car 1)')
        self.assertEqual(done.returncode, 1)
        self.assertIn('run failed', done.stderr)


if __name__ == '__main__':
    os.chdir(ROOT)
    unittest.main()
