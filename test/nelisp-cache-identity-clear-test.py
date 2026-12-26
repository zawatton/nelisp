#!/usr/bin/env python3
"""The Linux cache identity smoke must start its "fresh" build without units.

Runs the real script in a scratch tree with a stub Emacs.  The build names its
cache directory TARGET-tco; until 2026-12-25 the script cleared TARGET only,
so the "fresh" build was a cached one.
"""
import os
import shutil
import subprocess
import tempfile
import unittest

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SCRIPT = "tools/linux-standalone-cache-identity-test.sh"
STUB = """#!/bin/bash
[ "$1" = --version ] && { echo stub; exit 0; }
d=target/%(dir)s
mkdir -p "$d"
find "$d" -name '*.unit' | wc -l >> target/seen
echo unit > "$d/a.o.1.unit"
echo same > target/nelisp-standalone-eval
"""


class CacheIdentityClear(unittest.TestCase):
    def run_script(self, unit_dir, old_clear=False):
        tmp = tempfile.mkdtemp(prefix="cache-identity-")
        self.addCleanup(shutil.rmtree, tmp)
        os.makedirs(os.path.join(tmp, "tools"))
        stale = os.path.join(tmp, "target/standalone-units/linux-x86_64-tco")
        os.makedirs(stale)
        with open(os.path.join(stale, "old.o.0.unit"), "w") as f:
            f.write("stale\n")
        with open(os.path.join(ROOT, SCRIPT)) as f:
            text = f.read()
        if old_clear:
            new = 'rm -rf "$CACHE_DIR" "$CACHE_DIR"-*'
            self.assertIn(new, text)
            text = text.replace(new, 'rm -rf "$CACHE_DIR"')
        with open(os.path.join(tmp, SCRIPT), "w") as f:
            f.write(text)
        stub = os.path.join(tmp, "emacs")
        with open(stub, "w") as f:
            f.write(STUB % {"dir": unit_dir})
        os.chmod(stub, 0o755)
        p = subprocess.run(["bash", SCRIPT, "--emacs", stub], cwd=tmp,
                           capture_output=True, text=True)
        seen = []
        path = os.path.join(tmp, "target/seen")
        if os.path.exists(path):
            with open(path) as f:
                seen = [int(x) for x in f.read().split()]
        return p.returncode, p.stdout + p.stderr, seen

    def test_fresh_build_sees_no_units(self):
        rc, out, seen = self.run_script("standalone-units/linux-x86_64-tco")
        self.assertEqual(rc, 0, out)
        self.assertEqual(seen, [0, 1], out)

    def test_control_old_clear_keeps_stale_units(self):
        _, out, seen = self.run_script("standalone-units/linux-x86_64-tco", old_clear=True)
        self.assertEqual(seen[0], 1, out)

    def test_moved_cache_directory_fails(self):
        rc, out, _ = self.run_script("elsewhere")
        self.assertEqual(rc, 1, out)
        self.assertIn("clears the wrong directory", out)


if __name__ == "__main__":
    unittest.main()
