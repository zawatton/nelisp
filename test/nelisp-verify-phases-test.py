#!/usr/bin/env python3
"""Verifier phases and binary reuse, with stub builds (Linux x86_64 only).

A fake tree holds the real verify-cross-platform.sh, stamp tool and Linux eval
and reader smoke scripts; `emacs' is a stub that writes a tiny binary and logs
each build.  Checks that the phases partition the run, that the eval and reader
smokes reuse a stamped binary, and that a foreign binary, a changed source or a
missing stamp is rebuilt.

Run:  python3 -I test/nelisp-verify-phases-test.py
"""
import os
import platform
import shutil
import subprocess
import tempfile
import unittest

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
REAL = ["scripts/verify-cross-platform.sh", "tools/nelisp-standalone-reader-build.sh",
        "tools/nelisp-version.sh", "tools/linux-standalone-eval-test.sh",
        "tools/linux-standalone-reader-test.sh", "VERSION"]
STUB_PHASES = ["tools/linux-os-compat-test.sh", "tools/selfhost-test.sh",
               "tools/linux-standalone-cache-identity-test.sh",
               "tools/build-standalone-tarball.sh", "tools/verify-standalone-tarball.sh"]
EMACS = """#!/bin/sh
[ "$1" = --version ] && { echo "GNU Emacs 31.1 (stub)"; exit 0; }
case "$*" in
  *build-reader*) out=target/nelisp ;;
  *) out=target/nelisp-standalone-eval ;;
esac
mkdir -p target
printf '#!/bin/sh\\nexit 3\\n' > "$out"; chmod +x "$out"
echo "$out" >> builds.log
"""
MAKEFILE = """compile:
\t@echo compiled
standalone-reader:
\t@bash tools/nelisp-standalone-reader-build.sh --target linux-x86_64 -- "$(EMACS)" -f nelisp-standalone-build-reader
"""


@unittest.skipUnless(platform.system() == "Linux" and platform.machine() == "x86_64",
                     "drives the Linux branch of the verifier")
class Phases(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp)
        for rel in REAL:
            shutil.copy(os.path.join(ROOT, rel), self.path(rel))
        for rel in STUB_PHASES:
            self.write(rel, '#!/bin/sh\necho "STUB %s"\n' % os.path.basename(rel))
        self.write("tools/build-standalone-parallel.sh",
                   '#!/bin/sh\necho "STUB parallel"\n"$PWD/emacs" -f nelisp-standalone-build\n')
        self.write("emacs", EMACS)
        self.write("Makefile", MAKEFILE)
        for d in ("lisp", "src", "packages", "vendor", "templates", "standalone-compat"):
            self.write(d + "/x.el", ";; x\n")
        self.write("test/nelisp-prelude-bytecode-parity-fixtures.tsv", "x\n")
        self.write("test/fixtures/native-bytecode/gnu-31.1-opcodes.json", "{}\n")
        self.env = {k: v for k, v in os.environ.items()
                    if not k.startswith(("NELISP_", "MAKE", "GIT_")) and k != "EMACS"}
        self.env["GIT_CEILING_DIRECTORIES"] = os.path.dirname(self.tmp)

    def path(self, rel):
        path = os.path.join(self.tmp, rel)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        return path

    def write(self, rel, text):
        path = self.path(rel)
        with open(path, "w", encoding="utf-8") as f:
            f.write(text)
        os.chmod(path, 0o755)

    def run_script(self, *cmd):
        r = subprocess.run(["bash", *cmd], cwd=self.tmp, env=self.env,
                           capture_output=True, text=True, timeout=120)
        return r.returncode, r.stdout + r.stderr

    def builds(self):
        path = os.path.join(self.tmp, "builds.log")
        lines = []
        if os.path.exists(path):
            with open(path) as f:
                lines = f.read().split()
            os.remove(path)
        return lines

    def headings(self, phases):
        # The reader smoke itself needs a real binary; stub it for this check.
        self.write("tools/linux-standalone-reader-test.sh", '#!/bin/sh\necho STUB reader\n')
        rc, out = self.run_script("scripts/verify-cross-platform.sh", "--emacs",
                                  self.tmp + "/emacs", "--include-tarball",
                                  "--phases", phases)
        # The installer smoke needs a real tarball and runs last in `reader'.
        if "installer" not in out:
            self.assertEqual(rc, 0, out)
        return [l for l in out.splitlines()
                if l.startswith("--- ") and "Platform" not in l and "make compile" not in l]

    def test_phases_partition_the_run(self):
        whole = self.headings("all")
        parts = self.headings("reader") + self.headings("eval") + self.headings("cache")
        self.assertEqual(sorted(whole), sorted(parts))
        self.assertEqual(len(whole), len(set(whole)))
        self.assertEqual(len(whole), 9, whole)

    def test_unknown_phase_is_rejected(self):
        rc, out = self.run_script("scripts/verify-cross-platform.sh", "--phases", "evall")
        self.assertEqual(rc, 2, out)

    def eval_smoke(self):
        rc, out = self.run_script("tools/linux-standalone-eval-test.sh", "--emacs",
                                  self.tmp + "/emacs", "--reuse-stamped")
        self.assertEqual(rc, 0, out)
        self.assertIn("[linux-standalone-eval] PASS", out)
        return self.builds()

    def test_eval_smoke_reuses_and_rejects(self):
        rc, out = self.run_script("scripts/verify-cross-platform.sh", "--emacs",
                                  self.tmp + "/emacs", "--phases", "eval")
        self.assertEqual(rc, 0, out)
        self.assertIn("up to date", out)
        exe = "target/nelisp-standalone-eval"
        self.assertEqual(self.builds(), [exe])  # the parallel build only
        self.assertEqual(self.eval_smoke(), [])
        self.write(exe, "#!/bin/sh\n# foreign\nexit 3\n")
        self.assertEqual(self.eval_smoke(), [exe])
        self.write("lisp/x.el", ";; changed\n")
        self.assertEqual(self.eval_smoke(), [exe])
        os.remove(os.path.join(self.tmp, exe + ".build-stamp"))
        self.assertEqual(self.eval_smoke(), [exe])

    def reader_smoke(self):
        rc, out = self.run_script("tools/linux-standalone-reader-test.sh", "--emacs",
                                  self.tmp + "/emacs", "--reuse-stamped", "--build-only")
        self.assertEqual(rc, 0, out)
        return self.builds()

    def test_reader_smoke_reuses_and_rejects(self):
        exe = "target/nelisp"
        self.assertEqual(self.reader_smoke(), [exe])
        self.assertEqual(self.reader_smoke(), [])
        self.write(exe, "#!/bin/sh\n# foreign\nexit 3\n")
        self.assertEqual(self.reader_smoke(), [exe])


class PowerShellExitCode(unittest.TestCase):
    """Strict mode stops on an unset $LASTEXITCODE; a stale one lies."""

    def test_exit_code_is_reset_before_each_checked_command(self):
        path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..",
                            "scripts", "verify-cross-platform.ps1")
        with open(path, encoding="utf-8") as stream:
            lines = [line.strip() for line in stream]
        calls = [i for i, line in enumerate(lines) if line == "& $Command"]
        self.assertTrue(calls)
        for i in calls:
            self.assertEqual(lines[i - 1], "$global:LASTEXITCODE = 0")


if __name__ == "__main__":
    unittest.main()
