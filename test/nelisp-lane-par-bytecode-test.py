#!/usr/bin/env python3
"""The explicit bytecode fixture must not alter runtime library selection."""
import importlib.util
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

REPO = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location(
    'lane_par_bytecode', REPO / 'tools/ai/selfgate/lane_par_bytecode.py')
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)


class PrivateBytecodeTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.vendor = self.root / 'vendor/emacs-lisp'
        (self.vendor / 'org').mkdir(parents=True)
        (self.vendor / 'emacs-lisp').mkdir()
        (self.vendor / 'org/org-macs.el').write_text(';; canonical source\n')
        (self.vendor / 'org/org-compat.el').write_text(';; other library\n')
        self.destination = self.root / 'evidence/gnu-lisp'

    def compile(self, command, **kwargs):
        source = Path(command[-1])
        self.assertEqual(source.read_text(), ';; canonical source\n')
        self.assertFalse(source.is_symlink())
        source.with_suffix('.elc').write_bytes(b'fresh compiled fixture')
        return subprocess.CompletedProcess(command, 0, 'compiled\n')

    def test_compilation_leaves_runtime_companion_absent(self):
        with patch.object(module.subprocess, 'run', side_effect=self.compile):
            result = module.stage_org_macs(self.root, self.destination, 'gnu-emacs')
        self.assertEqual(result, self.destination)
        self.assertFalse((self.vendor / 'org/org-macs.elc').exists())
        self.assertEqual((self.vendor / 'org/org-macs.el').read_text(), ';; canonical source\n')
        self.assertEqual((result / 'org/org-macs.elc').read_bytes(), b'fresh compiled fixture')
        self.assertTrue((result / 'org/org-compat.el').is_symlink())

    def test_optional_vendor_bytecode_is_preserved_but_not_reused(self):
        original = self.vendor / 'org/org-macs.elc'
        original.write_bytes(b'optional user artifact')
        with patch.object(module.subprocess, 'run', side_effect=self.compile):
            module.stage_org_macs(self.root, self.destination, 'gnu-emacs')
        self.assertEqual(original.read_bytes(), b'optional user artifact')
        self.assertEqual((self.destination / 'org/org-macs.elc').read_bytes(), b'fresh compiled fixture')

    def test_compiler_failure_cannot_be_reported_as_a_staged_fixture(self):
        with patch.object(module.subprocess, 'run', return_value=subprocess.CompletedProcess([], 1, 'failed\n')):
            with self.assertRaisesRegex(RuntimeError, 'compilation failed'):
                module.stage_org_macs(self.root, self.destination, 'gnu-emacs')
        self.assertFalse((self.vendor / 'org/org-macs.elc').exists())
        self.assertEqual((self.destination.parent / 'org-macs-bytecompile.log').read_text(), 'failed\n')

    def test_tramp_fixture_keeps_the_runtime_library_directory_unchanged(self):
        net = self.vendor / 'net'
        net.mkdir()
        (net / 'tramp.el').write_text(';; canonical source\n')
        (net / 'tramp.elc').write_bytes(b'optional runtime artifact')
        with patch.object(module.subprocess, 'run', side_effect=self.compile):
            result = module.stage_tramp(self.root, self.destination, 'gnu-emacs')
        self.assertEqual((result / 'tramp.elc').read_bytes(), b'fresh compiled fixture')
        self.assertEqual((net / 'tramp.elc').read_bytes(), b'optional runtime artifact')


if __name__ == '__main__':
    unittest.main()
