#!/usr/bin/env python3
"""Verify reader observation distinguishes embedded bytes from identity hashes."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[1]


class ReaderInputsTest(unittest.TestCase):
    def test_observes_sources_and_loaded_bytecode_but_not_identity_only_reads(self):
        emacs = os.environ.get('NELISP_BUILD_EMACS') or shutil.which('emacs')
        self.assertTrue(emacs, 'GNU Emacs is required')
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root/'identity-only.el').write_text('identity\n')
            (root/'cache-key-only.el').write_text('cache key\n')
            (root/'embedded.el').write_text('embedded\n')
            (root/'loaded.el').write_text("(provide 'lane-input-fixture)\n")
            tracer = REPO/'tools/ai/lane-reader-inputs.el'
            form = '''(progn
              (byte-compile-file "loaded.el")
              (defun nelisp-standalone--native-cache-source-identity ()
                (with-temp-buffer (insert-file-contents-literally "identity-only.el")))
              (nelisp-standalone--native-cache-source-identity)
              (defun nelisp-standalone--bake-input-digest ()
                (with-temp-buffer (insert-file-contents-literally "cache-key-only.el")))
              (nelisp-standalone--bake-input-digest)
              (with-temp-buffer (insert-file-contents "embedded.el"))
              (load (expand-file-name "loaded.elc") nil t t))'''
            r = subprocess.run([emacs, '--batch', '-Q', '-l', str(tracer), '--eval', form],
                cwd=root, env=dict(os.environ, NELISP_LANE_READER_INPUTS=str(root/'inputs.json')),
                capture_output=True, text=True, timeout=30)
            self.assertEqual(r.returncode, 0, r.stderr)
            inputs = json.loads((root/'inputs.json').read_text())
            self.assertIn('embedded.el', inputs)
            self.assertIn('loaded.el', inputs)
            self.assertIn('loaded.elc', inputs)
            self.assertNotIn('identity-only.el', inputs)
            self.assertNotIn('cache-key-only.el', inputs)


if __name__ == '__main__':
    unittest.main()
