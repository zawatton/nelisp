#!/usr/bin/env python3
"""Exercise the pinned-control CLI, including counter and identity failures."""

import hashlib
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
TOOL = ROOT / "tools/ai/selfgate/check-ir-control.py"
BASE = "a" * 40


class ControlTest(unittest.TestCase):
    def setUp(self):
        scratch = ROOT / ".lane-tmp"
        scratch.mkdir(exist_ok=True)
        self.temp = tempfile.TemporaryDirectory(prefix="control-test.", dir=scratch)
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name) / "pin"
        self.root.mkdir()
        self.shared = None
        self.baseline = self.root / "baseline.tsv"
        self.control = self.root / "control.tsv"
        self.manifest = self.root / "manifest.json"
        self.out = self.root / "normalized.tsv"
        self.baseline.write_text("alpha\t10\t100\ngelc\t2\t200\twindow\n")
        self.valid = "1\talpha\t10\t100\t101\t0\t1000\t2010\n1\tgelc\t2\t200\t201\t1\t0\t402\n"
        self.control.write_text(self.valid)
        artifacts = {}
        for name in ("target/nelisp", "build/nemacs-runtime.dump",
                     "build/nemacs-bootstrap.el.bytecode/provider.elc",
                     "gui/packages/nelisp-gui-xcb/src/nelisp-gui-pango.elc"):
            file = self.root / name
            file.parent.mkdir(parents=True, exist_ok=True)
            file.write_bytes(name.encode())
            artifacts[name] = hashlib.sha256(file.read_bytes()).hexdigest()
        self.manifest.write_text(json.dumps(dict(base=BASE, pin_artifacts=artifacts)))

    def run_tool(self):
        return subprocess.run(
            [sys.executable, str(TOOL), "--baseline", str(self.baseline),
             "--control", str(self.control), "--base", BASE,
             "--manifest", str(self.manifest), "--pin-root", str(self.root),
             "--out", str(self.out)] + (["--shared-root", str(self.shared)] if self.shared else []), capture_output=True, text=True)

    def rejected(self, data):
        self.control.write_text(data)
        result = self.run_tool()
        self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
        self.assertIn("ir control: FAIL", result.stderr)
        self.assertFalse(self.out.exists())

    def test_complete_control_preserves_iterations_and_window_policy(self):
        result = self.run_tool()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.out.read_text(), "alpha\t10\t101\ngelc\t2\t201\twindow\n")
        self.assertEqual(json.loads(result.stdout)["checked"], 2)

    def test_missing_row(self):
        self.rejected(self.valid.splitlines(keepends=True)[0])

    def test_changed_order(self):
        self.rejected("".join(reversed(self.valid.splitlines(keepends=True))))

    def test_changed_iterations(self):
        self.rejected(self.valid.replace("alpha\t10", "alpha\t11"))

    def test_changed_recorded_baseline(self):
        self.rejected(self.valid.replace("alpha\t10\t100", "alpha\t10\t99"))

    def test_nonpositive_counter(self):
        self.rejected(self.valid.replace("100\t101\t0", "100\t0\t0"))

    def test_counter_does_not_match_window(self):
        self.rejected(self.valid.replace("100\t101\t0", "100\t102\t0"))

    def test_changed_pin(self):
        (self.root / "target/nelisp").write_text("changed")
        self.rejected(self.valid)

    def test_missing_sidecar_identity(self):
        manifest = json.loads(self.manifest.read_text())
        del manifest["pin_artifacts"]["build/nemacs-bootstrap.el.bytecode/provider.elc"]
        self.manifest.write_text(json.dumps(manifest))
        self.rejected(self.valid)

    def test_malformed_manifest(self):
        self.manifest.write_text("[]")
        self.rejected(self.valid)

    def test_changed_base_identity(self):
        manifest = json.loads(self.manifest.read_text())
        manifest["base"] = "b" * 40
        self.manifest.write_text(json.dumps(manifest))
        self.rejected(self.valid)

    def prepare_shared(self):
        self.shared = Path(self.temp.name) / "shared"
        provider = self.shared / "vendor/emacs-lisp/provider.elc"
        provider.parent.mkdir(parents=True)
        provider.write_bytes(b"shared provider")
        manifest = json.loads(self.manifest.read_text())
        manifest["shared_artifacts"] = {
            "vendor/emacs-lisp/provider.elc": hashlib.sha256(provider.read_bytes()).hexdigest()}
        self.manifest.write_text(json.dumps(manifest))
        return provider

    def test_shared_control(self):
        self.prepare_shared()
        result = self.run_tool()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(json.loads(result.stdout)["shared_files"], 1)

    def test_changed_shared_provider(self):
        self.prepare_shared().write_bytes(b"changed")
        self.rejected(self.valid)

    def test_unrecorded_shared_provider(self):
        provider = self.prepare_shared()
        provider.with_name("another.elc").write_bytes(b"unrecorded")
        self.rejected(self.valid)

    def test_legacy_manifest_does_not_certify_shared_inputs(self):
        self.prepare_shared()
        manifest = json.loads(self.manifest.read_text())
        del manifest["shared_artifacts"]
        self.manifest.write_text(json.dumps(manifest))
        self.rejected(self.valid)

    def test_missing_ddskk_is_rejected_before_measurement(self):
        self.prepare_shared()
        self.baseline.write_text(self.baseline.read_text() + "skn\t1\t100\twindow\n")
        self.rejected(self.valid + "1\tskn\t1\t100\t101\t1\t0\t101\n")


if __name__ == "__main__":
    unittest.main()
