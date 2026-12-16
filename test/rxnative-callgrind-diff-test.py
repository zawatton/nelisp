#!/usr/bin/env python3
"""Exercise artifact-specific native IDs through the production profile parser."""
import importlib.util
from pathlib import Path
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
SPEC = importlib.util.spec_from_file_location("callgrind_diff", ROOT / "tools/ai/rxnative/callgrind-diff.py")
MOD = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(MOD)


class NativeRowsTest(unittest.TestCase):
    def setUp(self):
        scratch = ROOT / ".lane-tmp"
        scratch.mkdir(exist_ok=True)
        self.temp = tempfile.TemporaryDirectory(prefix="cg-diff-test-", dir=scratch)
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)

    def metadata(self, name, text):
        path = self.root / name
        path.write_text(text)
        return path

    def profile(self, ident, rows=None):
        path = self.metadata(f"profile-{ident}",
                             f"events: Ir\nfn=(1) nc_{ident}\n1 40\ntotals: 40\n")
        return MOD.profile(path, Path(__file__), ([], []), rows)[0]

    def test_renumbering_compares_the_same_function(self):
        pin = MOD.row_names([self.metadata("pin.el", "    (sample 10 0 nil)\n")])
        cand = MOD.row_names([self.metadata("cand.el", "    (sample 20 0 nil)\n")])
        # Negative control: numeric IDs alone report two different functions.
        self.assertNotEqual(self.profile(10), self.profile(20))
        self.assertEqual(self.profile(10, pin), self.profile(20, cand))
        self.assertEqual(self.profile(10, pin), {"nc:sample": 40})
        self.assertEqual(MOD.native_label("nc_d_10", pin), "nc_d:sample")
        self.assertEqual(MOD.native_label("nc_12045", pin), "nc_12045")

    def test_reused_id_does_not_hide_different_functions(self):
        self.assertNotEqual(self.profile(10, {10: "first"}),
                            self.profile(10, {10: "second"}))

    def test_bad_metadata_is_rejected(self):
        for name, text in [("empty.el", ""),
                           ("duplicate.el", "    (first 10 0 nil)\n    (second 10 0 nil)\n")]:
            with self.subTest(name=name), self.assertRaises(ValueError):
                MOD.row_names([self.metadata(name, text)])


if __name__ == "__main__":
    unittest.main()
