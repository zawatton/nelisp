#!/usr/bin/env python3
"""Positive and corrupted-input controls for the GC phase summary tool."""
import importlib.util
import os
from pathlib import Path
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
SPEC = importlib.util.spec_from_file_location("gcstage", ROOT / "tools/ai/gcstage-phase-summary.py")
MOD = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(MOD)


class SummaryTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(dir=os.environ.get("TMPDIR", ROOT / ".lane-tmp"))
        self.addCleanup(self.tmp.cleanup)
        self.directory = Path(self.tmp.name)
        for kind, label in (("fresh", 1), ("gcl", 2)):
            for rt in ("nl", "gnu"):
                names = ("nl_gc_index_prepare nl_gc_index_fill_boot nl_gc_weak_finish "
                         "nl_gc_sweep_merge_chunks nl_sweep_conses nl_sweep_strings nl_boot_build"
                         if rt == "nl" else "visit_static_gc_roots mark_and_sweep_weak_table_contents "
                         "sweep_vectors sweep_conses sweep_strings").split()
                for i in range(1, 4):
                    key = self.directory / f"{kind}-{rt}-{i}"
                    key.with_suffix(".log").write_text(f"EXPLICIT {label} 10 1 10\nCENSUS-COMPLETE\n")
                    key.with_suffix(".probe").write_text(f"GC {label} {label} 10 1\n" + "".join(
                        f"PHASE {label} {label} {n} 1 1\n" for n in names))

    def test_twelve_samples_and_exact_medians(self):
        out = MOD.summarize(self.directory, ["nl", "gnu"])
        self.assertEqual(sum(len(x["samples"]) for x in out.values()), 12)
        self.assertEqual(out["gcl-nl"]["median"]["mark"], 3)
        self.assertEqual(out["fresh-gnu"]["median"]["other"], 5)

    def test_corrupted_inputs_are_red(self):
        log = self.directory / "fresh-nl-1.log"
        probe = self.directory / "fresh-nl-1.probe"
        old_log, old_probe = log.read_text(), probe.read_text()
        for bad_log, bad_probe in (
            ("", old_probe), (old_log * 2, old_probe),
            (old_log.replace("10 1 10", "10 2 10"), old_probe),
            (old_log, old_probe.replace(" 10 1\n", " nan 1\n")),
            (old_log, old_probe.replace(" 1 1\n", " 1 nan\n")),
            (old_log, old_probe.replace(" 1 1\n", " 1 -1\n")),
            (old_log, "\n".join(old_probe.splitlines()[:-1]) + "\n"),
            (old_log, old_probe + old_probe.splitlines()[1] + "\n"),
            (old_log, old_probe + "GC 1 1 10 1\n"),
            (old_log, old_probe.replace("GC 1 1 10", "GC 1 1 0")),
        ):
            with self.subTest(bad_log=bad_log, bad_probe=bad_probe):
                log.write_text(bad_log)
                probe.write_text(bad_probe)
                with self.assertRaises((ValueError, KeyError)):
                    MOD.summarize(self.directory, ["nl", "gnu"])
        log.write_text(old_log)
        probe.write_text(old_probe)
        self.assertEqual(len(MOD.summarize(self.directory, ["nl", "gnu"])), 4)

    def test_nested_weak_probes_stay_in_weak(self):
        probe = self.directory / "fresh-nl-1.probe"
        probe.write_text(probe.read_text().replace(
            "nl_gc_weak_finish 1 1", "nl_gc_weak_finish 1 0.5") +
            "PHASE 1 1 nl_gc_weak_pending_scan 1 0.5\n")
        row = MOD.sample(self.directory, "fresh", "nl", 1)
        self.assertEqual(row["weak"], 1)
        self.assertEqual(row["other"], 1)
        self.assertEqual(row["mark"], 3)

    def test_missing_trial_is_red(self):
        (self.directory / "gcl-gnu-3.probe").unlink()
        with self.assertRaises(FileNotFoundError):
            MOD.summarize(self.directory, ["nl", "gnu"])


if __name__ == "__main__":
    unittest.main()
