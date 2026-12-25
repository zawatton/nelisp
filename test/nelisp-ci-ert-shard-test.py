#!/usr/bin/env python3
"""The sharded ERT suite runs every test file exactly once, or CI turns red.

Runs tools/run-tests-parallel.sh in list mode (no Emacs is started), checks
the shard wiring of .github/workflows/ci.yml, and executes the two `verify'
steps that merge the Windows shard reports on made-up artifacts.

Run:  python3 -I test/nelisp-ci-ert-shard-test.py
NELISP_CI_WORKFLOW points the test at a damaged copy (negative control).
"""
import copy
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest

try:
    import yaml
except ImportError:
    import site
    sys.path.append(site.getusersitepackages())
    try:
        import yaml
    except ImportError as exc:
        sys.exit("nelisp-ci-ert-shard-test: pyyaml is required (%s)" % exc)

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
WORKFLOW = os.environ.get("NELISP_CI_WORKFLOW") or os.path.join(ROOT, ".github", "workflows", "ci.yml")
RUNNER = os.path.join(ROOT, "tools", "run-tests-parallel.sh")
MERGE_STEPS = ("Set aside the Windows ERT shard reports", "Merge the Windows ERT shards")


def load():
    with open(WORKFLOW) as f:
        return yaml.safe_load(f)


def runner(shard=None, args=(), env_extra=None):
    env = {k: v for k, v in os.environ.items()
           if k not in ("NELISP_TEST_SHARD", "TEST_FILES_FROM")}
    env["NELISP_TEST_LIST_ONLY"] = "1"
    if shard is not None:
        env["NELISP_TEST_SHARD"] = shard
    env.update(env_extra or {})
    return subprocess.run(["bash", RUNNER, *args], cwd=ROOT, env=env,
                          capture_output=True, text=True)


def listed(shard=None, args=()):
    p = runner(shard, args)
    if p.returncode:
        raise AssertionError("runner exit %d: %s" % (p.returncode, p.stderr))
    return p.stdout.split()


def partition_problems(full, shards):
    bad = []
    seen = [f for s in shards for f in s]
    if any(not s for s in shards):
        bad.append("empty shard")
    dup = sorted({f for f in seen if seen.count(f) > 1})
    if dup:
        bad.append("in two shards: %s" % dup[:5])
    if set(full) - set(seen):
        bad.append("in no shard: %s" % sorted(set(full) - set(seen))[:5])
    if set(seen) - set(full):
        bad.append("not in the full list: %s" % sorted(set(seen) - set(full))[:5])
    return bad


def shard_count(doc):
    return len(doc["jobs"]["ert"]["strategy"]["matrix"]["shard"])


def wiring_problems(doc):
    bad = []
    job = doc["jobs"]["ert"]
    matrix = job["strategy"]["matrix"]
    n = len(matrix["shard"])
    if matrix["shard"] != list(range(1, n + 1)):
        bad.append("matrix.shard is not 1..%d" % n)
    want = [{"os": o, "shard": k} for o in ("ubuntu-latest", "macos-latest")
            for k in matrix["shard"][1:]]
    got = matrix.get("exclude", [])
    if sorted(map(repr, got)) != sorted(map(repr, want)):
        bad.append("exclude does not leave exactly shard 1 outside Windows: %r" % got)
    expr = str(job.get("env", {}).get("NELISP_TEST_SHARD", ""))
    if expr != "${{ matrix.os == 'windows-latest' && format('{0}/%d', matrix.shard) || '' }}" % n:
        bad.append("NELISP_TEST_SHARD does not match the matrix: %r" % expr)
    verify = "\n".join(s.get("run", "") for s in doc["jobs"]["verify"]["steps"])
    if "nelisp-merge-gate-reports.sh ert-full %d " % n not in verify:
        bad.append("verify does not expect %d ert-full shard reports" % n)
    upload = [s for s in job["steps"] if str(s.get("uses", "")).startswith("actions/upload-artifact@")]
    if len(upload) != 1 or "format('-shard-{0}', matrix.shard)" not in upload[0]["with"]["name"]:
        bad.append("Windows shard artifacts do not carry the shard number")
    # Every Windows cell builds the reader exactly once, so no shard skips
    # reader tests that an unsharded job would run.
    builds = [s["if"] for s in job["steps"]
              if re.search(r"make standalone-reader(-checked)? NELISP_STANDALONE_TARGET=windows", s.get("run", ""))]
    for variant in matrix["variant"]:
        for shard in matrix["shard"]:
            count = 0
            for cond in builds:
                e = cond.strip()[3:-2]
                e = e.split("steps.setup-done.outcome == 'success' && ", 1)[1]
                e = e.replace("matrix.variant", repr(variant)).replace("matrix.shard", str(shard))
                e = e.replace("runner.os", "'Windows'").replace("&&", "and").replace("||", "or")
                count += bool(eval(e, {"__builtins__": {}}))
            if count != 1:
                bad.append("Windows %s shard %d builds the reader %d times" % (variant, shard, count))
    return bad


def report(status, ran):
    return {"name": "ert-full", "status": status, "ran": ran, "passed": ran, "failed": 0,
            "skipped": 0, "duration_ms": 1, "finished": "2026-01-01T00:00:00Z"}


def run_verify_merge(doc, shards, other="pass"):
    """Run the merge steps on fake artifacts; SHARDS maps shard -> status."""
    steps = {s.get("name"): s for s in doc["jobs"]["verify"]["steps"]}
    with tempfile.TemporaryDirectory() as d:
        os.makedirs(os.path.join(d, "tools"))
        os.makedirs(os.path.join(d, "target", "gates"))
        shutil.copy(os.path.join(ROOT, "tools", "nelisp-merge-gate-reports.sh"),
                    os.path.join(d, "tools"))
        for k, status in shards.items():
            a = os.path.join(d, "collected", "gate-reports-ert-windows-latest-31.1-plain-shard-%d" % k)
            os.makedirs(a)
            with open(os.path.join(a, "ert-full.json"), "w") as f:
                json.dump(report(status, 10), f)
        if other:
            with open(os.path.join(d, "target", "gates", "ert-full.json"), "w") as f:
                json.dump(report(other, 99), f)
        code = 0
        for name in MERGE_STEPS:
            code = subprocess.run(["bash", "-e", "-o", "pipefail", "-c", steps[name]["run"]],
                                  cwd=d, capture_output=True, text=True).returncode
            if code:
                break
        final = None
        path = os.path.join(d, "target", "gates", "ert-full.json")
        if os.path.exists(path):
            with open(path) as f:
                final = json.load(f)
        return code, final


class Partition(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.n = shard_count(load())
        cls.full = listed()
        cls.shards = [listed("%d/%d" % (k, cls.n)) for k in range(1, cls.n + 1)]

    def test_full_list_is_the_gate_glob(self):
        out = subprocess.run(
            ["bash", "-c", "ls test/nelisp*-test.el packages/*/test/nelisp*-test.el "
             "packages/*/test/nl-*-test.el | grep -v 'nelisp-worker-soak-test\\.el$'"],
            cwd=ROOT, capture_output=True, text=True).stdout.split()
        self.assertEqual(sorted(self.full), sorted(out))

    def test_shards_partition_the_full_list(self):
        self.assertEqual(partition_problems(self.full, self.shards), [])

    def test_order_of_the_input_does_not_matter(self):
        self.assertEqual(listed("1/2", ["b", "c", "a"]), ["a", "c"])
        self.assertEqual(listed("2/2", ["c", "a", "b"]), ["b"])

    def test_dropped_and_repeated_files_are_reported(self):
        dropped = [self.shards[0][1:]] + self.shards[1:]
        self.assertTrue(any("no shard" in b for b in partition_problems(self.full, dropped)))
        twice = [self.shards[0] + self.shards[1][:1]] + self.shards[1:]
        self.assertTrue(any("two shards" in b for b in partition_problems(self.full, twice)))

    def test_empty_or_invalid_shard_fails(self):
        self.assertNotEqual(runner("2/2", ["only-one"]).returncode, 0)
        for spec in ("0/2", "3/2", "1", "a/b", "1/0"):
            self.assertNotEqual(runner(spec).returncode, 0, spec)


class Wiring(unittest.TestCase):
    def setUp(self):
        self.doc = load()

    def test_matrix_env_verify_and_builds_agree(self):
        self.assertEqual(wiring_problems(self.doc), [])

    def test_damaged_wiring_is_reported(self):
        d = copy.deepcopy(self.doc)
        d["jobs"]["ert"]["strategy"]["matrix"]["shard"] = [1, 2, 3]
        self.assertTrue(wiring_problems(d))
        d = copy.deepcopy(self.doc)
        for s in d["jobs"]["ert"]["steps"]:
            if "if" in s:
                s["if"] = s["if"].replace(" || matrix.shard != 1", "")
        self.assertTrue(any("builds the reader 0 times" in b for b in wiring_problems(d)))

    def test_all_shards_pass(self):
        code, final = run_verify_merge(self.doc, {1: "pass", 2: "pass"})
        self.assertEqual((code, final["status"]), (0, "pass"))

    def test_only_windows_provides_the_report(self):
        code, final = run_verify_merge(self.doc, {1: "pass", 2: "pass"}, other=None)
        self.assertEqual((code, final["status"], final["ran"]), (0, "pass", 20))

    def test_missing_shard_report_fails(self):
        for shards in ({1: "pass"}, {2: "pass"}, {}):
            self.assertNotEqual(run_verify_merge(self.doc, shards)[0], 0, shards)

    def test_failed_shard_replaces_a_passing_report(self):
        code, final = run_verify_merge(self.doc, {1: "pass", 2: "fail"})
        self.assertEqual((code, final["status"]), (0, "fail"))


class Bash32(unittest.TestCase):
    def test_no_escaped_quote_inside_a_quoted_substitution(self):
        """macOS bash 3.2 drops the braces of "$(awk "BEGIN{ \\"..\\" }")"."""
        with open(os.path.join(ROOT, "tools", "run-tests-parallel.sh")) as stream:
            bad = [line for line in stream if re.search(r'"\$\([^)]*\\"', line)]
        self.assertEqual(bad, [])


if __name__ == "__main__":
    unittest.main()
