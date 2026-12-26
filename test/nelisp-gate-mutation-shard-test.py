"""Shard assignment of the gate-mutation sweep (tools/gate-mutation-shard.awk).

The union of the shards must be exactly the row table (no row dropped or run
twice), and with the committed weights the busiest of 12 shards must stay
within budget.  The harness wiring is checked through its list-only mode.
RelatedRows covers the pull-request selection (tools/gate-mutation-select.py)
in throwaway git repositories, with one negative control per rule.

Usage: python3 test/nelisp-gate-mutation-shard-test.py
"""
import collections
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
AWK = Path(os.environ.get("NELISP_SHARD_AWK_UNDER_TEST", ROOT / "tools/gate-mutation-shard.awk"))
TABLE = ROOT / "tools/gate-mutations.txt"
WEIGHTS = ROOT / "tools/gate-mutation-weights.txt"
# The 5400 s shard budget less the 1200 s estimate a last rebuild row needs to
# start, with 100 s to spare.  Raised from 1650 on 2026-12-25: the measured sum
# of all rows went from 19485 s to 44071 s, because an injected reader build
# now costs 400-800 s on a CI runner.  Lower it when that build gets faster.
MAX_SHARD_SECONDS_12 = 4100


def table_rows():
    return [l for l in TABLE.read_text().splitlines() if l.strip() and not l.startswith("#")]


def awk(rows, n, k=None, mode=None, weights=WEIGHTS):
    cmd = ["awk", "-F|", "-v", f"table={TABLE}", "-v", f"wfile={weights}", "-v", f"n={n}"]
    if k is not None:
        cmd += ["-v", f"k={k}"]
    if mode:
        cmd += ["-v", f"mode={mode}"]
    cmd += ["-f", str(AWK)]
    out = subprocess.run(cmd, input="\n".join(rows) + "\n", capture_output=True, text=True,
                         env=dict(os.environ, LC_ALL="C"), check=True, cwd=ROOT).stdout
    return out.splitlines()


def shards(rows, n):
    return [awk(rows, n, k) for k in range(n)]


def partition_problems(rows, parts):
    """Empty when PARTS is a partition of ROWS (as multisets)."""
    seen = collections.Counter(r for p in parts for r in p)
    want = collections.Counter(rows)
    problems = []
    if seen != want:
        problems.append(f"dropped={sum((want - seen).values())} duplicated={sum((seen - want).values())}")
    return problems


def weights_by_key():
    w = {}
    for l in WEIGHTS.read_text().splitlines():
        if l.strip() and not l.startswith("#"):
            k, s = l.split("\t")
            w[k] = int(s)
    return w


class ShardAssignment(unittest.TestCase):
    def setUp(self):
        self.rows = table_rows()

    def test_union_is_the_whole_table_and_shards_are_disjoint(self):
        for n in (1, 4, 6, 12):
            parts = shards(self.rows, n)
            self.assertEqual(partition_problems(self.rows, parts), [], f"n={n}")
            self.assertEqual(sum(len(p) for p in parts), len(self.rows), f"n={n}")

    def test_negative_control_a_dropped_row_is_detected(self):
        parts = shards(self.rows, 12)
        victim = max(range(12), key=lambda i: len(parts[i]))
        dropped = [list(p) for p in parts]
        dropped[victim].pop()
        self.assertNotEqual(partition_problems(self.rows, dropped), [])
        duplicated = [list(p) for p in parts]
        duplicated[0].append(parts[1][0])
        self.assertNotEqual(partition_problems(self.rows, duplicated), [])

    def test_committed_weights_balance_twelve_shards(self):
        keys = dict(zip(self.rows, awk(self.rows, 12, mode="keys")))
        w = weights_by_key()
        self.assertEqual(set(keys.values()) - set(w), set(), "rows without a committed weight")
        sums = [sum(w[keys[r]] for r in part) for part in shards(self.rows, 12)]
        self.assertLessEqual(max(sums), MAX_SHARD_SECONDS_12, sums)

    def test_assignment_is_deterministic_and_order_independent_of_the_environment(self):
        self.assertEqual(shards(self.rows, 12), shards(self.rows, 12))

    def test_unknown_rows_get_the_median_weight_and_are_still_assigned(self):
        extra = "newgate|lisp/new.el|s/a/b/|a row nobody has timed"
        rows = self.rows + [extra]
        parts = shards(rows, 12)
        self.assertEqual(partition_problems(rows, parts), [])

    def test_mode_loads_matches_the_partition(self):
        loads = [int(l.split("\t")[1]) for l in awk(self.rows, 12, mode="loads")]
        self.assertEqual(len(loads), 12)
        self.assertLessEqual(max(loads), MAX_SHARD_SECONDS_12)


class HarnessWiring(unittest.TestCase):
    def test_list_only_shards_cover_the_table_exactly_once(self):
        total = 0
        names = []
        for k in range(12):
            env = dict(os.environ, NELISP_GATE_MUTATION_SHARD=f"{k}/12",
                       NELISP_GATE_MUTATION_LIST_ONLY="1")
            env = {a: b for a, b in env.items() if a != "NELISP_GATE_MUTATION_BASE"}
            r = subprocess.run(["bash", str(ROOT / "tools/nelisp-gate-mutation.sh")], cwd=ROOT,
                               env=env, capture_output=True, text=True, timeout=120)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            m = re.search(r"(\d+) row\(s\) selected", r.stdout)
            total += int(m.group(1))
            names += [l.split()[0] for l in r.stdout.splitlines() if l.startswith("  ")]
        self.assertEqual(total, len(table_rows()))
        want = collections.Counter(r.split("|")[0] for r in table_rows())
        self.assertEqual(collections.Counter(names), want)


SELECT = ROOT / "tools/gate-mutation-select.py"
KERNELS = "scripts/nelisp-standalone-build.el"


class Fixture:
    """A git repository holding the selection tools, the real row table and a
    copy of the standalone build script, committed as the base."""

    def __init__(self, case, selector=None):
        tmp = tempfile.TemporaryDirectory(prefix="nelisp-select-")
        case.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        for path in ("tools/nelisp-gate-mutation.sh", "tools/gate-mutation-shard.awk",
                     "tools/gate-mutation-select.py", "tools/nelisp-standalone-reader-build.sh",
                     "tools/gate-mutations.txt", "tools/gate-mutation-weights.txt", KERNELS):
            (self.root / path).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(ROOT / path, self.root / path)
        if selector is not None:
            (self.root / "tools/gate-mutation-select.py").write_text(selector)
        self.write("Makefile", "all:\n\t@:\n")
        self.git("init", "-q")
        self.commit()

    def git(self, *args):
        subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid",
                        "-c", "commit.gpgsign=false", *args],
                       cwd=self.root, check=True, capture_output=True)

    def commit(self):
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "base")

    def read(self, path):
        return (self.root / path).read_text(encoding="latin-1")

    def write(self, path, text):
        (self.root / path).parent.mkdir(parents=True, exist_ok=True)
        (self.root / path).write_text(text, encoding="latin-1")

    def edit_defun(self, name, path=KERNELS):
        """Insert a harmless form on the line after NAME's defun line."""
        lines = self.read(path).split("\n")
        at = [i for i, l in enumerate(lines)
              if re.match(r"\s*['`(]*\(defun\s+%s(\s|$)" % re.escape(name), l)]
        assert len(at) >= 1, name
        lines.insert(at[0] + 1, "  (ignore 'selection-test)")
        self.write(path, "\n".join(lines))

    def env(self):
        return {k: v for k, v in os.environ.items() if not k.startswith("NELISP_GATE_MUTATION_")}

    def select(self, base="HEAD", rows=None):
        """(rows selected, completed process) of the selector itself."""
        out = self.root / ".selected"
        out.write_text("")
        rows = table_rows() if rows is None else rows
        p = subprocess.run(["python3", "-I", "tools/gate-mutation-select.py", "--base", base,
                            "--out", str(out)], cwd=self.root, env=self.env(),
                           input="\n".join(rows) + "\n", capture_output=True, encoding="utf-8",
                           timeout=120)
        return out.read_text(encoding="utf-8").split("\n")[:-1], p

    def harness(self, base="HEAD"):
        env = dict(self.env(), NELISP_GATE_MUTATION_LIST_ONLY="1", NELISP_GATE_MUTATION_BASE=base)
        return subprocess.run(["bash", "tools/nelisp-gate-mutation.sh"], cwd=self.root, env=env,
                              capture_output=True, text=True, timeout=120)


def gates(rows):
    return sorted(r.split("|")[0] for r in rows)


def weight_of_rows():
    """Row text to committed seconds."""
    rows = table_rows()
    w = weights_by_key()
    return {r: w.get(k) for r, k in zip(rows, awk(rows, 1, mode="keys"))}


class Rules:
    """Each rule as a check of one selector source (None = the committed one),
    so the negative controls can run the same check against a broken copy."""

    def run_selector(self, fx, base="HEAD", rows=None):
        selected, p = fx.select(base, rows)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        return selected, p.stdout

    def check_one_defun(self, selector):
        fx = Fixture(self, selector)
        fx.edit_defun("nl_socket_poll_impl_w")
        before = fx.read(KERNELS)
        selected, out = self.run_selector(fx)
        self.assertEqual(gates(selected), ["standalone-reader-nonblocking-socket-smoke"] * 2)
        self.assertEqual(fx.read(KERNELS), before, "selection must not touch the tree")
        self.assertRegex(out, r"selected 2 of %d rows, estimated \d+ s \(definition=2 "
                         r"file=0 table=0 fail-open=0 cheap=0\)" % len(table_rows()))

    def check_elsewhere(self, selector):
        fx = Fixture(self, selector)
        fx.write(KERNELS, fx.read(KERNELS).replace(
            "(defun nelisp-standalone--toolchain-elc-dir (root hash)\n",
            "(defun nelisp-standalone--toolchain-elc-dir (root hash)\n  (ignore root)\n", 1))
        self.assertNotEqual(fx.read(KERNELS), (ROOT / KERNELS).read_text(encoding="latin-1"))
        self.assertEqual(self.run_selector(fx)[0], [])

    def check_old_side(self, selector):
        # A hunk that only removes lines has no new side: only the old one
        # says which definition lost them.
        fx = Fixture(self, selector)
        fx.write("lisp/x.el", "(defun keep ()\n  (check)\n  1)\n\n(defun other () 2)\n")
        fx.commit()
        fx.write("lisp/x.el", "(defun keep ()\n  1)\n\n(defun other () 2)\n")
        keep = "g|lisp/x.el|s/  1)/  9)/|keep"
        other = "g|lisp/x.el|s/() 2)/() 3)/|other"
        self.assertEqual(self.run_selector(fx, rows=[keep, other])[0], [keep])
        # A deleted definition counts: the next definition is left alone and
        # a row that injected into the deleted one now fails open.
        fx.write("lisp/x.el", "(defun other () 2)\n")
        gone = "g|lisp/x.el|s/  (check)/  nil/|keep"
        selected, out = self.run_selector(fx, rows=[gone, other])
        self.assertEqual(selected, [gone])
        self.assertIn("changes nothing", out)

    def check_fail_open(self, selector):
        fx = Fixture(self, selector)
        fx.edit_defun("nl_socket_poll_impl_w")
        nothing = "g|%s|s/no-such-text-anywhere/x/|matches nothing" % KERNELS
        broken = "g|%s|s/(/|not a sed expression" % KERNELS
        headless = "g|%s|1s/^/;; /|first line, above every definition" % KERNELS
        selected, out = self.run_selector(fx, rows=[nothing, broken, headless])
        self.assertEqual(selected, [nothing, broken, headless])
        for why in ("changes nothing", "cannot be applied", "no enclosing definition"):
            self.assertIn(why, out)

    def check_outside_definitions(self, selector):
        fx = Fixture(self, selector)
        fx.write("lisp/x.el", ";; header\n(defun a () 1)\n")
        fx.commit()
        row = "g|lisp/x.el|s/() 1)/() 2)/|a"
        fx.write("lisp/x.el", ";; reworded header\n(defun a () 1)\n")
        self.assertEqual(self.run_selector(fx, rows=[row])[0], [])
        fx.write("lisp/x.el", ";; header\n(require 'cl-lib)\n(defun a () 1)\n")
        selected, out = self.run_selector(fx, rows=[row])
        self.assertEqual(selected, [row])
        self.assertIn("no enclosing definition", out)

    def check_table(self, selector):
        fx = Fixture(self, selector)
        rows = table_rows()
        added = "new-gate|lisp/nothing.el|s/a/b/|added row"
        edited = rows[0] + " (edited)"
        text = fx.read("tools/gate-mutations.txt").replace(rows[0] + "\n", edited + "\n", 1)
        fx.write("tools/gate-mutations.txt", text + added + "\n")
        now = [edited] + rows[1:] + [added]
        selected, out = self.run_selector(fx, rows=now)
        self.assertEqual(selected, [edited, added])
        self.assertIn("table=2", out)

    def check_cheap(self, selector):
        fx = Fixture(self, selector)
        unweighted = "nobody-timed|lisp/nothing.el|s/a/b/|no weight"
        fx.write("tools/gate-mutations.txt",
                 fx.read("tools/gate-mutations.txt") + unweighted + "\n")
        fx.commit()
        fx.write("Makefile", "all:\n\t@echo changed\n")
        weight = weight_of_rows()
        rows = table_rows() + [unweighted]
        selected, out = self.run_selector(fx, rows=rows)
        want = [r for r in rows if r.split("|")[1] == "Makefile"
                or (weight.get(r) is not None and weight[r] <= 60)]
        self.assertEqual(selected, want)
        self.assertLess(len(want), len(rows))
        self.assertIn("cheap=", out)

    def check_unreadable_base(self, selector):
        fx = Fixture(self, selector)
        selected, p = fx.select("no-such-ref")
        self.assertNotEqual(p.returncode, 0, p.stdout)
        r = fx.harness("no-such-ref")
        self.assertNotEqual(r.returncode, 0, r.stdout)
        self.assertIn("gate-mutation: FAIL", r.stdout)
        self.assertNotIn("GATE-SKIP", r.stdout)


class RelatedRows(Rules, unittest.TestCase):
    def test_edit_in_one_kernel_selects_its_rows_only(self):
        self.check_one_defun(None)

    def test_edit_elsewhere_in_the_file_selects_none(self):
        self.check_elsewhere(None)

    def test_renamed_and_deleted_definitions_count(self):
        self.check_old_side(None)

    def test_undeterminable_rows_are_selected(self):
        self.check_fail_open(None)

    def test_top_level_code_fails_open_but_header_comments_do_not(self):
        self.check_outside_definitions(None)

    def test_added_and_edited_table_rows_are_selected(self):
        self.check_table(None)

    def test_makefile_edit_adds_only_cheap_rows(self):
        self.check_cheap(None)

    def test_unreadable_base_fails(self):
        self.check_unreadable_base(None)

    def test_harness_lists_the_selection_and_skips_an_empty_one(self):
        fx = Fixture(self)
        r = fx.harness()
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("selected 0 of %d rows" % len(table_rows()), r.stdout)
        self.assertIn("GATE-SKIP changed-only", r.stdout)
        fx.edit_defun("nl_socket_poll_impl_w")
        r = fx.harness()
        self.assertIn("2 row(s) selected (list-only", r.stdout)


class RelatedRowsNegativeControls(Rules, unittest.TestCase):
    """Break one rule in a copy of the selector: its check must go red."""

    def assert_red(self, check, old, new):
        source = SELECT.read_text()
        self.assertEqual(source.count(old), 1, old)
        with self.assertRaises(AssertionError):
            check(source.replace(old, new))

    def test_without_the_definition_rule(self):
        self.assert_red(self.check_elsewhere, "if mine is not None and mine & names:", "if True:")
        self.assert_red(self.check_one_defun, "if mine is not None and mine & names:", "if False:")

    def test_without_the_old_side(self):
        self.assert_red(self.check_old_side, "((sides[0], m[1], m[2]), (sides[1], m[3], m[4]))",
                        "((sides[1], m[3], m[4]),)")

    def test_without_fail_open(self):
        self.assert_red(self.check_fail_open, "elif mine is None or outside:", "elif False:")
        self.assert_red(self.check_outside_definitions, "elif mine is None or outside:",
                        "elif mine is None:")

    def test_without_the_table_rule(self):
        self.assert_red(self.check_table, "row not in old_rows:", "False:")

    def test_without_the_cheap_limit(self):
        self.assert_red(self.check_cheap, "per_row[row] <= CHEAP_ROW_MAX_SECONDS):",
                        "per_row[row] <= 10 ** 9):")
        self.assert_red(self.check_cheap, 'reason = "cheap"', "reason = None")

    def test_without_the_base_check(self):
        self.assert_red(self.check_unreadable_base, "if p.returncode != 0:\n        fail(",
                        "if False:\n        fail(")


if __name__ == "__main__":
    unittest.main()
