#!/usr/bin/env python3
"""Tests for the gate-mutation trigger policy in .github/workflows/ci.yml.

The policy step's real `run:' script is extracted from the workflow and
executed under bash with a fake GITHUB_OUTPUT and a controlled env, so the
tests exercise the shipped script rather than a Python re-implementation.

Run:  python3 -I test/nelisp-ci-mutation-trigger-test.py [CLASS...]
"""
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
    # `python3 -I' drops the per-user site directory, where pyyaml often
    # lives.  Look there once for yaml only, then fail loudly if absent.
    import site
    sys.path.append(site.getusersitepackages())
    try:
        import yaml
    except ImportError as exc:
        sys.exit("nelisp-ci-mutation-trigger-test: pyyaml is required (%s)" % exc)

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
WORKFLOW = os.path.join(ROOT, ".github", "workflows", "ci.yml")

# Steps of the mutation job that existed before the policy was added, in order.
ORIGINAL_STEPS = [
    "actions/checkout@v4",
    "Set up GNU bytecode compiler (Linux / macOS)",
    "Record GNU bytecode compiler executable",
    "Set up Emacs",
    "Install rooted-protocol decoder dependencies (Linux)",
    "gate-mutation, shard ${{ matrix.shard }} of ${{ needs.mutation-plan.outputs.count }}",
    "Upload gate report",
]
COSTLY = ORIGINAL_STEPS[1:6]


def load():
    with open(WORKFLOW) as f:
        return yaml.safe_load(f)


def steps_of(doc):
    return doc["jobs"]["mutation"]["steps"]


def label(step):
    return step.get("name") or step.get("uses")


def policy_step(doc):
    found = [s for s in steps_of(doc) if s.get("id") == "policy"]
    assert len(found) == 1, "expected exactly one policy step"
    return found[0]


def run_policy(script, event, ref, base_ref="", labels=(), dispatch_input=""):
    """Execute SCRIPT; return (run, reason, completed process).  The process
    carries the `scope' output as .scope."""
    with tempfile.TemporaryDirectory() as tmp:
        out = os.path.join(tmp, "output")
        open(out, "w").close()
        env = {
            "PATH": os.environ["PATH"],
            "GITHUB_OUTPUT": out,
            "POLICY_EVENT": event,
            "POLICY_REF": ref,
            "POLICY_BASE_REF": base_ref,
            "POLICY_LABELS_JSON": json.dumps(list(labels)) if event == "pull_request" else "",
            "POLICY_DISPATCH_INPUT": dispatch_input,
        }
        p = subprocess.run(["bash", "-c", script], env=env, capture_output=True,
                           text=True, timeout=20)
        kv = {}
        with open(out) as f:
            lines = f.read().splitlines()
        for line in lines:
            k, _, v = line.partition("=")
            kv[k] = v
        p.scope = kv.get("scope")
        return kv.get("run"), kv.get("reason"), p


class MainAndDispatch(unittest.TestCase):
    def setUp(self):
        self.doc = load()
        self.script = policy_step(self.doc)["run"]

    def check(self, expected, scope=None, **kw):
        run, reason, p = run_policy(self.script, **kw)
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertEqual(run, expected, (kw, reason))
        self.assertTrue(reason, "a reason line must be recorded")
        self.assertIn("gate-mutation policy: run=%s" % expected, p.stdout)
        self.assertEqual(p.scope, scope or ("full" if expected == "true" else "none"))

    def test_schedule_runs_full_sweep(self):
        self.check("true", event="schedule", ref="refs/heads/main")

    def test_push_to_main_runs_the_related_rows(self):
        self.check("true", scope="narrow", event="push", ref="refs/heads/main")

    def test_schedule_is_declared(self):
        on = self.doc.get("on", self.doc.get(True))
        self.assertEqual(on["schedule"], [{"cron": "23 17 * * *"}])

    def test_dispatch_on_main_runs(self):
        self.check("true", event="workflow_dispatch", ref="refs/heads/main")
        self.check("true", event="workflow_dispatch", ref="refs/heads/main",
                   dispatch_input="false")

    def test_dispatch_on_branch_input_false_skips(self):
        self.check("false", event="workflow_dispatch", ref="refs/heads/feature",
                   dispatch_input="false")
        self.check("false", event="workflow_dispatch", ref="refs/heads/feature",
                   dispatch_input="")

    def test_dispatch_on_branch_input_true_runs(self):
        self.check("true", event="workflow_dispatch", ref="refs/heads/feature",
                   dispatch_input="true")

    def test_dispatch_input_declared_boolean_default_false(self):
        # PyYAML reads the bare key `on' as boolean True.
        on = self.doc.get("on", self.doc.get(True))
        inp = on["workflow_dispatch"]["inputs"]["gate_mutation"]
        self.assertEqual(inp["type"], "boolean")
        self.assertIs(inp["default"], False)
        self.assertTrue(inp["description"])


class FeaturePR(unittest.TestCase):
    PR_REF = "refs/pull/7/merge"

    def setUp(self):
        self.doc = load()
        self.script = policy_step(self.doc)["run"]

    def test_pr_runs_the_narrowed_scope(self):
        _run, _reason, p = run_policy(self.script, event="pull_request",
                                      ref=self.PR_REF, base_ref="main")
        self.assertEqual(p.scope, "narrow")

    def pr(self, base, labels=()):
        run, reason, p = run_policy(self.script, event="pull_request",
                                    ref=self.PR_REF, base_ref=base, labels=labels)
        self.assertEqual(p.returncode, 0, p.stderr)
        return run

    def test_pr_into_main_or_master_runs_without_label(self):
        self.assertEqual(self.pr("main"), "true")
        self.assertEqual(self.pr("master"), "true")

    def test_pr_into_other_base_skips_without_label(self):
        self.assertEqual(self.pr("develop"), "false")
        self.assertEqual(self.pr("develop", ["bug", "gate-mutation-x"]), "false")
        # exact match only: a comma inside one name must not fake the label
        self.assertEqual(self.pr("develop", ["a,gate-mutation"]), "false")

    def test_pr_into_other_base_runs_with_label(self):
        self.assertEqual(self.pr("develop", ["gate-mutation"]), "true")
        self.assertEqual(self.pr("develop", ["x", "gate-mutation"]), "true")

    def test_policy_env_does_not_interpolate_github_into_body(self):
        step = policy_step(self.doc)
        self.assertNotIn("${{", step["run"])
        env = step["env"]
        joined = " ".join(env.values())
        for needle in ("github.event_name", "github.ref", "github.base_ref",
                       "pull_request.labels", "inputs.gate_mutation"):
            self.assertIn(needle, joined)
        # the skip step takes its reason through env as well
        skip = [s for s in steps_of(self.doc) if "trigger policy" in s.get("name", "")
                and s.get("name", "").startswith("gate-mutation skipped")][0]
        self.assertNotIn("${{", skip["run"])

    def test_costly_steps_are_gated(self):
        by_name = {label(s): s for s in steps_of(self.doc)}
        for name in COSTLY:
            cond = by_name[name].get("if", "")
            self.assertIn("steps.policy.outputs.run == 'true'", cond, name)

    def test_skip_path_still_uploads_a_report(self):
        steps = steps_of(self.doc)
        skip = [s for s in steps if s.get("name", "").startswith("gate-mutation skipped")]
        self.assertEqual(len(skip), 1)
        self.assertEqual(skip[0]["if"], "steps.policy.outputs.run != 'true'")
        self.assertIn("nelisp-ai.sh gate gate-mutation", skip[0]["run"])
        self.assertIn("GATE-SKIP", skip[0]["run"])
        up = steps[-1]
        self.assertEqual(label(up), "Upload gate report")
        self.assertEqual(up["if"], "always()")
        self.assertEqual(up["with"]["if-no-files-found"], "error")
        self.assertEqual(up["with"]["path"].split(), ["target/gates/*.json", "target/gate-mutation-rows/*.json"])

    def test_verify_needs_unchanged(self):
        self.assertEqual(self.doc["jobs"]["verify"]["needs"],
                         ["smoke", "smoke-linux-b", "smoke-linux-c", "smoke-linux-d", "smoke-linux-e", "smoke-linux-f", "ert", "mutation", "subsystems", "parity-fuzz", "mutation-plan", "vscode"])
        self.assertNotIn("if", self.doc["jobs"]["mutation"])

    def test_original_steps_present_in_order(self):
        names = [label(s) for s in steps_of(self.doc)]
        pos = [names.index(n) for n in ORIGINAL_STEPS]
        self.assertEqual(pos, sorted(pos))

    def test_pull_request_types_not_extended(self):
        on = self.doc.get("on", self.doc.get(True))
        self.assertNotIn("types", on["pull_request"])


ONLY_ON_SCHEDULE = ("build", "mutation-plan", "mutation", "verify", "build-windows", "ert")
NO_ROWS = "gate-mutation: no rows for this shard"


def holds(condition, values):
    """Evaluate the `if:' conjunctions this workflow uses."""
    result = True
    for term in condition.split("&&"):
        term = term.strip()
        if term == "always()":
            continue
        m = re.fullmatch(r"([\w.]+) (==|!=) '([^']*)'", term)
        assert m, "unsupported condition term: %r" % term
        result = result and ((values.get(m[1], "") == m[3]) == (m[2] == "=="))
    return result


def ran_steps(doc, **outputs):
    values = {"steps.policy.outputs.run": "true", "steps.policy.outputs.scope": "narrow",
              "runner.os": "Linux", "github.event_name": "pull_request"}
    if "rows" in outputs:
        values["steps.select.outputs.rows"] = outputs["rows"]
    return [label(s) for s in steps_of(doc) if holds(s.get("if", "always()"), values)]


class EmptyShard(unittest.TestCase):
    def setUp(self):
        self.doc = load()
        self.costly = COSTLY + ["Restore standalone unit cache",
                                "Download the shared standalone reader"]

    def check_skips(self, doc):
        ran = ran_steps(doc, rows="false")
        self.assertEqual(sorted(set(ran) & set(self.costly)), [])
        self.assertIn(NO_ROWS, ran)
        self.assertIn("Upload gate report", ran)

    def test_empty_shard_skips_costly_steps_but_reports(self):
        self.check_skips(self.doc)
        names = [label(s) for s in steps_of(self.doc)]
        self.assertLess(names.index("gate-mutation row selection"),
                        names.index("Restore standalone unit cache"))
        report = [s for s in steps_of(self.doc) if label(s) == NO_ROWS][0]
        self.assertIn("nelisp-ai.sh gate gate-mutation", report["run"])
        self.assertIn("GATE-SKIP", report["run"])

    def test_rows_or_a_failed_selection_run_the_costly_steps(self):
        for rows in ("true", ""):
            ran = ran_steps(self.doc, rows=rows)
            self.assertEqual([n for n in self.costly if n not in ran], [], rows)
            self.assertNotIn(NO_ROWS, ran)
        step = [s for s in steps_of(self.doc) if s.get("id") == "select"][0]
        self.assertTrue(step["continue-on-error"])

    def test_negative_control_an_ungated_costly_step_is_detected(self):
        doc = load()
        step = [s for s in steps_of(doc) if label(s) == "Set up Emacs"][0]
        step["if"] = "steps.policy.outputs.run == 'true'"
        with self.assertRaises(AssertionError):
            self.check_skips(doc)


class SelectionStep(unittest.TestCase):
    """The shipped selection script against a throwaway repository."""

    def run_step(self, edit=None, script=None, shards=range(12), push=None):
        """PUSH commits the edit and moves origin/main to it, as a push to main
        does; its value becomes SELECT_BEFORE ("base": the commit before)."""
        tmp = tempfile.TemporaryDirectory(prefix="nelisp-select-step-")
        self.addCleanup(tmp.cleanup)
        root = tmp.name
        os.mkdir(os.path.join(root, "tools"))
        os.mkdir(os.path.join(root, "lisp"))
        for name in ("nelisp-gate-mutation.sh", "gate-mutation-shard.awk", "gate-mutation-select.py",
                     "nelisp-standalone-reader-build.sh", "gate-mutation-weights.txt"):
            shutil.copy2(os.path.join(ROOT, "tools", name), os.path.join(root, "tools", name))
        with open(os.path.join(root, "tools", "gate-mutations.txt"), "w") as f:
            f.write("g|lisp/a.el|s/1)/2)/|only row\n")
        with open(os.path.join(root, "lisp", "a.el"), "w") as f:
            f.write("(defun a ()\n  1)\n")

        def git(*args):
            subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid",
                            "-c", "commit.gpgsign=false", *args],
                           cwd=root, check=True, capture_output=True)
        git("init", "-q")
        git("add", "-A")
        git("commit", "-q", "-m", "base")
        git("update-ref", "refs/remotes/origin/main", "HEAD")
        if edit:
            edit(root)
        before = ""
        if push:
            before = subprocess.run(["git", "rev-parse", "HEAD"], cwd=root, check=True,
                                    capture_output=True, text=True).stdout.strip()
            before = before if push == "base" else push
            git("add", "-A")
            git("commit", "-q", "-m", "pushed")
            git("update-ref", "refs/remotes/origin/main", "HEAD")
        if script is None:
            script = [s for s in steps_of(load()) if s.get("id") == "select"][0]["run"]
        results = []
        for k in shards:
            out = os.path.join(root, ".output")
            open(out, "w").close()
            env = {a: b for a, b in os.environ.items() if not a.startswith("NELISP_GATE_MUTATION_")}
            env.update(GITHUB_OUTPUT=out, GITHUB_ENV=os.path.join(root, ".env"),
                       SELECT_SHARD="%d/12" % k, SELECT_BEFORE=before)
            p = subprocess.run(["bash", "-eo", "pipefail", "-c", script], cwd=root, env=env,
                               capture_output=True, text=True, timeout=60)
            with open(out) as f:
                kv = dict(l.partition("=")[::2] for l in f.read().splitlines())
            results.append((p, kv))
        return results

    @staticmethod
    def edit_row_definition(root):
        with open(os.path.join(root, "lisp", "a.el"), "w") as f:
            f.write("(defun a ()\n  (check)\n  1)\n")

    def test_no_related_row_means_no_rows(self):
        for p, kv in self.run_step(shards=[0, 11]):
            self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
            self.assertEqual(kv["rows"], "false")
            self.assertIn("no row is related", kv["reason"])

    def test_one_related_row_runs_in_exactly_one_shard(self):
        results = self.run_step(edit=self.edit_row_definition)
        self.assertEqual(sorted(kv.get("rows") for _p, kv in results), ["false"] * 11 + ["true"],
                         results[0][0].stdout)

    def test_a_push_is_compared_with_the_commit_before_it(self):
        results = self.run_step(edit=self.edit_row_definition, push="base")
        self.assertEqual(sorted(kv.get("rows") for _p, kv in results), ["false"] * 11 + ["true"],
                         results[0][0].stdout)

    def test_a_push_from_an_unknown_commit_stays_a_full_sweep(self):
        for before in ("0" * 40, "f" * 40):
            results = self.run_step(edit=self.edit_row_definition, push=before)
            self.assertIn("true", [kv.get("rows") for _p, kv in results])
            self.assertNotIn("narrowed against", results[0][0].stdout)

    def test_negative_control_a_push_compared_with_itself_is_detected(self):
        script = [s for s in steps_of(load()) if s.get("id") == "select"][0]["run"]
        mutated = script.replace("${SELECT_BEFORE:-origin/main origin/master}", "origin/main origin/master")
        self.assertNotEqual(mutated, script)
        results = self.run_step(edit=self.edit_row_definition, push="base", script=mutated)
        self.assertNotIn("true", [kv.get("rows") for _p, kv in results])

    def test_a_failing_selection_leaves_rows_unset(self):
        def drop_table(root):
            os.remove(os.path.join(root, "tools", "gate-mutations.txt"))
        for p, kv in self.run_step(edit=drop_table, shards=[0]):
            self.assertNotEqual(p.returncode, 0, p.stdout)
            self.assertNotIn("rows", kv)

    def test_negative_control_a_step_that_ignores_the_skip_is_detected(self):
        script = [s for s in steps_of(load()) if s.get("id") == "select"][0]["run"]
        mutated = script.replace("'rows=false'", "'rows=true'")
        self.assertNotEqual(mutated, script)
        (_p, kv), = self.run_step(script=mutated, shards=[0])
        self.assertNotEqual(kv["rows"], "false")


class Plan(unittest.TestCase):
    """tools/ci-mutation-plan.sh: enough shards, no more, 20 when unsure."""

    def plan(self, event, rows=1, weight=60, before=None, damage=None):
        with tempfile.TemporaryDirectory(prefix="nelisp-plan-") as root:
            for d in ("tools", "lisp"):
                os.mkdir(os.path.join(root, d))
            for name in ("ci-mutation-plan.sh", "nelisp-gate-mutation.sh", "gate-mutation-shard.awk",
                         "gate-mutation-select.py", "nelisp-standalone-reader-build.sh"):
                shutil.copy2(os.path.join(ROOT, "tools", name), os.path.join(root, "tools", name))
            with open(os.path.join(root, "tools", "gate-mutations.txt"), "w") as f:
                f.writelines("g|lisp/a.el|s/%d)/x)/|row %d\n" % (i, i) for i in range(30))
            with open(os.path.join(root, "tools", "gate-mutation-weights.txt"), "w") as f:
                f.writelines("g|lisp/a.el|%d\t%d\n" % (i + 1, weight) for i in range(30))
            source = os.path.join(root, "lisp", "a.el")
            forms = ["(defun a%d ()\n  %d)\n" % (i, i) for i in range(30)]

            def commit():
                with open(source, "w") as f:
                    f.write("\n".join(forms))
                for args in (["add", "-A"], ["commit", "-q", "--allow-empty", "-m", "c"]):
                    subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid",
                                    "-c", "commit.gpgsign=false", *args], cwd=root, check=True,
                                   capture_output=True)
            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            commit()
            base = subprocess.run(["git", "rev-parse", "HEAD"], cwd=root, check=True,
                                  capture_output=True, text=True).stdout.strip()
            for i in range(rows):
                forms[i] = forms[i].replace("()\n", "()\n  (check)\n")
            commit()
            if damage:
                os.remove(os.path.join(root, "tools", damage))
            env = {a: b for a, b in os.environ.items() if not a.startswith("NELISP_GATE_MUTATION_")}
            p = subprocess.run(["bash", "tools/ci-mutation-plan.sh", event, before or base], cwd=root,
                               env=env, capture_output=True, text=True, timeout=60)
            self.assertEqual(p.returncode, 0, p.stderr)
            kv = dict(l.split("=", 1) for l in p.stdout.splitlines())
            self.assertEqual(json.loads(kv["shards"]), list(range(int(kv["count"]))))
            return int(kv["count"])

    def test_no_or_few_rows_take_one_shard(self):
        self.assertEqual(self.plan("push", rows=0), 1)
        self.assertEqual(self.plan("push", rows=3), 1)

    def test_many_rows_take_more_shards(self):
        self.assertEqual(self.plan("push", rows=30, weight=60), 2)
        self.assertEqual(self.plan("push", rows=30, weight=100), 4)
        self.assertEqual(self.plan("push", rows=30, weight=3000), 20)

    def test_the_night_an_unknown_base_and_a_failure_take_twelve(self):
        self.assertEqual(self.plan("schedule"), 20)
        self.assertEqual(self.plan("workflow_dispatch"), 20)
        self.assertEqual(self.plan("push", before="0" * 40), 20)
        self.assertEqual(self.plan("push", damage="gate-mutations.txt"), 20)

    def test_the_workflow_uses_the_plan_everywhere(self):
        job = load()["jobs"]["mutation"]
        self.assertIn("mutation-plan", job["needs"])
        self.assertEqual(job["strategy"]["matrix"]["shard"],
                         "${{ fromJSON(needs.mutation-plan.outputs.shards) }}")
        with open(WORKFLOW) as f:
            self.assertNotRegex(f.read(), r"matrix\.shard \}\}(/| of )1[26]")


class Nightly(unittest.TestCase):
    """On `schedule' only the builds, ERT, the sweep and its verdict run."""

    def setUp(self):
        self.doc = load()

    def check_jobs(self, doc):
        for name, job in doc["jobs"].items():
            cond = job.get("if", "always()")
            runs = holds(cond, {"github.event_name": "schedule"})
            self.assertEqual(runs, name in ONLY_ON_SCHEDULE, name)
            self.assertTrue(holds(cond, {"github.event_name": "push"}), name)

    def step(self, doc, name):
        return [s for s in doc["jobs"]["verify"]["steps"] if label(s) == name][0]

    def test_only_the_sweep_runs(self):
        self.check_jobs(self.doc)

    def test_negative_control_an_ungated_job_is_detected(self):
        doc = load()
        del doc["jobs"]["smoke"]["if"]
        with self.assertRaises(AssertionError):
            self.check_jobs(doc)

    def test_verify_skips_the_full_verify_only_on_schedule(self):
        full = self.step(self.doc, "AI toolchain verify (all tiers, union of every job)")["if"]
        nightly = self.step(self.doc, "Nightly gate-mutation verdict")["if"]
        merge = self.step(self.doc, "Merge the mutation shards into one report")
        self.assertNotIn("if", merge)
        for event, want in (("schedule", (False, True)), ("push", (True, False))):
            values = {"github.event_name": event}
            self.assertEqual((holds(full, values), holds(nightly, values)), want, event)

    def judge(self, statuses, job="success", script=None):
        """Merge the shard reports, then run the shipped verdict on them."""
        if script is None:
            script = self.step(self.doc, "Nightly gate-mutation verdict")["run"]
        with tempfile.TemporaryDirectory() as tmp:
            for k, status in enumerate(statuses):
                d = os.path.join(tmp, "collected", "gate-reports-mutation-%d" % k)
                os.makedirs(d)
                with open(os.path.join(d, "gate-mutation.json"), "w") as f:
                    json.dump({"name": "gate-mutation", "status": status, "ran": 1,
                               "failed": int(status == "fail")}, f)
                if status != "skip":
                    with open(os.path.join(d, "gate-mutation-rows-%d.json" % k), "w") as f:
                        json.dump({"shard": "%d/12" % k, "selected_total": sum(
                            s != "skip" for s in statuses), "assigned": 1, "passed": 1}, f)
            merge = subprocess.run(
                ["bash", os.path.join(ROOT, "tools", "nelisp-merge-gate-reports.sh"),
                 "gate-mutation", "12", "collected", "target/gates"],
                cwd=tmp, capture_output=True, text=True, timeout=30)
            if merge.returncode != 0:
                return merge.returncode
            return subprocess.run(["bash", "-eo", "pipefail", "-c", script], cwd=tmp,
                                  env=dict(os.environ, MUTATION_RESULT=job),
                                  capture_output=True, text=True, timeout=30).returncode

    def test_verdict(self):
        self.assertEqual(self.judge(["pass"] * 12), 0)
        self.assertNotEqual(self.judge(["pass"] * 11 + ["fail"]), 0)
        self.assertNotEqual(self.judge(["pass"] * 11), 0, "a shard without a report")
        self.assertNotEqual(self.judge(["skip"] * 12), 0, "a sweep that ran nothing")
        self.assertNotEqual(self.judge(["pass"] * 12, job="failure"), 0)

    def test_negative_control_a_lenient_verdict_is_detected(self):
        script = self.step(self.doc, "Nightly gate-mutation verdict")["run"]
        mutated = script.replace('report["status"] == "pass"', 'report["status"] != "x"')
        self.assertNotEqual(mutated, script)
        self.assertEqual(self.judge(["pass"] * 11 + ["fail"], script=mutated), 0)


class NegativeControl(unittest.TestCase):
    """The tests must be able to fail: a mutated policy script is caught."""

    def test_script_without_label_check_is_detected(self):
        script = policy_step(load())["run"]
        mutated = script.replace('"gate-mutation" in', '"gate-mutation-zz" in')
        self.assertNotEqual(mutated, script)
        run, _, _ = run_policy(mutated, event="pull_request", ref=FeaturePR.PR_REF,
                               base_ref="develop", labels=["gate-mutation"])
        self.assertEqual(run, "false", "mutated script should lose the label branch")

    def test_policy_that_sweeps_on_push_or_skips_the_schedule_is_detected(self):
        script = policy_step(load())["run"]
        for old, new, event, was in (("decide true narrow 'push:", "decide true full 'push:", "push", "narrow"),
                                     ("schedule)", "schedule-zz)", "schedule", None)):
            mutated = script.replace(old, new)
            self.assertNotEqual(mutated, script)
            run, reason, _p = run_policy(mutated, event=event, ref="refs/heads/main")
            if event == "push":
                self.assertNotEqual(_p.scope, was)
            else:
                self.assertIn("unexpected event", reason)


if __name__ == "__main__":
    names = [a for a in sys.argv[1:]]
    if names:
        suite = unittest.defaultTestLoader.loadTestsFromNames(names, sys.modules[__name__])
        res = unittest.TextTestRunner(verbosity=1).run(suite)
        sys.exit(0 if res.wasSuccessful() else 1)
    unittest.main(verbosity=1)
