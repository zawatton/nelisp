#!/usr/bin/env python3
"""Every check step of the split CI jobs exists, in exactly one of them.

The jobs that were one serial list (`gates', the Linux lane of `smoke') are
split into parallel jobs.  This test keeps the list of step names that must
exist, so a step cannot be lost or duplicated when jobs are rearranged, and
checks that the verifier phases of stage-d-v3.0-standalone.yml cover every
phase once and that the CHECKED allocator smoke does not depend on the ERT
variant.  The workflows are parsed with pyyaml; no step is executed.

Run:  python3 -I test/nelisp-ci-step-inventory-test.py
NELISP_CI_WORKFLOW points the test at a damaged copy (negative control).
"""
import copy
import os
import re
import sys
import unittest

try:
    import yaml
except ImportError:
    import site
    sys.path.append(site.getusersitepackages())
    try:
        import yaml
    except ImportError as exc:
        sys.exit("nelisp-ci-step-inventory-test: pyyaml is required (%s)" % exc)

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
WORKFLOWS = os.path.join(ROOT, ".github", "workflows")
WORKFLOW = os.environ.get("NELISP_CI_WORKFLOW") or os.path.join(WORKFLOWS, "ci.yml")
STAGE_D = os.path.join(WORKFLOWS, "stage-d-v3.0-standalone.yml")

# group -> (jobs that share the list, step names)
GROUPS = {
    "gates": (["gates", "gates-ert"], [
    'ERT suite, host only (fast red; standalone-dependent cases skip here and run in the matrix)',
    'Preflight gates (inventories + parity, all failures collected)',
    ]),
    "smoke": (["smoke", "smoke-linux-b", "smoke-linux-c", "smoke-linux-d", "smoke-linux-e", "smoke-linux-f", "vscode"], [
    'Byte-compile',
    'Unsafe-surface inventory (Doc 170 sec 4.3 baseline gate)',
    'Namespace-boundary inventory (nl-ns ratchet); Linux lane only',
    'Unbalanced-paren check (nl-parens); Linux lane only',
    'Reader surface audit (fboundp-liar builtins); Linux lane only',
    'Package dependency graph (nelisp-pkg); Linux lane only',
    'Hand-written load lists (nelisp-pkg); Linux lane only',
    'Doc 171 G4 native TCO benchmark (TCO-rewritten defun vs hand-written nl-loop, floor 0.95x; Linux is the only lane with the cc + objcopy native-exec toolchain)',
    'Standalone NeLisp CHECKED allocator smoke (Doc 170 Stage 2 redzone/generation/leak report; Windows x86_64)',
    'Standalone NeLisp CHECKED allocator smoke (Doc 170 Stage 2; Linux x86_64)',
    'Native compilation probe (informational; Linux x86_64)',
    'Standalone NeLisp checked-allocator soak (Doc 170 sec 5.3: redzone + leak blockers; Linux x86_64)',
    "Standalone NeLisp shadow differential (native builtins vs the prelude's redefinitions; Linux x86_64)",
    'Emacs parity (differential vs stock Emacs; Linux x86_64)',
    'Gate self-check and partial-argument inventory (Linux x86_64)',
    'AI toolchain check-tier gates (tools/ai/nelisp-ai.sh check); Linux x86_64',
    'Compat-table shadowing ratchet (tools/ai/nelisp-ai.sh gate emacs-compat); Emacs 31.1',
    'Mach-O acceptance (NeLisp-emitted arm64 exec + MH_OBJECT vs codesign/clang/ld64; macOS)',
    'Standalone NeLisp reader->eval (text -> AOT reader, zero Rust; x86_64 Linux)',
    'Package resolver and lock contracts (tools/ai/nelisp-ai.sh gate package-resolver); no runtime build',
    'Project creation, run, and test integration (tools/ai/nelisp-ai.sh gate project-cli-integration); Linux x86_64',
    'Native selected-test execution and machine-readable failure contracts (tools/ai/nelisp-ai.sh gate project-test-runner); Linux x86_64',
    'Benchmark completion, input identity, and bounded execution contracts (tools/ai/nelisp-ai.sh gate project-bench); Linux x86_64',
    'Native builtin fixed-arity contract (tools/ai/nelisp-ai.sh gate builtin-arity); Linux x86_64',
    'defvar/defconst/let dynamic-binding contract (tools/ai/nelisp-ai.sh gate special-variables); Linux x86_64',
    'Public make-symbol identity contract (tools/ai/nelisp-ai.sh gate symbol-identity); Linux x86_64',
    'tools/nelisp-reference-parity.py false-positive controls (tools/ai/nelisp-ai.sh gate reference-parity); host-only',
    'Language server contract (tools/ai/nelisp-ai.sh gate lsp-server); host-only',
    'Internal tag-16 symbol representation (tools/ai/nelisp-ai.sh gate native-symbol-test); Linux x86_64',
    'Project source documentation generation (tools/ai/nelisp-ai.sh gate project-doc); no runtime build',
    'VS Code: install xvfb (network)',
    'VS Code: npm ci (network)',
    'VS Code: grammar tests',
    'VS Code: process tests',
    'VS Code: package the extension',
    'VS Code: real extension host (xvfb)',
    'Package HTTPS acquisition and cache contracts (tools/ai/nelisp-ai.sh gate package-store); no runtime build',
    'Artifact-service receipts, reads and error identities (tools/ai/nelisp-ai.sh gate artifact-service); no runtime build',
    'Project manifest edits and failed publication recovery (tools/ai/nelisp-ai.sh gate project-manifest); no runtime build',
    'Registry HTTPS snapshots and CLI search integration (tools/ai/nelisp-ai.sh gate package-registry); no runtime build',
    'Binary-size ratchet (target/nelisp vs pinned baseline, tools/nelisp-binary-size-baseline.txt; Linux x86_64)',
    'Standalone NeLisp SELF-HOST (interpreter compiles recursive fact -> native ELF, zero emacs; x86_64 Linux)',
    'AI toolchain binary-tier gate: native artifact (tools/ai/nelisp-ai.sh native-artifact); Linux x86_64',
    'AI toolchain binary-tier gate: native-unit REPL replacement smoke (tools/ai/nelisp-ai.sh gate native-unit-repl-smoke); Linux x86_64',
    'Byte-compile lisp/ against its baseline (tools/ai/nelisp-ai.sh gate lisp-byte-compile); Linux',
    'Byte-compiler process failure controls',
    'Mutation harness restoration failure controls',
    'CI workflow structure tests',
    'Gate output streaming and reader-smoke timing',
    'Mutation harness row budgets and timing report',
    'Arena reclaim zeroing / sexp-clone bind smoke (tools/ai/nelisp-ai.sh gate nelisp-sexp-clone-bind-smoke); Linux x86_64',
    'Native code against the interpreter, generated programs (tools/ai/nelisp-ai.sh gate aot-differential); Linux x86_64',
    'Small-string block leak smoke (tools/ai/nelisp-ai.sh gate standalone-string-block-leak-smoke); Linux',
    'Build-stamp skip logic (tools/ai/nelisp-ai.sh gate build-stamp); host only, no runtime build',
    'Build, install, relocate, and use the Linux project toolchain bundle (tools/ai/nelisp-ai.sh gate project-distribution); Linux x86_64',
    'Locked project dependencies and isolated executable (tools/ai/nelisp-ai.sh gate project-packages); Linux x86_64',
    'Project CLI result contract (no runtime build)',
    'Native packaging acceptance (tools/ai/nelisp-ai.sh gate project-build); Linux x86_64',
    'Profiled standalone ELF: recursive counts and failure reports (tools/ai/nelisp-ai.sh gate project-profile-build); Linux x86_64',
    'Debug artifacts remain inspectable without source, host Emacs, or execution (tools/ai/nelisp-ai.sh gate project-debug); Linux x86_64',
    'Run and isolated ELF share lossless application arguments and environment (tools/ai/nelisp-ai.sh gate project-arguments); Linux x86_64',
    'AI toolchain binary-tier gate: declarative FFI surface (tools/ai/nelisp-ai.sh gate ffi-dsl); Linux x86_64',
    'AI toolchain binary-tier gate: pure-elisp ELF loader (tools/ai/nelisp-ai.sh gate ffi-loader); Linux x86_64',
    ]),
    "ert": (["ert"], [
    'Standalone NeLisp CHECKED allocator smoke (Doc 170 Stage 2; Linux x86_64)',
    'Standalone NeLisp CHECKED allocator smoke (Doc 170 Stage 2 redzone/generation/leak report; Windows x86_64)',
    'Run smoke tests',
    'Run smoke tests with the JIT enabled',
    'Run smoke tests with the JIT disabled',
    ]),
}
PHASES = ["cache", "eval", "reader"]


def load(path):
    with open(path) as f:
        return yaml.safe_load(f)


def check_steps(doc):
    bad = []
    for group, (jobs, wanted) in GROUPS.items():
        got = {}
        for job in jobs:
            if job not in doc["jobs"]:
                bad.append("%s: no job %s" % (group, job))
                continue
            for s in doc["jobs"][job]["steps"]:
                got.setdefault(s.get("name"), []).append(job)
        for n in wanted:
            if len(got.get(n, [])) != 1:
                bad.append("%s: step %r is in %r, expected exactly one job" % (group, n, got.get(n, [])))
    return bad


def check_checked_smoke(doc):
    bad = []
    job = doc["jobs"]["ert"]
    if "matrix.variant" in str(job.get("env", "")):
        bad.append("ert: job env depends on the variant")
    checked = [s for s in job["steps"] if "standalone-reader-checked" in s.get("run", "")]
    if len(checked) != 2:
        bad.append("ert: expected the Linux and Windows CHECKED steps, got %d" % len(checked))
    for s in checked:
        if "matrix.variant == 'plain'" not in s.get("if", ""):
            bad.append("ert: CHECKED smoke runs in every variant")
        if "variant" in s.get("run", "") + str(s.get("env", "")):
            bad.append("ert: CHECKED smoke command depends on the variant")
    # Every Windows cell gets the shared reader, whatever the variant.
    ready = [s for s in job["steps"]
             if "ci-prebuilt.py finalize windows-x86_64" in s.get("run", "")
             and s.get("if") == "runner.os == 'Windows'"]
    if len(ready) != 1:
        bad.append("ert: the jit/nojit cells have no Windows reader build for the standalone cases")
    return bad


def check_stage_d(doc):
    bad = []
    for name in ("linux-x86_64", "macos-aarch64", "windows-x86_64"):
        # The reader leg is its own job: it uses the cross-built binary.
        covered = []
        parts = []
        for job_name in (name, name + "-reader"):
            job = doc["jobs"].get(job_name)
            if job is None:
                continue
            parts.append((job_name, job))
            expr = str(job.get("env", {}).get("PHASES", ""))
            for leg in job["strategy"]["matrix"]["leg"]:
                m = re.search(r"matrix\.leg == '%s' && '([^']+)'" % leg, expr)
                covered += (m.group(1) if m else leg).split(",")
        if sorted(covered) != PHASES:
            bad.append("%s: legs cover %r, expected each of %r once" % (name, covered, PHASES))
        for job_name, job in parts:
            expr = str(job.get("env", {}).get("PHASES", ""))
            run = "\n".join(s.get("run", "") for s in job["steps"])
            if ("$PHASES" if expr else "-Phases ${{ matrix.leg }}") not in run:
                bad.append("%s: the leg is not passed to the verifier" % job_name)
    return bad


class StepInventory(unittest.TestCase):
    def setUp(self):
        self.doc = load(WORKFLOW)

    def test_every_step_exactly_once(self):
        self.assertEqual(check_steps(self.doc), [])

    def test_checked_smoke_once_per_os(self):
        self.assertEqual(check_checked_smoke(self.doc), [])

    def test_stage_d_legs(self):
        self.assertEqual(check_stage_d(load(STAGE_D)), [])


class NegativeControls(unittest.TestCase):
    def setUp(self):
        self.doc = load(WORKFLOW)

    def test_lost_step_is_reported(self):
        d = copy.deepcopy(self.doc)
        d["jobs"]["smoke-linux-c"]["steps"] = [
            s for s in d["jobs"]["smoke-linux-c"]["steps"] if s.get("id") != "reader-test"]
        self.assertTrue(check_steps(d))

    def test_duplicated_step_is_reported(self):
        d = copy.deepcopy(self.doc)
        step = [s for s in d["jobs"]["gates"]["steps"] if s.get("name", "").startswith("Preflight")][0]
        d["jobs"]["gates-ert"]["steps"].append(step)
        self.assertTrue(check_steps(d))

    def test_checked_smoke_in_every_variant_is_reported(self):
        d = copy.deepcopy(self.doc)
        for s in d["jobs"]["ert"]["steps"]:
            s["if"] = s.get("if", "").replace(" && matrix.variant == 'plain'", "")
        self.assertTrue(check_checked_smoke(d))

    def test_dropped_leg_is_reported(self):
        d = load(STAGE_D)
        d["jobs"]["windows-x86_64"]["strategy"]["matrix"]["leg"].remove("cache")
        self.assertTrue(check_stage_d(d))


if __name__ == "__main__":
    unittest.main()
