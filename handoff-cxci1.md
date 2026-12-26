# CXCI1 comparison handoff

## Current counts

- Latest full sweep with the special-aware filter: 765/765 par files match GNU. One earlier run had a `par-fxenv` timing-ratio failure (`P2 equal env ratio`); the focused rerun passed 21/21 and the next full sweep passed. Focused closure checks in five files passed 80/80, including `par-nested-env2` 12/12 and startup 26/26.
- Remaining closure differences: `par-nested-env2` B1/B3/B4 retain `nv-s1`/`nv-ns1` (and `nv-s2` in B4) where GNU keeps only used bindings. `par-startup` now matches 26/26; `par-nested-env` 17/17; `par-r5-identity` 4/4.
- Runtime changes in `emacs-process--call-process-command`: child commands now receive dynamically bound `process-environment`, and child `PWD` is corrected for changed cwd. Focused rows pass: dynamic env 1/1, PWD 1/1, process environment 11/11, process spawn 22/22, subprocess 117/117.
- Native feature comparisons pass 42/42 invocations using `target/nelisp-dynamic` with its matching `build/nemacs-runtime-dynamic.dump`. `par-r5-identity` passes 4/4 when its child runtime uses that matching dump.
- Minimal closure example: `(progn (defvar nv-s1 1) (let ((o (eval '(lambda () (lambda () 1)) '(nv-s1 nv-ns1 t)))) (funcall o) (funcall o) (prin1 (aref o 2))))`. GNU and NeLisp now both print `(nv-s1 nv-ns1 t)`. GNU `src/eval.c` `Feval` binds the explicit lexical alist; NeLisp closure storage reverses its internal environment list, so placing the marker at the internal head preserves GNU's visible tail order.
- `par-dir-attrs` count checks now assert exact returned count and that each returned name belongs to the full listing; GNU `src/dired.c` reads directory entries until COUNT, then sorts only when `NOSORT` is false.

## Setup and tool notes

- Ran the requested fetch, checkout, setup script, and sourced `/tmp/nelisp-cloud/env` in shells. Setup still printed an anvil no-answer warning; setting writable `HOME=/tmp/nelisp-cloud/home` and adding installed Anvil bin paths made commands work. `valgrind` was not on PATH, so no callgrind profile was run.
- GNU source check for process environment: `src/callproc.c` builds child `envp` from `Vprocess_environment`, preserving first-wins entries and lone-name tombstones.
- `par-file-names2` mismatched under local GNU because `/test-home` is missing here. Its fixture now uses a temporary writable `default-directory`; it still checks the autosave filename pattern and passes on GNU and the dynamic runtime.
- Process ERT files ran 59 tests: 47 passed and 12 failed. The base branch produced the same 47/12 result. `anvil-ert-compare` reported 0 tests because the ERT source files were unchanged.

## Next work

1. Trace the `par-nested-env2` B1/B3/B4 filter and each local-name source. GNU `cconv-make-interpreted-closure` trims ENV only when `lexvars` is non-empty; symbol-only ENV is preserved, while lexical-pair ENV uses `cconv-fv` and retains used lexical and dynamic vars.
2. Trace the B1 capture filter and its source frame/slot, make a filter change at that owning path, then rerun the 55 focused printed rows and 765-file sweep.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-create`, `anvil-golden`, `anvil-rowdiff`, and `ert-run-distilled`. `nested-defun-read` could not read the one-line quoted native unit at `lisp/nelisp-cc-evalport-env-leaves-frame.el:40`; patch `anvil-patch/0002-nested-read-one-line-quoted.patch` removes the line anchor from its expression matcher and adds an ERT regression test. The test passed 1/1 in `/tmp/anvil-cxci1-patch`. During the current setup, `anvil-call` repeatedly returned no answer with `Wrong type argument: sqlitep, nil`; `anvil` tools remain unavailable in this checkout.
- `nested-defun-read` prepends a source location line. Feeding the whole response to `nested-defun-replace` inserted the metadata line into Lisp; removed it and checked the definition. Patch `anvil-patch/0001-reject-metadata-prefix.patch` adds validation plus an ERT regression test; passed 1/1 on Anvil `develop`.
- Installed Anvil lacks `nested-defun-read`'s `out` parameter and the `anvil-ert-compare`/`anvil-hang` commands; the cloned `develop` tree has these. `anvil-affected` reported no tests for the process change because it ranks static direct/one-caller references; explicit comparison rows establish behavior. No patch filed for that expected limitation.
- No other Anvil patches written.
- Current unfiltered local run with the matching dynamic dump completed 586 comparison files and 82,017 expected printed rows: 582 files matched, 4 files differed. The four files were the three recorded closure-environment groups plus `par-r5-identity`; its child runs need the matching dump configuration before treating those 4 child-exit rows as runtime differences. This run is a separate census from the earlier recorded 764-row baseline, so counts are not combined.
- Latest experiments: a first native local-name intersection over-filtered symbol-only environments (par-nested-env 0/17 and regressions in nested-env2) and was reverted. A narrower empty-bindings check now detects lexical pairs rather than any frame binding; with empty free-variable filter it returns the canonical `(t)` closure env. This built, and focused rows pass for `par-startup` 26/26, `par-nested-env` 17/17, and `par-r5-identity` 4/4; `par-nested-env2` remains 9/12. GNU `cconv.el` lines 933-973 confirms that a null lexical-variable set skips trimming, while lexical pairs invoke `cconv-fv` and `(or newenv '(t))`. Current runtime diff is the lexical-pair detector in `lisp/nelisp-cc-frame-stack-find.el` plus the empty-filter branch in the standalone closure capture source. Local-name filter attempts were split into all-filtered-frames, lexical-pair-frames only, and all frames behind the lexical-pair gate; each built and was compared. The first over-filtered symbol-only closure environments; the latter two left the 3 `par-nested-env2` results unchanged. All attempts were reverted. This points to the declaration source being outside `nl_capture_local_declarations_w`, or filtered-mode selection occurring before that path; the next trace must log the `nl_env_capture_filter_body_w` filter/tag and frame source for B1. Minimal example: `(let ((o (eval '(lambda (a) (lambda () a)) '(nv-s1 nv-ns1 t)))) (funcall o 5) (aref o 2))` retains `nv-s1`/`nv-ns1` in NeLisp where GNU keeps only the used lexical pair. Next trace why `nl_capture_local_declarations_w` is not the source of these names, then filter the owning declaration list only on the lexical-pair path. No owner decision is required; this remains open. The next attempt narrowed to B1: GNU `cconv-fv` on `(function (lambda () a))`, lexvars `(a)`, dynvars `(nv-s1 nv-ns1)` returns `((a))`. A gated native probe that would expose the runtime filter failed twice during standalone build (first `Wrong type argument: stringp, name`; then `void-function string-suffix-p` / `nelisp-bytecode-compiler-input-dialect`). Reverted it. Minimal B1: `(let ((o (eval '(lambda () (let ((a 1)) (lambda () a))) '(nv-s1 nv-ns1 t)))) (aref (funcall o) 2))`; GNU keeps only `(a . 1)`. Next trace the filter/tag and frame capture data for this single row; the debug attempt is recorded, but no owner decision is needed. A temporary probe that returned the computed filter instead of the captured env failed once during prelude composition (`void-function nelisp-bytecode-compiler-input-dialect`, then `void-variable names`); the probe was reverted, the checked-in source rebuilt successfully, and focused rows were rerun.


## Latest closure filter fix

- Added a second-stage local declaration filter in `nl_capture_local_declarations_w`: when a closure's free-variable filter is active, retain only local declarations that are both in that filter and marked dynamically bound in the frame. This fixes the three prior `par-nested-env2` rows B1/B3/B4 (the standalone binary built and comparison rows verified all three now match GNU).
- Focused comparison: 59 rows in four files, 57 matching, 2 remaining: B2 expected `((a . 1) nv-ns1)` but runtime returns `((a . 1)`; startup `e bundle closure` errors with `void-variable st-b-ns3` instead of `((5 6 7) 1 1)`. These need the owning dynamic binding capture path, not the just-fixed lexical declarations.
- Validation: native pin regeneration and `make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1` succeeded; runtime dump regenerated; comparison rows `par-nested-env2`, `par-nested-env`, `par-startup`, `par-r5-identity` all completed.
- Next: trace `nelisp_frame_binding_dynamic_p` / `nl_capture_filter_contains` for B2 and startup's dynamic `symbol-value` case, make separate smallest comparison rows, then run the full 765-file sweep.


## Full sweep after selective local filter

- `nl_capture_local_declarations_w` now keeps only local declaration names that appear in the closure's free-variable filter. For filtered closure frames this removes names unrelated to the closure while preserving captures represented by the filter. It fixes B1/B2/B3 and startup `e bundle closure`; `par-fxenv` remains green.
- Full sweep: 765/765 par files completed; 764 match GNU and only `par-nested-env2` differs. Its only remaining printed mismatch is B4: runtime `((b . 2) (a . 5) nv-s1)`, GNU `((b . 2) (a . 5))`. Previous candidate had three B1/B3/B4 mismatches, so two rows are fixed with no new file-level mismatch.
- A stricter filter requiring `nelisp_frame_binding_dynamic_p` fixed B4 but dropped a required `fe-c` capture in `par-fxenv`, and still missed B2/startup. A second experiment using Lisp `special-variable-p` failed native linking (`unresolved symbol: special-variable-p`); replacing it with `bf_declared_special_p` from the guessed frame-stack pointer linked but segfaulted while composing the cold image. Both probes were removed. Restored the filter-only candidate and rebuilt; targeted five-file comparison and full 765-file sweep pass as described above.
- Next: fix B4's extra globally special `nv-s1` without removing non-global special captures; inspect GNU `cconv` and the runtime's declared-special metadata from a valid owning environment.


## Special-aware filter and current sweep

- GNU `cconv.el` trims closure ENV using its free-variable set. A globally special variable needs no captured env entry unless the current frame has a local dynamic binding. Added `nl_capture_symbol_declared_special_p`, mirroring `bf_declared_special_p`'s direct symbol-header test (special flag `16384`), and keep filtered names when they are non-special or dynamically bound in the frame. This removed B4's extra global `nv-s1` without regressing `par-fxenv`'s `fe-c` capture.
- Build and comparison: regenerated native pins, rebuilt `target/nelisp-dynamic`, regenerated matching runtime dump; five-file focused comparison passed 80/80 (`par-nested-env2`, `par-fxenv`, `par-startup`, `par-nested-env`, `par-r5-identity`).
- Full sweep completed 765 files: the only first-pass failure was `par-fxenv` row `P2 equal env ratio` (`nil` vs `t`, timed comparison); rerunning that file alone passed 21/21. Thus no stable runtime value mismatch remains in these sweeps, but the timing row should be watched on the next full run.
- Failed experiments: requiring local dynamic metadata alone lost `fe-c`; direct Lisp `special-variable-p` did not link as a native symbol; guessing the mirror argument for `bf_declared_special_p` linked then segfaulted during cold-image composition. Both failed native probes were removed.
- Next: review whether the full-sweep `P2 equal env ratio` failure repeats under the current binary; if it does, profile that benchmark and fix the speed regression without altering the threshold or allowing the check to fail.

## Anvil update

- This turn attempted `anvil-call nested-defun-read file=... name=...`; the server repeatedly returned `no answer from the server` (`/tmp/anvil-batch-stdio.err`). Used Anvil definitions/search in earlier work; changed this Lisp by small textual replacement only after the server failure and ran Emacs `check-parens`, pin regeneration, and the native comparison gates. No Anvil feature patch was added for a dead server process; existing `0001` and `0002` patches remain the code-level improvements with their ERT evidence recorded above.


## Final comparison status for this pass

- Re-ran the complete dynamic runtime comparison after the global-special filter fix: `ROWS=765 MATCH=765`. The transient `par-fxenv` P2 timing-ratio discrepancy did not recur. All previously identified closure rows now match GNU, including B4.
- Final checks passed: `make -s unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory`, `tier-precheck.py origin/lane/cloud-base-r188d`, and `tools/ai/preflight.sh` (with writable `HOME=/tmp/nelisp-cloud/home`). No known behavioral difference remains in the 765-file comparison.


## Final validation

- `make -s unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory`: pass.
- `python3 tools/ai/selfgate/tier-precheck.py origin/lane/cloud-base-r188d`: pass, no new pins required after regeneration.
- First preflight attempt failed because `$HOME` resolved to a read-only `/home/agent/.cache/nelisp`; reran with `HOME=/tmp/nelisp-cloud/home`, and all 12 preflight gates passed.
- Current result: 765 compared, 765 equal, 0 stable differences left. The one earlier timing-ratio failure passed on focused retry and full-sweep retry.
