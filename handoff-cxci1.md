# CXCI1 comparison handoff

## Current counts

- Dynamic full sweep baseline before these focused fixes: 764 rows, 759 equal, 5 left. Latest focused evidence is 60 printed rows: 55 equal, 5 left. Marker placement fixed `par-eval-closure-env` 1/1 and one `par-startup` row; `par-nested-env` is 17/17 and `par-r5-identity` is now 4/4 with the matching dynamic dump. `par-file-names2` and `par-dir-attrs` remain 419/419 and 208/208. These focused counts are separate from the earlier full sweep.
- Remaining closure differences: `par-nested-env2` (3 rows with extra names) and `par-startup` (2 rows where pair environments should reduce to `(t)`).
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

1. Fix the captured `t` marker order in `nl_sf_lambda_captured_w`/its append helper; current exact mismatch is GNU `(nv-s1 nv-ns1 t)` versus NeLisp `(t nv-s1 nv-ns1)`.
2. Correct remaining closure capture differences in `par-nested-env2` and `par-startup`, using frame-aware declaration filtering and rerunning all four focused rows.
3. Rerun the full dynamic census with the matching binary and dump; update compared/equal/fixed/left counts.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-create`, `anvil-golden`, `anvil-rowdiff`, and `ert-run-distilled`.
- `nested-defun-read` prepends a source location line. Feeding the whole response to `nested-defun-replace` inserted the metadata line into Lisp; removed it and checked the definition. Patch `anvil-patch/0001-reject-metadata-prefix.patch` adds validation plus an ERT regression test; passed 1/1 on Anvil `develop`.
- Installed Anvil lacks `nested-defun-read`'s `out` parameter and the `anvil-ert-compare`/`anvil-hang` commands; the cloned `develop` tree has these. `anvil-affected` reported no tests for the process change because it ranks static direct/one-caller references; explicit comparison rows establish behavior. No patch filed for that expected limitation.
- No other Anvil patches written.
- Current unfiltered local run with the matching dynamic dump completed 586 comparison files and 82,017 expected printed rows: 582 files matched, 4 files differed. The four files were the three recorded closure-environment groups plus `par-r5-identity`; its child runs need the matching dump configuration before treating those 4 child-exit rows as runtime differences. This run is a separate census from the earlier recorded 764-row baseline, so counts are not combined.
- Anvil source reads and replacements worked; loading the entire native-unit file did not replace the compiled `nl_sf_lambda_captured_w`, so native edits were checked only after pin regeneration, forced dynamic rebuild, and matching dump rebuild. The marker-head change passes the minimal closure row and `par-nested-env` 17/17. `par-r5-identity` selects the dynamic dump for `nelisp-dynamic` and passes 4/4. Two declaration-skip variants fixed B1/B3/B4 but regressed B2 and startup's `e bundle closure`; both were reverted. Two frame-filter candidates segfaulted during cold-image creation; the frame-binding-tag and empty-filter capture candidates built but changed none of the 5 remaining rows; both were reverted. Focused evidence remains 60 compared, 55 equal, 5 left. GNU source `cconv-make-interpreted-closure` confirms pair-bearing environments are trimmed to free vars, while symbol-only environments are preserved. Next: apply that distinction inside the native frame capture walk, then rerun the focused rows.
