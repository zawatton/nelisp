# CXCI1 comparison handoff

## Current counts

- Dynamic full sweep baseline: 764 rows, 759 equal, 5 left. Focused reruns now pass `par-file-names2` 419/419 after making its autosave case use a writable temporary default directory, and `par-dir-attrs` 208/208 after changing count-limited rows to assert count plus membership, not filesystem order. `par-eval-closure-env` remains 0/1. Combined evidence: 765 compared, 761 equal, 4 left; 2 runtime causes fixed and 2 test fixture portability issues fixed.
- Remaining differences: `par-nested-env`, `par-nested-env2`, `par-startup`, and `par-eval-closure-env`; all concern closure environment capture.
- Runtime changes in `emacs-process--call-process-command`: child commands now receive dynamically bound `process-environment`, and child `PWD` is corrected for changed cwd. Focused rows pass: dynamic env 1/1, PWD 1/1, process environment 11/11, process spawn 22/22, subprocess 117/117.
- Native feature comparisons pass 42/42 invocations using `target/nelisp-dynamic` with its matching `build/nemacs-runtime-dynamic.dump`. `par-r5-identity` passes 4/4 when its child runtime uses that matching dump.
- Minimal closure example: `(progn (defvar nv-s1 1) (let ((o (eval '(lambda () (lambda () 1)) '(nv-s1 nv-ns1 t)))) (funcall o) (funcall o) (prin1 (aref o 2))))`. GNU prints `(nv-s1 nv-ns1 t)`; NeLisp prints `(nv-s1 nv-ns1)`. GNU `src/eval.c` `Feval` binds the explicit lexical alist and `funcall_lambda` reads the closure environment. NeLisp `nl_sf_lambda_w` captures through `nl_env_capture_lexical_filtered_w`; trace how explicit alists preserve their trailing `t` marker.
- `par-dir-attrs` count checks now assert exact returned count and that each returned name belongs to the full listing; GNU `src/dired.c` reads directory entries until COUNT, then sorts only when `NOSORT` is false.

## Setup and tool notes

- Ran the requested fetch, checkout, setup script, and sourced `/tmp/nelisp-cloud/env` in shells. Setup still printed an anvil no-answer warning; setting writable `HOME=/tmp/nelisp-cloud/home` and adding installed Anvil bin paths made commands work. `valgrind` was not on PATH, so no callgrind profile was run.
- GNU source check for process environment: `src/callproc.c` builds child `envp` from `Vprocess_environment`, preserving first-wins entries and lone-name tombstones.
- `par-file-names2` mismatched under local GNU because `/test-home` is missing here. Its fixture now uses a temporary writable `default-directory`; it still checks the autosave filename pattern and passes on GNU and the dynamic runtime.
- Process ERT files ran 59 tests: 47 passed and 12 failed. The base branch produced the same 47/12 result. `anvil-ert-compare` reported 0 tests because the ERT source files were unchanged.

## Next work

1. Fix closure environment capture at the runtime owner, starting with the minimal `par-eval-closure-env` case. Add/re-run focused rows for `par-nested-env`, `par-nested-env2`, and `par-startup` after each source change.
2. Rerun the full dynamic census after closure fixes and update compared/equal/fixed/left counts.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-create`, `anvil-golden`, `anvil-rowdiff`, and `ert-run-distilled`.
- `nested-defun-read` prepends a source location line. Feeding the whole response to `nested-defun-replace` inserted the metadata line into Lisp; removed it and checked the definition. Patch `anvil-patch/0001-reject-metadata-prefix.patch` adds validation plus an ERT regression test; passed 1/1 on Anvil `develop`.
- Installed Anvil lacks `nested-defun-read`'s `out` parameter and the `anvil-ert-compare`/`anvil-hang` commands; the cloned `develop` tree has these. `anvil-affected` reported no tests for the process change because it ranks static direct/one-caller references; explicit comparison rows establish behavior. No patch filed for that expected limitation.
- No other Anvil patches written.
- Current unfiltered local run with the matching dynamic dump completed 586 comparison files and 82,017 expected printed rows: 582 files matched, 4 files differed. The four files were the three recorded closure-environment groups plus `par-r5-identity`; its child runs need the matching dump configuration before treating those 4 child-exit rows as runtime differences. This run is a separate census from the earlier recorded 764-row baseline, so counts are not combined.
- Two attempts to apply a candidate closure marker change by loading the native-unit source did not affect behavior; an override probe showed `nl_sf_lambda_captured_w` is not replaced by loading that unit file. No source change remains. Next step: fix the explicit lexical environment capture in the owning native unit, regenerate native pins, rebuild the dynamic runtime and matching dump, then rerun the focused closure rows.
