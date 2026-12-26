# CXCI1 comparison handoff

## Current counts

- Dynamic full sweep: 764 rows, 759 equal, 5 left. Focused reruns: `par-file-names2` 419/419 equal after making its autosave case create a writable temporary default directory; `par-eval-closure-env` 0/1, the new minimal closure marker row. Combined evidence: 765 compared, 760 equal, 5 left; 2 runtime causes fixed and one test fixture portability issue fixed.
- Remaining differences: `par-dir-attrs`, `par-nested-env`, `par-nested-env2`, `par-startup`, and `par-eval-closure-env`. The last four concern closure environment capture; `par-dir-attrs` depends on filesystem order for a count-limited `directory-files` call.
- Runtime changes in `emacs-process--call-process-command`: child commands now receive dynamically bound `process-environment`, and child `PWD` is corrected for changed cwd. Focused rows pass: dynamic env 1/1, PWD 1/1, process environment 11/11, process spawn 22/22, subprocess 117/117.
- Native feature comparisons pass 42/42 invocations using `target/nelisp-dynamic` with its matching `build/nemacs-runtime-dynamic.dump`. `par-r5-identity` passes 4/4 when its child runtime uses that matching dump.
- Minimal closure example: `(progn (defvar nv-s1 1) (let ((o (eval '(lambda () (lambda () 1)) '(nv-s1 nv-ns1 t)))) (funcall o) (funcall o) (prin1 (aref o 2))))`. GNU prints `(nv-s1 nv-ns1 t)`; NeLisp prints `(nv-s1 nv-ns1)`. GNU `src/eval.c` `Feval` binds the explicit lexical alist and `funcall_lambda` reads the closure environment. NeLisp `nl_sf_lambda_w` captures through `nl_env_capture_lexical_filtered_w`; trace how explicit alists preserve their trailing `t` marker.
- `par-dir-attrs` still has a filesystem-order-sensitive first-three listing. GNU `src/dired.c` reads directory entries until COUNT, then sorts only when `NOSORT` is false. Decide how the test should verify the count without comparing machine-specific entry names; do not hardcode the observed local order.

## Setup and tool notes

- Ran the requested fetch, checkout, setup script, and sourced `/tmp/nelisp-cloud/env` in shells. Setup still printed an anvil no-answer warning; setting writable `HOME=/tmp/nelisp-cloud/home` and adding installed Anvil bin paths made commands work. `valgrind` was not on PATH, so no callgrind profile was run.
- GNU source check for process environment: `src/callproc.c` builds child `envp` from `Vprocess_environment`, preserving first-wins entries and lone-name tombstones.
- `par-file-names2` also mismatched under local GNU because `/test-home` is missing here. The comparison fixture now uses a temporary writable `default-directory`; it still checks the autosave filename pattern and passes on GNU and the dynamic runtime.
- Process ERT files ran 59 tests: 47 passed and 12 failed. The base branch produced the same 47/12 result. `anvil-ert-compare` reported 0 tests because the ERT source files were unchanged.

## Next work

1. Fix closure environment capture at the runtime owner, starting with the minimal `par-eval-closure-env` case. Add/re-run focused rows for `par-nested-env`, `par-nested-env2`, and `par-startup` after each source change.
2. Resolve `par-dir-attrs` as an order-independent comparison while keeping its count check meaningful.
3. Rerun the full dynamic census and update compared/equal/fixed/left counts after each completed cause.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-create`, `anvil-golden`, `anvil-rowdiff`, and `ert-run-distilled`.
- `nested-defun-read` prepends a source location line. Feeding the whole response to `nested-defun-replace` inserted the metadata line into Lisp; removed it and checked the definition. Patch `anvil-patch/0001-reject-metadata-prefix.patch` adds validation plus an ERT regression test; passed 1/1 on Anvil `develop`.
- Installed Anvil lacks `nested-defun-read`'s `out` parameter and the `anvil-ert-compare`/`anvil-hang` commands; the cloned `develop` tree has these. `anvil-affected` reported no tests for the process change because it ranks static direct/one-caller references; explicit comparison rows establish behavior. No patch filed for that expected limitation.
- No other Anvil patches written.
