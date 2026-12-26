# CXCI1 comparison handoff

## Current counts

- Counts: compared 765, equal 763, fixed 0 in this turn, left 5. The matching-binary full sweep has 2 differing files (`par-nested-env2`, `par-startup`); their 5 differing rows are B1/B3/B4 and the two `g env raw ...` rows. `par-nested-env` is 17/17 and `par-r5-identity` 4/4. `par-file-names2` and `par-dir-attrs` remain 419/419 and 208/208.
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

1. Trace actual filter contents and frame slot 0 for `st-view '(lambda () 1)` and compare them with GNU's `cconv-make-interpreted-closure` free-variable set.
2. Make the smallest native capture change that drops unused pair bindings while preserving local declarations; rerun the 2 focused files (38 printed rows) and then all 765 rows.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-create`, `anvil-golden`, `anvil-rowdiff`, and `ert-run-distilled`. `nested-defun-read` could not read the one-line quoted native unit at `lisp/nelisp-cc-evalport-env-leaves-frame.el:40`; patch `anvil-patch/0002-nested-read-one-line-quoted.patch` removes the line anchor from its expression matcher and adds an ERT regression test. The test passed 1/1 in `/tmp/anvil-cxci1-patch`. During the current setup, `anvil-call` repeatedly returned no answer with `Wrong type argument: sqlitep, nil`; `anvil` tools remain unavailable in this checkout.
- `nested-defun-read` prepends a source location line. Feeding the whole response to `nested-defun-replace` inserted the metadata line into Lisp; removed it and checked the definition. Patch `anvil-patch/0001-reject-metadata-prefix.patch` adds validation plus an ERT regression test; passed 1/1 on Anvil `develop`.
- Installed Anvil lacks `nested-defun-read`'s `out` parameter and the `anvil-ert-compare`/`anvil-hang` commands; the cloned `develop` tree has these. `anvil-affected` reported no tests for the process change because it ranks static direct/one-caller references; explicit comparison rows establish behavior. No patch filed for that expected limitation.
- No other Anvil patches written.
- Current unfiltered local run with the matching dynamic dump completed 586 comparison files and 82,017 expected printed rows: 582 files matched, 4 files differed. The four files were the three recorded closure-environment groups plus `par-r5-identity`; its child runs need the matching dump configuration before treating those 4 child-exit rows as runtime differences. This run is a separate census from the earlier recorded 764-row baseline, so counts are not combined.
- Latest full baseline sweep: 765 rows, 763 match; 2 files and 5 rows differ. Several native local-declaration filter variants were tested and reverted. Filtering every declaration broke runtime dump baking with `(void-variable cl--loop-conditions)`; per-frame variants built and baked but did not fix the target rows. A provenance-bit candidate was rebuilt successfully and the focused comparison reproduced all 5 original mismatches (the added `g empty filter` row also mismatched, so 6 of 56 focused rows differed); it was reverted. The latest matching dump showed `par-nested-env` 17/17, `par-nested-env2` 9/12, and `par-startup` 24/27; no behavior fix was retained. Current runtime and tests are restored to baseline. Next: inspect the filter produced from `args` and trace the exact frame/slot source for GNU’s `(t)` closure env in `st-view '(lambda () 1)`.
