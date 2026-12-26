# CXCI1 comparison handoff

## Current counts

- Previous full census: 765 rows, 763 matched; two files had 5 differing rows. Latest focused run: 55 rows checked, 52 matched, 3 remain. The two `par-startup` rows now match (26/26); `par-nested-env2` is 9/12; `par-nested-env` is 17/17 and `par-r5-identity` is 4/4.
- Remaining closure differences: `par-nested-env2` B1/B3/B4 still retain unused names; 3 differing rows remain in that file. The two `par-startup` empty-filter rows were fixed.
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
2. Filter unused local declarations only for frames whose lexical pair bindings put GNU on the trimming path; preserve all symbol-only declarations. Recheck the existing 55 focused rows, then rerun the full 765-row sweep.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-create`, `anvil-golden`, `anvil-rowdiff`, and `ert-run-distilled`. `nested-defun-read` could not read the one-line quoted native unit at `lisp/nelisp-cc-evalport-env-leaves-frame.el:40`; patch `anvil-patch/0002-nested-read-one-line-quoted.patch` removes the line anchor from its expression matcher and adds an ERT regression test. The test passed 1/1 in `/tmp/anvil-cxci1-patch`. During the current setup, `anvil-call` repeatedly returned no answer with `Wrong type argument: sqlitep, nil`; `anvil` tools remain unavailable in this checkout.
- `nested-defun-read` prepends a source location line. Feeding the whole response to `nested-defun-replace` inserted the metadata line into Lisp; removed it and checked the definition. Patch `anvil-patch/0001-reject-metadata-prefix.patch` adds validation plus an ERT regression test; passed 1/1 on Anvil `develop`.
- Installed Anvil lacks `nested-defun-read`'s `out` parameter and the `anvil-ert-compare`/`anvil-hang` commands; the cloned `develop` tree has these. `anvil-affected` reported no tests for the process change because it ranks static direct/one-caller references; explicit comparison rows establish behavior. No patch filed for that expected limitation.
- No other Anvil patches written.
- Current unfiltered local run with the matching dynamic dump completed 586 comparison files and 82,017 expected printed rows: 582 files matched, 4 files differed. The four files were the three recorded closure-environment groups plus `par-r5-identity`; its child runs need the matching dump configuration before treating those 4 child-exit rows as runtime differences. This run is a separate census from the earlier recorded 764-row baseline, so counts are not combined.
- Latest experiments: a first native local-name intersection over-filtered symbol-only environments (par-nested-env 0/17 and regressions in nested-env2) and was reverted. A narrower empty-bindings check now detects lexical pairs rather than any frame binding; with empty free-variable filter it returns the canonical `(t)` closure env. This built, and focused rows pass for `par-startup` 26/26, `par-nested-env` 17/17, and `par-r5-identity` 4/4; `par-nested-env2` remains 9/12. GNU `cconv.el` lines 933-973 confirms that a null lexical-variable set skips trimming, while lexical pairs invoke `cconv-fv` and `(or newenv '(t))`. Current runtime diff is the lexical-pair detector in `lisp/nelisp-cc-frame-stack-find.el` plus that branch in the standalone closure capture source.
