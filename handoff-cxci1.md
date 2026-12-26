# CXCI1 comparison handoff

## Current counts

- Current dynamic reader and matching dump: `target/nelisp-dynamic` and `build/nemacs-runtime-dynamic.dump`, built from this branch. The standard reader and dump were also rebuilt.
- Full dynamic GNU comparison: 764 rows compared, 759 equal, 5 left after rerunning `par-r5-identity` with the matching dynamic dump at the child runtime path. A new smallest closure sentinel row adds one compared, unequal case: combined evidence is 765 compared, 759 equal, 6 left; 2 runtime causes fixed. The new `par-eval-closure-env` row is 0/1 and isolates the missing lexical marker. Its minimal form is `(progn (defvar nv-s1 1) (let ((o (eval '(lambda () (lambda () 1)) '(nv-s1 nv-ns1 t)))) (funcall o) (funcall o) (prin1 (aref o 2))))`; GNU prints `(nv-s1 nv-ns1 t)`, runtime prints `(nv-s1 nv-ns1)`. Remaining rows: `par-dir-attrs`, `par-file-names2`, `par-nested-env`, `par-nested-env2`, and `par-startup`. The first two are environment/order-sensitive test cases; the latter three are runtime closure environment differences.
- Runtime fixes: 2 causes fixed in `emacs-process--call-process-command`: child processes now receive dynamic `process-environment`, and child `PWD` is corrected for a changed cwd. The five focused/related environment rows pass: dynamic env 1/1, PWD 1/1, process environment 11/11, process spawn 22/22, subprocess 117/117.
- Feature-complete native comparison: the 22 rows that failed with the static binary all pass with the dynamic binary and matching dump. Overall native-focused sets passed 42/42 invocations (26 + 14 + 2; some rows overlap). `par-r5-identity` passes 4/4 when its child uses the matching runtime dump; the default census pairing makes its child fail before the behavior is reached.
- GNU source check: `src/callproc.c` builds child `envp` from `Vprocess_environment`, preserving first-wins entries and lone-name tombstones. `src/dired.c` applies `directory-files` count while reading directory entries; the `par-dir-attrs` leftover has filesystem-order sensitivity and needs an order-independent test/fix before changing behavior.

## Next work

1. Fix the remaining five differences, starting with `par-file-names2` (`make-auto-save-file-name` fails under the runner's `/test-home` path). Minimize and inspect GNU source before editing the owner.
2. Resolve the two nested environment rows and `par-startup` at their closure/startup owners.
3. `par-file-names2` also mismatches when run locally with GNU: its test assumes `/test-home` exists and is writable, while this runner does not provide it. Decide whether the fixture should create its own HOME or the runner should provide `/test-home`; do not add a runtime fallback that GNU does not have.
4. `par-dir-attrs` count-limited `directory-files` consumes filesystem order before returning the requested count; GNU source confirms this. Decide how to retain count checking without comparing machine-specific names.
5. Fix the three remaining runtime closure environment differences at their capture/application owner. The smallest committed row `par-eval-closure-env` isolates the missing trailing `t`; GNU `src/eval.c` binds the explicit lexical alist directly in `Feval`, then `funcall_lambda` reads the closure environment. The runtime lambda special form uses `nl_env_capture_lexical_filtered_w`; trace how explicit `eval` alists retain the `t` marker. Then rerun focused comparisons and the census.

## Setup and tool notes

- The updated setup reused a stale `/tmp/nelisp-cloud`; after moving it aside, setup still omitted the anvil bin path and writable HOME. Setting `HOME=/tmp/nelisp-cloud/home` and adding `/tmp/nelisp-cloud/anvil.el/bin` to `PATH` made the anvil tools work. The tool index rebuilt for 1,547 files.
- Valgrind and libgccjit packages were fetched and unpacked under `/tmp/nelisp-cloud/local-packages`. GNU Emacs reports `native-comp-available-p` as nil, so installing libgccjit does not enable native compilation for this Emacs build.
- `anvil-affected origin/lane/cloud-base-r188d 'test/par-*.el'` reported one changed definition and zero affected tests; it missed the process environment behavior. The explicit comparison rows are the evidence.

## Next work

1. Commit and push the PWD correction and focused row.
2. Finish and summarize the refreshed full `par-*.el` census; the harness is long-running and some individual rows can take minutes.
3. Fix remaining output mismatch groups (currently prior census listed `par-dir-attrs`, `par-excursion`, `par-file-names2`, `par-json-floats`, `par-json-random`, `par-nested-env`, `par-nested-env2`, `par-startup`, `par-watcher-safe` and others). For each, minimize, inspect GNU source, fix owner, and add a row.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-create`, `anvil-golden`, `anvil-rowdiff`, and `run-par-dump-rows.py`. The dynamic comparison harness and focused golden checks helped expose the closure sentinel case.
- `nested-defun-read` prefixes returned source with a location line. Feeding the whole response to `nested-defun-replace` inserted that metadata as Lisp before the definition; it was removed and the source test rerun. Patch `anvil-patch/0001-reject-metadata-prefix.patch` adds validation and an ERT regression test. The test passes 1/1 on anvil `develop`.
- The installed Anvil does not expose `nested-defun-read`'s `out` parameter or the `anvil-ert-compare`/`anvil-hang` commands; the cloned `develop` tree has those CLI tools and its `nested-defun-read` handler supports `out`. `anvil-ert-compare` reported 0 tests because the ERT source files were unchanged.
- Process ERT files ran 59 tests: 47 passed and 12 failed. Running the same files from `origin/lane/cloud-base-r188d` produced the same 47/12 result, so those failures predate this branch.
- `anvil-affected` reported zero tests for the process change. That is static direct/one-caller ranking, so it cannot establish semantic coverage for a process behavior exercised indirectly; use explicit comparison rows as evidence. No patch filed for this expected limitation.
- Setup's anvil command initially returned no answer until writable `HOME` and the installed bin paths were set. `valgrind` was not on `PATH` after setup; no instruction-count profile was run.
- No other anvil patches written.
