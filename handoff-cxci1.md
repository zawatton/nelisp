# CXCI1 comparison handoff

## Current counts

- Current reader and dump: rebuilt from the checked out branch. `make standalone-reader NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1` passed; `build-nelisp-bootstrap` and a forced runtime-dump bake passed.
- Full GNU comparison baseline: 762 eligible rows compared, 727 equal, 35 left, 0 fixed at baseline. The 35 comprise 22 incomplete/error rows and 13 output mismatches.
- Fix 1, dynamic child environment: added `par-process-environment-dynamic` and updated `emacs-process--call-process-command` to apply the resolved dynamic environment on Linux when it differs from startup state. The new focused row passes 1/1. Related rows now pass: `par-subprocess` 117/117 and `par-process-spawn` 22/22. `par-process-environment` still differs only at its PWD-correction case; `par-startup` remains different. Two original failing rows are verified fixed; 33 baseline rows remain provisionally open pending a full post-fix sweep.
- GNU source check: `src/callproc.c` constructs child `envp` from `Vprocess_environment`, preserving first-wins entries and lone-name tombstones. The runtime fallback had only inherited the OS environment.

## Setup and tool notes

- The updated setup reused a stale `/tmp/nelisp-cloud`; after moving it aside, setup still omitted the anvil bin path and writable HOME. Setting `HOME=/tmp/nelisp-cloud/home` and adding `/tmp/nelisp-cloud/anvil.el/bin` to `PATH` made the anvil tools work. The tool index rebuilt for 1,547 files.
- Valgrind and libgccjit packages were fetched and unpacked under `/tmp/nelisp-cloud/local-packages`. GNU Emacs reports `native-comp-available-p` as nil, so installing libgccjit does not enable native compilation for this Emacs build.
- `anvil-affected origin/lane/cloud-base-r188d 'test/par-*.el'` reported one changed definition and zero affected tests; it missed the process environment behavior. The explicit comparison rows are the evidence.

## Next work

1. Commit and push the dynamic process environment fix and its small comparison row.
2. Re-run the full 762-row comparison after the fix and update counts.
3. Investigate the largest remaining group: native-comp rows that error because this GNU Emacs build lacks native compilation, then take the next output mismatch group. Do not delete, skip, or allow-fail those rows.
