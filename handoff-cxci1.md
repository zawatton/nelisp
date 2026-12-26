# CXCI1 comparison handoff

## Current counts

- Current reader and dump: rebuilt from the checked out branch. `make standalone-reader NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1` passed; `build-nelisp-bootstrap` and a forced runtime-dump bake passed.
- Full GNU comparison baseline: 762 eligible rows compared, 727 equal, 35 left, 0 fixed at baseline. The 35 comprise 22 incomplete/error rows and 13 output mismatches.
- Fix 1, dynamic child environment: added `par-process-environment-dynamic`; the focused row passes 1/1. `par-subprocess` passes 117/117 and `par-process-spawn` 22/22.
- Fix 2, child PWD correction: `emacs-process--call-process-command` now passes `cwd` to `emacs-process-posix--resolved-environment` and applies the wrapper when child cwd differs from startup PWD. New `par-process-environment-pwd` passes 1/1; `par-process-environment` passes 11/11, `par-process-spawn` 22/22, and `par-subprocess` 117/117. The two original fixed rows plus environment behavior are now verified; the whole 762-row census is still being refreshed.
- Native comparison group: rebuilt `target/nelisp-dynamic` and a matching `build/nemacs-runtime-dynamic.dump`; 26 eligible native-comp/FFI rows pass 26/26. The previous apparent failures were caused by pairing a dynamic executable with a stale static runtime dump.
- GNU source check: `src/callproc.c` constructs child `envp` from `Vprocess_environment`, preserving first-wins entries and lone-name tombstones. The runtime fallback had only inherited the OS environment.

## Setup and tool notes

- The updated setup reused a stale `/tmp/nelisp-cloud`; after moving it aside, setup still omitted the anvil bin path and writable HOME. Setting `HOME=/tmp/nelisp-cloud/home` and adding `/tmp/nelisp-cloud/anvil.el/bin` to `PATH` made the anvil tools work. The tool index rebuilt for 1,547 files.
- Valgrind and libgccjit packages were fetched and unpacked under `/tmp/nelisp-cloud/local-packages`. GNU Emacs reports `native-comp-available-p` as nil, so installing libgccjit does not enable native compilation for this Emacs build.
- `anvil-affected origin/lane/cloud-base-r188d 'test/par-*.el'` reported one changed definition and zero affected tests; it missed the process environment behavior. The explicit comparison rows are the evidence.

## Next work

1. Commit and push the PWD correction and focused row.
2. Finish and summarize the refreshed full `par-*.el` census; the harness is long-running and some individual rows can take minutes.
3. Fix remaining output mismatch groups (currently prior census listed `par-dir-attrs`, `par-excursion`, `par-file-names2`, `par-json-floats`, `par-json-random`, `par-nested-env`, `par-nested-env2`, `par-startup`, `par-watcher-safe` and others). For each, minimize, inspect GNU source, fix owner, and add a row.
