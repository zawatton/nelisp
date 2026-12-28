# cxnet1 handoff

## State
- Comparison rows: 1; equal: 1; fixed: 0; left: 7 numbered requirements.
- Commit `ec7deb396` records the initial state and the failed item 1 test attempt.
- Setup from `origin/lane/cloud-base-r188d` completed. `valgrind` resolves on PATH, but bootstrap reported its `memcheck` tool cannot start.

## Tests and failures
- `par-cxnet1-wait`: GNU golden generated twice; runtime row matched. Confirms idle wait within 3 s with <=50 ms CPU, `JUST-THIS-ONE` defers another process, and later drain receives it.
- Item 1 binary echo draft failed twice under GNU Emacs and was removed. First failure was bad body framing; second hung. Next attempt should adapt `test/par-network-url.el`'s per-process filter.
- `par-cxnet1-listen` exposes a baseline mismatch: runtime `make-network-process :service t` fails (`PORT must be 0..65535, got t`) while GNU returns a port. Current source adapter translates `t` to port `0`; the prebuilt runtime is stale. A forced dynamic build is in progress to verify current source.

## anvil
- Used: defs-index-rebuild, file-read, file-create, nested-defun-read, nested-defun-replace, file-replace-string, defs-search, file-outline, nested-parens-check, anvil-golden.
- Failed/misled: nested-defun-list needs file + exact name; nested-defun-replace parameter is `new_form`; `anvil-log` is not installed as an `anvil-call` tool. Tool help for `anvil-golden` is available from the shell command.
- Patches written: none.

## Next
Finish and compare `par-cxnet1-listen` once the dynamic build completes, then continue with requirement 1 and build the test harness for requirements 1–6. Replace curl transport after tests establish its differences; finish speed work last.
