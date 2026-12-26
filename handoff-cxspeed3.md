# cxspeed3 handoff

## Progress

- Target primitives: 38 named functions/groups; reliable performance census: 0 / 38 measured; instruction counters unavailable (`perf` and `valgrind` are absent).
- Comparison rows exercised: 12; stable passing rows: 11; one existing broad file-name row is not a stable GNU fixture in this container (runtime account and auto-save path differ). New embedded-substitution row: 11 / 11 output lines match GNU when loading the branch's current `emacs-fileio-builtins.el` into the older prebuilt runtime.
- Functions changed: 0; performance fixes: 0; unresolved performance rows: 38. No before/after speed table yet.

## Compared rows

`par-call1` (85/85), `par-apply-bytecode` (2/2), `par-catch-throw-exit` (1/1), `par-expand-file-name` (64/64), `par-file-name-extension` (17/17), `par-file-attributes-expand` (2/2), `par-file-speed-full` (2/2), `par-file-speed-paths` (16/16), `par-file-speed2` (3/3), `par-expand-file-name-home` (1/1), and `par-substitute-in-file-name-embedded` (11/11 with current source loaded) pass. `par-file-names2` has unrelated host-dependent `accounts`/auto-save output and its old-runtime function differs from branch source; loading current source removes the three embedded-path differences.

## Failed tool routes

- `prim-callfloor-perf.py ... --gnu emacs` failed because it expects an absolute GNU executable path; retry with the absolute path failed because `valgrind` is missing. This harness cannot provide the allowed timed fallback.
- `prim-callfloor-isolated.py` is blocked because `setarch` cannot set personality in this container.
- `callpath-perf-wall.py floors` expects absent `target/callpath-perf/study-queued/gnu-capped/functions.el` fixtures.
- The first standalone byte-compiled call-group driver failed twice on unbalanced generated Lisp. Minimal example: generated `(defun cxs3-run ...` remains open; `nested-parens-check` locates the imbalance at line 48. This generated group is abandoned; next use a smaller per-function driver.

## Evidence and next

GNU's `src/fileio.c` `Fsubstitute_in_file_name` says embedded `/~`, `//`, and substituted absolute paths discard the preceding prefix. The current branch source already implements that behavior; the base pack's prebuilt runtime is stale. New row `test/par-substitute-in-file-name-embedded.el` covers short, long, multibyte, environment-shadow, unknown-variable, and wrong-type shapes.

Next build a standalone byte-compiled loop timing harness with empty-loop subtraction, census the 38 requested groups, then profile the worst ratio. Fix only from that profile, add parity rows, run the regressions, and record each commit/push.
