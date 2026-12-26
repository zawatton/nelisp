# cxspeed3 handoff

## Progress

- Target primitives: 38 named functions/groups; full census: 0 / 38 measured; instruction counts unavailable (`perf` and `valgrind` are absent).
- Parity rows exercised: 6; matching: 6; failures: 0; functions fixed: 0; unresolved performance rows: 38.
- GNU/runtime performance table and regression sweep: not yet produced.

## Measured parity rows

`par-call1` (85/85), `par-apply-bytecode` (2/2), `par-catch-throw-exit` (1/1), `par-expand-file-name` (64/64), `par-file-name-extension` (17/17), and `par-file-attributes-expand` (2/2) all match GNU on the prebuilt runtime.

## Failed attempts

- `prim-callfloor-perf.py ... --gnu emacs`: failed because the driver resolves `emacs` as a relative path. Minimal case: the driver expects an absolute GNU executable path.
- Retrying with `/home/agent/.nelisp-cloud/bin/emacs` failed because it invokes missing `valgrind`. This harness cannot provide the requested user-time fallback.

## Next

Build a standalone byte-compiled loop timer with empty-loop subtraction and GNU/runtime output validation, then census the first call/control-flow group. For the worst ratio, obtain an instruction profile (install/use an available profiler if permitted), read GNU source, and inspect the runtime owner before changing code. Add a comparison row for each change, run it, commit, and push.
