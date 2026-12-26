# cxspeed3 handoff

## Progress

- Target primitives/groups: 38. Completed census functions: 11 / 39 (funcall, apply, closure call, condition-case, catch, throw, unwind-protect, dynamic binding, setq-default, symbol-value, run-hooks), with 30 shapes; remaining functions: 28. Measurements are local Callgrind Ir/call after empty-loop subtraction.
- Comparison rows exercised: 17; stable equal rows: 14; fixed rows: 0; 3 rows still differ (stale or host-specific file-name/time/hook cases). `par-file-names2` contains host-dependent `accounts` and auto-save outputs; loading the branch source into the older pack runtime also removes its three embedded-path divergences.
- New embedded substitution row: 11 / 11 output rows match GNU with current source loaded. Functions changed: 0; performance fixes: 0.
- The current-branch standalone build is running (log `/tmp/cxspeed3-build.log`). The table in `docs/speed/cxspeed3.md` is explicitly the prebuilt-runtime baseline; no after table yet.

## Callgrind evidence

Callgrind 3.24 is extracted under `/tmp/cxspeed3-valgrind`; use `VALGRIND_LIB=/tmp/cxspeed3-valgrind/usr/libexec/valgrind`. The prebuilt runtime call family is 3.76x to 6.41x slower across 0–6 args. Initial control-flow group: closure, dynamic binding, and symbol-value are faster; condition-case, catch/throw, unwind-protect, setq-default, and run-hooks are slower, with setq-default at 42.71x and run-hooks at 8.84x. A profile of the worst shape (funcall, 0 args) puts the highest exclusive counts in anonymous generated native code, `wf_bytecode_call`, and `wf_bytecode_call_leaf`; `nl_directcall_id` follows. This points to generic bytecode call dispatch. Current branch build and remeasurement come next. Highest priority after the build is a fresh profile of `setq-default`, then `run-hooks` and zero-argument `funcall`.

## Failed routes and workarounds

- `prim-callfloor-perf.py` expects an absolute GNU path; retry then failed before Callgrind was installed. Its expected per-GC `.cg.2` file is absent under Valgrind 3.24, so use the custom dump protocol.
- `prim-callfloor-isolated.py` initially hit container `setarch -R` denial. A `/tmp` wrapper strips only the unavailable ASLR toggle; Callgrind output is deterministic instruction count evidence.
- `callpath-perf-wall.py floors` expects absent `target/callpath-perf/study-queued/gnu-capped/functions.el` fixtures.
- A generated multi-case Lisp timing driver failed twice on unbalanced parentheses; the temporary driver was checked with `nested-parens-check` and call/control sweeps succeeded after correction.
- The manual per-function Callgrind detail helper timed out twice waiting for the runtime REPL readiness string; minimal case: write setup to the REPL pipe without flush. Full-process profiles and baseline subtraction supplied the group evidence instead.
- The file-path performance sweep timed out repeatedly at 20,000 iterations for `directory-files` and `locate-library`. It was stopped and is not counted as a complete census group; the next sweep is the bounded time/hash/collection group.

## Next

Wait for `target/nelisp-dynamic`, rerun the complete call/control tables and profiles on this branch. Continue the census with the time/hash/collection group while the build runs. Inspect the source owner before changing any function; prioritize measured `setq-default`, `run-hooks`, then `funcall` only after current-branch counters. If direct word dispatch needs a new design, record its expected O(argc) cost with arity/error/backtrace requirements, then take the next function.
