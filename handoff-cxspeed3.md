# cxspeed3 handoff

## Progress

- Target primitives/groups: 38. Completed census groups: 2 / 38 (`funcall` and `apply`), with 14 arity shapes; remaining groups: 36. Measurements are local Callgrind Ir/call after empty-loop subtraction.
- Comparison rows exercised: 12; 11 stable rows pass. `par-file-names2` contains host-dependent `accounts` and auto-save outputs; loading the branch source into the older pack runtime also removes its three embedded-path divergences.
- New embedded substitution row: 11 / 11 output rows match GNU with current source loaded. Functions changed: 0; performance fixes: 0.
- The current-branch standalone build is running (log `/tmp/cxspeed3-build.log`). The table in `docs/speed/cxspeed3.md` is explicitly the prebuilt-runtime baseline; no after table yet.

## Callgrind evidence

Callgrind 3.24 is extracted under `/tmp/cxspeed3-valgrind`; use `VALGRIND_LIB=/tmp/cxspeed3-valgrind/usr/libexec/valgrind`. The prebuilt runtime call family is 3.76x to 6.41x slower across 0–6 args. A profile of the worst shape (funcall, 0 args) puts the highest exclusive counts in anonymous generated native code, `wf_bytecode_call`, and `wf_bytecode_call_leaf`; `nl_directcall_id` follows. This points to generic bytecode call dispatch. Current branch build and remeasurement come next.

## Failed routes and workarounds

- `prim-callfloor-perf.py` expects an absolute GNU path; retry then failed before Callgrind was installed. Its expected per-GC `.cg.2` file is absent under Valgrind 3.24, so use the custom dump protocol.
- `prim-callfloor-isolated.py` initially hit container `setarch -R` denial. A `/tmp` wrapper strips only the unavailable ASLR toggle; Callgrind output is deterministic instruction count evidence.
- `callpath-perf-wall.py floors` expects absent `target/callpath-perf/study-queued/gnu-capped/functions.el` fixtures.
- A generated multi-case Lisp timing driver failed twice on unbalanced parentheses; the temporary driver was checked with `nested-parens-check` and the call arity sweep now succeeds.

## Next

Wait for `target/nelisp-dynamic`, rerun all 14 shapes and profile the worst shape on this branch. Inspect the source owner before changing call dispatch. If direct word dispatch needs a new design, record the expected O(argc) cost with arity/error/backtrace requirements, then move to closures and condition/catch/unwind.
