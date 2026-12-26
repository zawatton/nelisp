# cxspeed3 handoff

## Progress

- Current-branch baseline coverage: 27 / 39 functions (11 call/control functions with 30 shapes; 16 time/collection/hash functions with 42 valid shapes). Remaining: 10 file/environment functions, `split-line`, and `read`. File results are only partial on the older runtime.
- Comparison rows exercised: 18; stable equal rows: 15; runtime functions fixed: 0; 3 rows still differ (stale or host-specific file-name/time/hook cases). `par-char-table-walk-reverse` now includes direct `char-table-range` valid and error shapes and matches 22 / 22 rows.
- New embedded substitution row: 11 / 11 output rows match GNU with current source loaded. Functions changed: 0; performance fixes: 0.
- The current-branch standalone build completed at `target/nelisp-dynamic`; its cold image is `target/nelisp-dynamic.cold`. The current-branch pre-fix table is in `docs/speed/cxspeed3.md`; the final after table is pending runtime fixes.

## Callgrind evidence

Callgrind 3.24 is extracted under `/tmp/cxspeed3-valgrind`; use `VALGRIND_LIB=/tmp/cxspeed3-valgrind/usr/libexec/valgrind`. The prebuilt runtime call family is 3.76x to 6.41x slower across 0–6 args. Initial control-flow group: closure, dynamic binding, and symbol-value are faster; condition-case, catch/throw, unwind-protect, setq-default, and run-hooks are slower, with setq-default at 42.71x and run-hooks at 8.84x. A profile of the worst shape (funcall, 0 args) puts the highest exclusive counts in anonymous generated native code, `wf_bytecode_call`, and `wf_bytecode_call_leaf`; `nl_directcall_id` follows. This points to generic bytecode call dispatch. Current branch build and remeasurement come next. Highest priority after the build is a fresh profile of `setq-default`, then `run-hooks` and zero-argument `funcall`.

## Failed routes and workarounds

- `prim-callfloor-perf.py` expects an absolute GNU path; retry then failed before Callgrind was installed. Its expected per-GC `.cg.2` file is absent under Valgrind 3.24, so use the custom dump protocol.
- `prim-callfloor-isolated.py` initially hit container `setarch -R` denial. A `/tmp` wrapper strips only the unavailable ASLR toggle; Callgrind output is deterministic instruction count evidence.
- `callpath-perf-wall.py floors` expects absent `target/callpath-perf/study-queued/gnu-capped/functions.el` fixtures.
- A generated multi-case Lisp timing driver failed twice on unbalanced parentheses; the temporary driver was checked with `nested-parens-check` and call/control sweeps succeeded after correction.
- The manual per-function Callgrind detail helper timed out twice waiting for the runtime REPL readiness string; minimal case: write setup to the REPL pipe without flush. Full-process profiles and baseline subtraction supplied the group evidence instead.
- The file-path performance sweep timed out repeatedly at 20,000 iterations for `directory-files` and `locate-library`; file/environment functions remain unmeasured on the current branch. The time/hash/collection group is now measured with empty baselines matched by iteration count. The `read` driver reads stdin instead of its buffer and is invalid; the multibyte `base64-encode-string` driver also needs an explicit conversion argument before its performance case can be counted.

## Next

Next: take the highest current ratio, `setq-default` (33.45x), and identify a semantics-safe default-cell fast path. Its current owner always allocates a (BOUNDP . VALUE) cell and updates the sidecar map; an O(1) shortcut needs a maintained per-symbol index of local bindings across buffers, with the index updated on local creation/removal and buffer death. Expected common non-local cost would be one index check plus native `set-default`, versus the current hash insert, cons, current-buffer lookup, local check, `set`, and swapped-in map update. After that, design a native owned-vector char-table lookup: measured char-table tables have tag 8 and decline the current tag-9 chartab entry; preserve parent/default/cache semantics and decline unsupported types. Then address the general call path (`funcall`/`apply` and primitive calls), whose profiles concentrate in AOT call body/resolution frames; a callsite cache must preserve redefinition, advice, arity, errors, and backtraces and cost O(argc) after a version check.
