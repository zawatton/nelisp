# cxspeed3 handoff

## Progress

- Census progress: 38 / 39 functions measured (11 call/control, 16 time/collection/hash, all 10 file/environment, plus `read`); `split-line` is not implemented in the current runtime and cannot be timed there. The file/environment sweeps use matched empty baselines; all functions except `split-line` now have short/long/multibyte census rows.
- Comparison progress: 20 rows exercised, 17 equal; 2 runtime functions fixed; 37 / 39 functions remain without a performance fix. `par-file-name-extension-speed` matches GNU 21 / 21; three unrelated rows have known pre-existing or host-specific mismatches. `par-char-table-walk-reverse` matches 22 / 22 rows; `par-varref1-buffer-cell` matches 23 / 23, including direct `set-default` ordinary, unbound, local, watcher, and error cases.
- The embedded substitution comparison remains 11 / 11. `set-default` reuses its resolved symbol entry (10,168.1 to 10,070.1 Ir/call; GNU 304.0; 33.45x to 33.12x). `file-name-extension` now uses one suffix scan for long basenames (211,516.8 to 46,418.0 Ir/call; GNU 76,344.2; 2.77x to 0.61x); short and multibyte rows also improved.
- The current-branch standalone build completed at `target/nelisp-dynamic`; its cold image is `target/nelisp-dynamic.cold`. The current-branch pre-fix table is in `docs/speed/cxspeed3.md`; the final after table is pending runtime fixes.

## Callgrind evidence

Callgrind 3.24 is extracted under `/tmp/cxspeed3-valgrind`; use `VALGRIND_LIB=/tmp/cxspeed3-valgrind/usr/libexec/valgrind`. Current branch call/control rows are remeasured against the rebuilt image. Current worst ratios before fixes: `setq-default` 33.45x, `char-table-range` 26.44x, `format-time-string` 6.48x, `run-hooks` 6.13x, and `funcall` 0 args 4.50x. The `set-default` change reduced its row by 0.96%; no other call/control row rose by more than 0.3% in the paired rerun. Its inclusive profile path is `m5_fx_callout_resolve`, `nc_call`, `nc_run`.

## Failed routes and workarounds

- `prim-callfloor-perf.py` expects an absolute GNU path; retry then failed before Callgrind was installed. Its expected per-GC `.cg.2` file is absent under Valgrind 3.24, so use the custom dump protocol.
- `prim-callfloor-isolated.py` initially hit container `setarch -R` denial. A `/tmp` wrapper strips only the unavailable ASLR toggle; Callgrind output is deterministic instruction count evidence.
- `callpath-perf-wall.py floors` expects absent `target/callpath-perf/study-queued/gnu-capped/functions.el` fixtures.
- A generated multi-case Lisp timing driver failed twice on unbalanced parentheses; the temporary driver was checked with `nested-parens-check` and call/control sweeps succeeded after correction.
- The manual per-function Callgrind detail helper timed out twice waiting for the runtime REPL readiness string; minimal case: write setup to the REPL pipe without flush. Full-process profiles and baseline subtraction supplied the group evidence instead.
- The file-path performance sweep timed out repeatedly at 20,000 iterations for `directory-files` and `locate-library`; file/environment functions remain unmeasured on the current branch. The time/hash/collection group is now measured with empty baselines matched by iteration count. The `read` driver was corrected to pass an explicit buffer stream and is now measured. `base64-encode-string` rejects a multibyte Lisp string on both sides; its valid multibyte-text shape preconverts to UTF-8 bytes and passes `NO-LINE-BREAK=t`, with matching output.

## Next

Measured designs still open:

- `setq-default` is 33.12x after reusing its resolved entry. A broad default-cell leaf needs an O(1) local-binding index that stays correct for aliasing, watchers, constants, dynamic binding, localized defaults, buffer creation/destruction. Expected common cost: one index check and direct default write, instead of hash/cons/local lookup/map update.
- `char-table-range` is 26.44x (ASCII/long) and 24.59x (multibyte). Lisp helper bypass had no effect; generic `aref` raised matched-loop cost from about 6,835 to 71,756 Ir/call. A tag-8 native topology read needs one shape/tag check plus bounded topology loads; preserve cache, parent/default, Unicode decompression, mutation, and errors.
- `locate-library` remains the next file/environment target at 44.80x (subr) and 44.78x (files). Replacing its Lisp candidate loop with `locate-file-internal` was semantically checked, but matched-loop Callgrind totals only moved from 1,398,740,595 to 1,398,488,185 Ir (same 100-call driver; startup included), so it is not a meaningful fix. The wrapper still pays interpreter/callout dispatch per lookup. Design needed: a native `locate-library` leaf that reads the current `load-path`, suffix settings, and optional path on each call, then performs candidate checks in native code; expected work O(directory count × suffix count) filesystem probes with no per-candidate Lisp dispatch. Preserve exact suffix order, byte-code exclusion, handlers, errors, and interactive messages. `par-locate-library-speed` adds long, multibyte, missing, and type-error comparisons (GNU/runtime output equal).
- `format-time-string` is 6.48x long / 6.36x short. Its profile is dominated by `m5_fx_builtin_name`, `nl_symcell_entry`, and `nl_string_read64`. The current plan cache still pays format-copy and repeated interpreter calls; a native formatter needs a plan ABI with safe invalidation and exact timezone/locale/property/error semantics. Expected cost: O(format length + directive count) native operations, with no per-directive Lisp dispatch.
- `run-hooks` is 6.13x. Nil shortcut had no effect; a one-hook branch raised matched-loop cost from 3,691 to 9,430 Ir/call. A native leaf should iterate arguments directly and preserve bound/default lookup, local/global `t`, mutation during execution, redefinition, and errors; expected cost is GNU-like O(hooks + callbacks) after one entry dispatch.
- `aref` is 5.42x short/long; `aset` is 4.97x. Both existing vector entries already accept the benchmarked tag-8 vector. Profiles show `nl_directcall_invoke_id`, then watch/entry resolution frames. A version-checked callsite target cache should remove repeated direct-call resolution and leave O(argc) argument work, preserving redefinition, advice, arity, errors, and backtraces.
- Generic `funcall` / `apply` (0-6 args), `catch` / `throw`, and unwind/control paths share the same `nl_directcall_invoke_id` / interpreter overhead. A callsite cache must be designed once and validated across the full arity/error matrix before reuse.

`read` is measured with explicit buffer streams and matched setup loops: GNU/runtime outputs agree for short, long, and multibyte expressions. `split-line` is missing in the current runtime (`fboundp` nil); GNU simple.el costs are 70,847 / 75,224 / 77,752 Ir/call for short / long / multibyte lines. Implementing it needs a runtime owner and a semantic comparison row before its cost can be compared.
