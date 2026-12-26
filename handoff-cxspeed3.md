# cxspeed3 handoff

## Progress

- Current-branch baseline coverage: 27 / 39 functions (11 call/control functions with 30 shapes; 16 time/collection/hash functions with 42 valid shapes). Remaining: 10 file/environment functions, `split-line`, and `read`. File results are only partial on the older runtime.
- Comparison rows exercised: 19; stable equal rows: 16; runtime optimizations: 1; 3 rows still differ (stale or host-specific file-name/time/hook cases). `par-char-table-walk-reverse` matches 22 / 22 rows; `par-varref1-buffer-cell` matches 23 / 23, including direct `set-default` ordinary, unbound, local, watcher, and error cases.
- The embedded substitution comparison remains 11 / 11. The native `set-default` path reuses its already-resolved symbol entry; current runtime cost fell from 10,168.1 to 10,070.1 Ir/call (GNU 304.0; 33.45x to 33.12x).
- The current-branch standalone build completed at `target/nelisp-dynamic`; its cold image is `target/nelisp-dynamic.cold`. The current-branch pre-fix table is in `docs/speed/cxspeed3.md`; the final after table is pending runtime fixes.

## Callgrind evidence

Callgrind 3.24 is extracted under `/tmp/cxspeed3-valgrind`; use `VALGRIND_LIB=/tmp/cxspeed3-valgrind/usr/libexec/valgrind`. Current branch call/control rows are remeasured against the rebuilt image. Current worst ratios before fixes: `setq-default` 33.45x, `char-table-range` 26.44x, `format-time-string` 6.48x, `run-hooks` 6.13x, and `funcall` 0 args 4.50x. The `set-default` change reduced its row by 0.96%; no other call/control row rose by more than 0.3% in the paired rerun. Its inclusive profile path is `m5_fx_callout_resolve`, `nc_call`, `nc_run`.

## Failed routes and workarounds

- `prim-callfloor-perf.py` expects an absolute GNU path; retry then failed before Callgrind was installed. Its expected per-GC `.cg.2` file is absent under Valgrind 3.24, so use the custom dump protocol.
- `prim-callfloor-isolated.py` initially hit container `setarch -R` denial. A `/tmp` wrapper strips only the unavailable ASLR toggle; Callgrind output is deterministic instruction count evidence.
- `callpath-perf-wall.py floors` expects absent `target/callpath-perf/study-queued/gnu-capped/functions.el` fixtures.
- A generated multi-case Lisp timing driver failed twice on unbalanced parentheses; the temporary driver was checked with `nested-parens-check` and call/control sweeps succeeded after correction.
- The manual per-function Callgrind detail helper timed out twice waiting for the runtime REPL readiness string; minimal case: write setup to the REPL pipe without flush. Full-process profiles and baseline subtraction supplied the group evidence instead.
- The file-path performance sweep timed out repeatedly at 20,000 iterations for `directory-files` and `locate-library`; file/environment functions remain unmeasured on the current branch. The time/hash/collection group is now measured with empty baselines matched by iteration count. The `read` driver reads stdin instead of its buffer and is invalid; the multibyte `base64-encode-string` driver also needs an explicit conversion argument before its performance case can be counted.

## Next

`char-table-range` remains 26.44x (ASCII/long) and 24.59x (multibyte). The Lisp attempts did not yield an improvement: helper bypass had no effect and routing owned vectors through generic `aref` raised matched-loop cost from about 6,835 to 71,756 Ir/call; both were reverted. A tag-8 native topology read needs one shape/tag check plus bounded topology loads, and must preserve cache, parent/default, Unicode decompression, mutation visibility, and errors.

`run-hooks` remains 6.13x. The nil-value shortcut was ineffective; a one-hook branch raised matched-loop cost from 3,691 to 9,430 Ir/call and was reverted. A native leaf should iterate the hook argument list without `run-hooks` rest-list bytecode, while retaining bound/default value lookup, local/global `t` handling, redefinition, mutation during execution, and errors. Next, profile `format-time-string` (6.48x); skipping its format-string copy only for property-free strings fixed the property row but changed the wrong-arity error representation in the comparison, so that attempt was reverted.
