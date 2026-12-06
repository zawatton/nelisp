# E0 execution tiers on r58

The core benchmark at `ae28e3085` forces a second load of six libraries into an already baked runtime. It measures the cost of redefining core Lisp and running its dependent workloads. The source and bytecode reload medians in that run were 16.03 s and 5.76 s. The seven-library package cohort took 11.93 s from source and 8.28 s from bytecode. The steady-state control for the core reload uses the same baked runtime with no forced reload. [Original per-file samples](load-tier-e0-r58.tsv)

## Reload and steady state

| NeLisp r58, three-run wall medians | Reload | Macroexpand | Org fontification |
|---|---:|---:|---:|
| Untouched baked runtime | — | 290 ms | 757 ms |
| Source reload | 9,777 ms | 1,579 ms | 1,095 ms |
| Bytecode reload | 3,611 ms | 1,549 ms | 1,148 ms |
| Source with pass-through hook | 13,001 ms | 1,759 ms | 1,473 ms |
| Bytecode with pass-through hook | 4,383 ms | 994 ms | 1,076 ms |
| Source with cell-preserving hook | 16,373 ms | 1,852 ms | 1,571 ms |
| Bytecode with cell-preserving hook | 5,023 ms | 1,181 ms | 1,438 ms |

Macroexpansion is 932 calls after one warm-up pass. Org fontification is five full passes over a 30-heading buffer after warm-up. [Individual timings](load-tier-e0-r58-followup.tsv)

Each batch process began after `nemacs-runtime-dump-reinit` with an unrelated working directory and a clean HOME outside TMPDIR. Ordinary dependency lookup respected the same suffix policy in the reload cases.

| Instrumented load median | Source | GNU-built bytecode |
|---|---:|---:|
| Total | 12,214 ms | 4,686 ms |
| Reader and read fallback | 260 ms | 1,511 ms |
| Source evaluation, including expansion | 10,716 ms | — |
| Remaining, including joined compiled evaluation where applicable | 1,257 ms | 3,175 ms |
| 11 direct pin writes inside the load | 0.241 ms | 0.222 ms |

The wall probes are diagnostic. Reader timings cover the named reader calls. Source evaluation covers 1,010 per-form evaluator entries plus the hybrid source entry. The compiled reader sample contains 319 calls and one slow fallback in `cl-macs.elc`. The wrapped compiled evaluator did not intercept the baked direct call path, so the compiled residual includes evaluation. The residual also includes file I/O, decoding, scans, rewrites, loop work and bookkeeping. Definition writes and their synchronous notifications are already part of evaluation. Later misses and recompilation are charged to wherever they occur.

| Unmodified reload profile | Source | Bytecode |
|---|---:|---:|
| Total Ir, Callgrind | 28.902B | 12.687B |
| Native reader entry, inclusive Ir | 428.85M | 37.96M |
| All wrapped `fset` calls, count | 758 | 755 |
| All wrapped `fset` calls, inclusive Ir | 763.85M | 640.01M |
| Raw `nl_apply_do_fset_w`, count | 789 | 788 |
| Raw `nl_apply_do_fset_w`, inclusive Ir | 3.27M | 3.27M |
| Prepared-record lookup, inclusive Ir | 183.96M | 83.08M |

The raw setter accounted for 0.011% and 0.026% of the source and compiled reload profiles. The wrapped setter also runs macro checks and retry hooks. Its inclusive profile covers pinned and unpinned traffic through that wrapper and overlaps the raw setter. Prepared-record lookup includes hits and misses across the whole load. These aggregate counters cannot assign the downstream cache refill cost to eleven individual pin writes. [Definition and retirement hooks](../scripts/nelisp-stdlib-prelude.el#L34446) · [Function-cell store and epochs](../scripts/nelisp-standalone-build.el#L7512)

Both ordinary reloads replaced **11** pinned function cells and lost **18 more** native rows whose function cells stayed identical. A diagnostic hook that returned the original function for those 11 publications kept the cells, yet finished with **22 pins lacking native rows**. The hook invoked the normal definition and retirement machinery for other definitions and did not model a production guard.

A separate trace found pinned-body retirement during the `subr` reload when `lambda`, `when`, `unless` and `save-match-data` were republished. Direct pinned retirement in that trace took 0.205 ms from source and 0.229 ms from bytecode, inside the larger macro-check intervals of 620 ms and 639 ms. The latter sum observed macro checks and their nested work. The pin-write clock, the retirement clock and the Callgrind aggregates are different views of the same load. Cache repair and later execution can run outside those clocks.

## Native artifact coverage

The audit lists all 13 libraries. For `subr`, `cl-lib`, `cl-macs`, `custom`, `subr-x`, `rx`, `calendar`, `ibuffer`, `package`, `python`, `vc` and `org`, GNU emitted an `.eln`. Each exact SHA-256 is absent from r58's genuine-artifact allowlist and has no proven migration receipt. The GNU compilation of `org-agenda` exceeded the 480-second timeout and produced no artifact. NeLisp therefore has no timings for these native tiers. The current genuine list proves one globally published identity and five isolated scalar artifacts. The migration lane admits verified self-emitter shapes for constant, identity and expression. Neither proof covers a whole library in this cohort. [Artifact-by-artifact audit](load-tier-e0-r58-artifacts.tsv) · [Coverage decision](../lisp/nelisp-eln-switchover.el#L137)

## E1 and E2

**E1** should stage vendor bytecode after its prerequisites. An in-place switch fails at the early `cl-lib.elc` call to `custom-declare-variable`. Switching just `subr-x` and `rx` booted but demoted six `rx` pins. The baseline and trial ready-dump launch medians were 77 ms and 65 ms. Their replay bakes ran under different host contention, so those bakes provide no controlled boot-budget delta. Baseline retained all 148 native providers and matched 259 of 271 GNU goldens after retries, with six differences and six timeouts. GNU reproduced 13 bytecode outputs, while NeLisp emitted 12 and matched GNU only for `cl-lib.elc`. Resolve compiler parity and measure cold cache creation separately before turning on user auto-compilation.

Have the build or compiler emit a trusted definition receipt binding the source hash, logical provider, definition identity and artifact hash. Validate it once per artifact and give the load a verified receipt token. At `defalias`/`fset` publication, check the current load token against the pin's receipt before the function-cell store, notification and epoch updates. A match reuses the live native provider and preserves GNU load-history bookkeeping. A conflicting or unverifiable managed artifact takes the existing rejection or fallback route. Include direct stores and `.eln` registration in the common publication check. For macro dependencies, suppress retirement only when the verified definition and its dependencies are unchanged. A real change requires revalidating or rebuilding affected pin rows before accepting the candidate.

In a loop-subtracted bytecode microbenchmark, a symbol-property lookup and `eq` against a prevalidated token cost **126 Ir on a miss and 148 Ir on a hit** per definition. This is a proxy for the guard, with the production context checks, history and receipt validation still to measure. Hashing the 703 KB of already-read source bytes with r58 `secure-hash` took about **119 ms** per cohort in a separate probe. Reuse the verified digest across definitions.

**E2** should enable admitted native artifacts in order of measured hot-path benefit. On GNU 31.1 the six-package `.eln` cohort took 182 ms to load against 172 ms for `.elc`, with macroexpansion at 23 ms against 29 ms. Its native artifacts were about 2.1 times the bytecode size. Apply the parity, 0.3% Ir, boot, size, unsafe-inventory and pin gates to each tier candidate. [Matched GNU timings](load-tier-e0-r58.tsv)
