# NeLisp generational GC: stage-1 census and design

Date: 2026-12-16 (JST). Status: **design draft; complete-barrier event census and profitability gates remain open**. No production GC change, rebuild, vendor edit or commit. Investigation performed directly in `cx/gengc1`; the document is outside the Git tree.

## Evidence tables

### Identity and rechecked prior evidence

| Item | Evidence |
|---|---|
| Pinned revision | `28b1c8e720dc8ad2694f2094748b87c05db1437f` (`gengc1`) |
| ELF | `target/nelisp`, SHA256 `9135b3314efe1c7e6fc009aed777e5f2e56407f2bb0a89db8f13a15e89b891bb` |
| Runtime dump | `build/nemacs-runtime.dump`, SHA256 `32203470146d919187bf7d663abdac303a63daf5de86b0bf9a02d409fddbe76f` |
| CPUs / limits | CPUs 7 and 10 selected after a one-second `/proc/stat` idle sample (both 0.0% busy); workload children pinned to 7, analysis/kernel probe to 10. Every NeLisp/GNU child limited to 8 GiB virtual memory. One workload at a time. HOME/TMPDIR under `.lane-tmp`; no `/tmp`. |
| Prior c2 cycle-1 header census | Re-read `../gcmark1/.lane-tmp/c2-headers.tsv`: 8,802,681 headers, 8,773,597 dead (99.6696%), 28.440066 ms generic sweep. These are the earlier diagnostic cohort, not this round’s birth counts. |
| Prior c2 cycle-1 wall | Re-read `c2-summary.json` **paired_wall**: 180.994987 ms. The separate unpaired `median_ms.after` is 198.899031 ms; do not select one without naming its cohort. |
| Prior mark Ir / edge | NL transitive-mark self: 386,579,016 / 6,510,202 = 59.3805. GNU mark-stack only: 26.1789; GNU whole mark phase: 37.5537 per its 2,383,002 counted slots. Scopes and graphs differ: 59.38/26.18 is not an apples-to-apples 2.27× whole-mark comparison. |
| gccen1 context | Re-read `shared/gccen1-report.md`: r140 NL cycle GC 205–212 ms; 80 edits 15.53–15.55 s, zero NL auto GCs, GNU ~1.1 s with 2 auto GCs. Historical phase gaps are not measurements on a new minor collector. |

### Workloads and elapsed time

All content is synthetic. `gcl`: the tree’s `gc-growth-fill`/`gc-growth-edits`, 48 Org headings and 80 replace/Japanese-regexp/full-parse edits per interval, retained buffer and undo history. `typing`: the same initial Org buffer, 800 single-character inserts at the end (every 40th is newline), undo retained. `fontlock`: 600 generated five-line Emacs Lisp definitions, **3,000 lines / 57,380 characters**, full unfontify/cache flush/fontify per interval. This is font-lock, not a claim about indent. Each process does an initial full GC, work 1/full GC, work 2/full GC; retained state is not reset between the intervals. Org is 9.8.7 on both runtimes; GNU is the local 31.1 executable.

Timing runs have no process-local store patches or heap snapshots. The primary comparison suppresses automatic GC (`most-positive-fixnum`, percentage 1.0), then explicitly collects; medians of **three fresh processes**, alternating runtime order. Cycle 1 and cycle 2 are distinct retained-state workloads, not exchangeable repeats. The separately reported default-policy cohort has one fresh process/runtime, so is a sample, not a median.

| Workload/runtime | Work 1 / 2, seconds (median; range across 3) | Explicit full GC 1 / 2, ms (median; range) | Auto GCs |
|---|---|---|---|
| gcl/nl | 16.425892 (16.129231–17.041537) / 15.926925 (15.819891–16.914016) | 230.394 (178.125–300.091) / 207.216 (190.204–253.717) | 0 / 0 |
| gcl/gnu | 1.186046 (1.075483–1.194483) / 1.056430 (1.050036–1.069413) | 46.393 (42.987–47.652) / 46.976 (41.637–59.533) | 0 / 0 |
| typing/nl | 0.623708 (0.623117–0.657633) / 0.619088 (0.611707–0.640375) | 126.323 (121.232–147.718) / 126.627 (120.779–164.610) | 0 / 0 |
| typing/gnu | 0.014687 (0.013852–0.015674) / 0.013794 (0.013103–0.015149) | 30.167 (30.131–32.359) / 31.887 (28.291–32.740) | 0 / 0 |
| fontlock/nl | 10.427723 (9.696670–10.839959) / 21.153204 (19.814879–22.534470) | 201.346 (180.702–264.785) / 597.035 (412.884–660.701) | 0 / 0 |
| fontlock/gnu | 0.034431 (0.033811–0.035521) / 0.034137 (0.033253–0.045605) | 9.084 (9.039–10.731) / 9.294 (9.069–11.218) | 0 / 0 |

| Default policy sample | Threshold / percentage | Work 1 / 2, s | Auto GC counts 1 / 2 | Auto GC ms 1 / 2 | Share of combined work |
|---|---|---|---|---|---|
| gcl/nl | threshold=800000 percentage=1.0 | 15.859762 / 15.619315 | 0 / 0 | 0.000 / 0.000 | 0.000% |
| gcl/gnu | threshold=800000 percentage=1.0 | 1.138094 / 1.123425 | 2 / 2 | 67.643 / 70.423 | 6.105% |
| typing/nl | threshold=800000 percentage=1.0 | 0.603185 / 0.597154 | 0 / 0 | 0.000 / 0.000 | 0.000% |
| typing/gnu | threshold=800000 percentage=1.0 | 0.013909 / 0.013674 | 0 / 0 | 0.000 / 0.000 | 0.000% |
| fontlock/nl | threshold=800000 percentage=1.0 | 10.379048 / 21.162242 | 1 / 3 | 144.183 / 558.202 | 2.227% |
| fontlock/gnu | threshold=800000 percentage=1.0 | 0.049301 / 0.042714 | 2 / 1 | 14.815 / 9.464 | 26.386% |

The initial GNU trial failed during setup because `org-id-track-globally` was lexically bound before Org declared it special. The replay declares it before binding and uses the tree’s Org load path. That failed trial contributes no timings. Font-lock’s second interval allocates and runs substantially more than its first even after a full GC; neither its cost nor this state growth can be attributed entirely to GC.

### Allocation volume per collection window

The soft-dirty/no-store-patch cohort samples the actual physical allocation budget: `read(nl_gc_stats+32) + read(nl_gc_stats+0) + read(nl_gc_until_base) - read(nl_gc_until)`. Reading only stats[0]/stats[32] misses the currently spent budget slice. Logical bytes follow `nl_gc_lisp_bytes`: typed cons/symbol/float counters, strings and vector/record backing charges. Physical and logical columns overlap and **must not be added**. Snapshots/telemetry and collection internals are outside the work counter difference except the bounded boundary diagnostics.

| Workload / interval | Physical allocation bytes (MiB) | Lisp-policy bytes (MiB) | Pre-GC birth-cohort storage objects | Survive next full GC | First cohort still live after two full GCs |
|---|---|---|---|---|---|
| gcl / 1 | 448,053,792 (427.297) | 170,363,496 (162.471) | 16,458,253 | 8,938 (0.05431%) | 1,579 |
| gcl / 2 | 437,882,784 (417.598) | 162,587,776 (155.056) | 16,343,217 | 7,782 (0.04762%) | — |
| typing / 1 | 28,354,960 (27.041) | 13,972,728 (13.325) | 884,672 | 751 (0.08489%) | 730 |
| typing / 2 | 28,289,560 (26.979) | 14,266,400 (13.605) | 863,655 | 22 (0.00255%) | — |
| fontlock / 1 | 711,269,064 (678.319) | 317,975,376 (303.245) | 24,769,369 | 16,514 (0.06667%) | 9,286 |
| fontlock / 2 | 2,266,150,120 (2161.169) | 697,629,256 (665.311) | 68,239,756 | 7,267 (0.01065%) | — |

Birth cohorts are allocation **storage identities present just before GC**, absent after the preceding full GC. They include compatibility views, temporary/raw buffers and constructor backing stores; they are not counts of unique Lisp-level values. Full allocation events reclaimed/reused before the snapshot cannot be reconstructed from addresses alone; the independent budget counters above cover physical volume. Float pool identities and foreign byte storage are not part of this type cohort. Strings include stable header identity and unrounded sdata bytes in size estimates.

To avoid counting post-sweep reuse or `(garbage-collect)`’s return-list construction as survival, marks were captured at entry to `nl_sweep_strings`, after the real full mark/weak fixed point and **before any sweep**. Generic marks 1/4, typed cons side bits, symbol mark bit 24 and string header mark bits determine survival. Intersect with the pre-GC cohort. Collection 2 follows another work interval; its intersection additionally requires survival at collection 1. Conservative retention is included; these are not precise-language reachability-only rates. The external probe injects no pointer-bearing stack save frames while GC executes. It still transiently saves flags below the stack pointer and patches instruction paths; this can change stale native-stack words and conservative false retention. These are probe-specific survival observations, not a proof that unpatched precise reachability or pin counts are identical.

### Survival by storage family

Cells below are `allocated / alive after 1 / alive after 2`, with both survivals referring to the **first** birth cohort. Compact header/size and record type checks are used where available. Pool-typed cons/string/symbol identities have allocator metadata; generic vector/cell/record families are storage-shape candidates, not an allocator-site semantic proof. Raw payload with the same scalar shape can be misattributed, which is another reason the complete semantic census remains a stage-0 exit. Vector storage includes compatible views/backings and does not assert semantic identity deduplication. `value-cell` is the actual 16-byte kind-11 cell layout; symbol value *fields* themselves are mutations, not another allocated type. Interpreted closure heads are a **subset of conses**, counted separately without adding them to totals. Valid packed kind-17 bodies with at least four slots were sought; no new such bodies were identified in these windows.

| Family | gcl | typing | font-lock 3,000 lines |
|---|---|---|---|
| cons | 7,525,044 / 7,062 / 827 | 396,455 / 618 / 608 | 13,587,011 / 9,247 / 2,028 |
| string | 168,326 / 757 / 318 | 1,660 / 25 / 24 | 10,646 / 150 / 149 |
| vector storage | 311,475 / 975 / 293 | 19,375 / 81 / 74 | 983,821 / 6,920 / 6,913 |
| symbol | 10 / 8 / 8 | 6 / 5 / 5 | 23 / 22 / 22 |
| value-cell | 745 / 3 / 2 | 1,912 / 3 / 2 | 908 / 3 / 2 |
| marker/overlay | 390,320 / 5 / 5 | 22,400 / 1 / 1 | 7,803 / 0 / 0 |
| hash-table | 96 / 1 / 0 | 810 / 1 / 0 | 15 / 2 / 2 |
| legacy/raw storage | 8,062,237 / 127 / 126 | 442,054 / 17 / 16 | 10,179,142 / 170 / 170 |
| interpreted closure heads (cons subset) | 87 / 0 / 0 | 802 / 0 / 0 | 4 / 1 / 1 |
| text-property intervals/runs | Included in list/record storage; separate allocation attribution **not measured** | Same limitation | Same limitation |

This interval attribution gap matters: many interval structures are ordinary cons/vector trees, so treating a tag-byte histogram as a complete logical-type census would be false. The source/site inventory identifies their store families, and the landing plan requires allocation-site/owner attribution before claiming a complete semantic census. Detailed second-window type rows are in each `*-summary.json`.

| Young retained storage / page amplification | After GC 1, bytes | First cohort after GC 2, bytes | Distinct 4-KiB pages containing GC-1 survivors |
|---|---|---|---|
| gcl | 2,253,841 | 2,038,250 | 1,851 (7.230 MiB) |
| typing | 42,018 | 33,799 | 118 (0.461 MiB) |
| fontlock | 863,105 | 616,311 | 5,417 (21.160 MiB) |

Page footprints count headers/inline storage, not out-of-line string sdata, and are **not pin counts**. They show why promoting/pinning whole pages can retain much more than object bytes. Survivors can span pages. No pin-rate or copying-evacuation claim follows from this table.

### Old-to-young writes and remembered sets

For census purposes every object existing after the preceding full GC is “old”, and subsequent objects are “young”: a one-survival promotion experiment. A scratch Python/assembly tool patched only the child’s static x86 ELF code pages, preserving original bytes/registers/flags, and logged writes into pages holding old allocations. It never modified the ELF/dump files. Stores are filtered offline by actual old owner span and allocated young target; direct/tagged/string/cons families are validated. Repeated and overwritten stores are counted, not merely final graph differences.

**Coverage limit:** 36,745 static non-frame 64-bit MOV sites are hooked; 7,744 sites are rejected (4,184 relocation/control, 1,911 incoming-branch, 1,649 overlapping sites). These counts are static sites, **not execution coverage**. Smaller/atomic/bulk stores, JIT/native code loaded after patching, BSS root slots and OS writes are not complete event coverage. Thus the following store counts/rates and 512-byte card sets are **incomplete candidate publications**, not complete generational barrier traffic. No extrapolation by 36,745/(36,745+7,744) is valid. Raw pointer-looking publications can require conservative interpretation rather than a precise Lisp-edge interpretation. These counts are therefore not strict mathematical lower bounds on semantic Lisp-edge events: omitted writers and incompletely attributed raw fields cut in different directions.

| Workload / interval | Observed old→young candidate stores | Candidate stores/s of unpatched work | Distinct old owners touched | Observed 512-B cards for old→young writes | Cards for any validated pointer write |
|---|---|---|---|---|---|
| gcl / 1 | 660,463 | 40,208.7 | 70 | 84 (0.041 MiB) | 97 |
| gcl / 2 | 352,092 | 22,106.7 | 15 | 494 (0.241 MiB) | 501 |
| typing / 1 | 16,893 | 27,084.8 | 45 | 50 (0.024 MiB) | 59 |
| typing / 2 | 9,608 | 15,519.6 | 11 | 10 (0.005 MiB) | 13 |
| fontlock / 1 | 36,601 | 3,510.0 | 84 | 113 (0.055 MiB) | 140 |
| fontlock / 2 | 37,789 | 1,786.4 | 3,612 | 3,702 (1.808 MiB) | 3,724 |

The rate denominator is the three-process unpatched, auto-suppressed median for the same work operations; it is not the slowed traced run. This is a cross-cohort normalization, not a per-second sample from inside an instrumented process. Two-survival promotion changes which stores are old→young; these are not measurements of that alternative policy. Promotion itself must register outgoing young edges even when the original store occurred while the owner was young.

| Workload / interval | Ranked observed sites (count; native symbols mapped where available) |
|---|---|
| gcl / 1 | `nl_val_clone_into` 658,637; `wf_bytecode_w_fast_run` 998; `wf_bytecode_w_lean_bind` 463; `wf_bytecode_vector_primitive` 83; `nl_frame_stack_promote` 80; `nc_4626 = nelisp-buffer--chain-marker` 80; `nc_4654 = nelisp-buffer-string` 80; `nl_ht_reserve` 40; `nl_vci_box` 2 |
| gcl / 2 | `nl_val_clone_into` 351,608; `wf_bytecode_w_fast_run` 240; `nl_frame_stack_promote` 80; `nc_4626 = nelisp-buffer--chain-marker` 80; `nc_4654 = nelisp-buffer-string` 80; `wf_bytecode_w_lean_bind` 4 |
| typing / 1 | `nl_val_clone_into` 11,720; `wf_bytecode_w_fast_run` 2,633; `nl_frame_stack_promote` 800; `nc_4626 = nelisp-buffer--chain-marker` 800; `nc_4654 = nelisp-buffer-string` 799; `wf_bytecode_w_lean_bind` 140; `wf_bytecode_vector_primitive` 1 |
| typing / 2 | `nl_val_clone_into` 4,804; `wf_bytecode_w_fast_run` 2,400; `nl_frame_stack_promote` 800; `nc_4626 = nelisp-buffer--chain-marker` 800; `nc_4654 = nelisp-buffer-string` 800; `wf_bytecode_w_lean_bind` 4 |
| fontlock / 1 | `nl_val_clone_into` 23,262; `wf_bytecode_w_fast_run` 9,966; `wf_bytecode_w_lean_bind` 2,110; `wf_bytecode_vector_primitive` 1,208; `nl_ht_reserve` 36; `nl_ent_set_slow` 8; `nc_4601 = nelisp--tp-set-intervals` 7; `nl_vci_box` 2; `nc_4626 = nelisp-buffer--chain-marker` 1; `nc_4654 = nelisp-buffer-string` 1 |
| fontlock / 2 | `nl_val_clone_into` 26,369; `wf_bytecode_w_fast_run` 7,212; `nc_4561 = nelisp--tp-add` 3,600; `wf_bytecode_w_lean_bind` 604; `nl_ht_reserve` 4 |

Native-row names were recovered from the pinned `lisp/nelisp-fxir-native-data.el` IDs (rows use 4096 plus lexical rank), not guessed from assembly. The ranked `nl_val_clone_into` count is a shared native sink; it does not attribute every event to its higher Lisp caller.

Independent Linux soft-dirty runs clear state after the preceding full GC and enumerate dirtied **old allocated storage pages**, excluding always-rescanned off-heap roots and pure out-of-line string bytes. This covers actual writes within those enumerated ranges even if the static MOV probe missed the writer. It is a conservative 4-KiB remembered-range candidate, not a count of pointer events. Scalar/byte/metadata writes explain some excess; do not demand that a pointer-only card barrier mark every such page. Reconstruct its outgoing young edges independently when checking completeness.

| Workload / interval | Enumerated old pages | Dirty old pages / remembered bytes | Work time with soft-dirty, s |
|---|---|---|---|
| gcl / 1 | 35,023 | 9,628 / 37.609 MiB | 15.630347 |
| gcl / 2 | 36,542 | 10,655 / 41.621 MiB | 16.320874 |
| typing / 1 | 35,033 | 8,724 / 34.078 MiB | 0.611164 |
| typing / 2 | 35,038 | 8,577 / 33.504 MiB | 0.605336 |
| fontlock / 1 | 24,938 | 486 / 1.898 MiB | 10.149702 |
| fontlock / 2 | 30,297 | 5,570 / 21.758 MiB | 20.021029 |

The soft-dirty timing is one separate process, not a paired causal estimate of fault cost. It includes soft-dirty first-write/PTE behavior but excludes snapshot pauses from the work timer. The much larger page set, particularly for typing, argues for software pointer cards in production and page dirtiness as an independent witness/fallback. Absence of a writable pagemap/clear_refs path must disable this backend, not produce an empty “clean” set.

### Instruction reference and everyday-row estimate

| Scratch page-age/card kernel path | Direct-store loop Ir/iteration | Extra Ir/store over baseline |
|---|---|---|
| baseline store + loop | 3 | 0 |
| old destination, pointer value | 14 | 11 |
| old destination, immediate value | 10 | 7 |
| young destination | 8 | 5 |

Paired n=0/n=1,000,000 Callgrind windows; the kernel has no NeLisp ABI, ownership dispatch or collector. These are actual kernel instruction counts, **not** measured production barrier cost. Options (a)/(b) share this reference; option (c) adds zero user-space store instructions but kernel/map overhead.

| Default-policy NL workload | Current auto-GC share | Largest possible work-time reduction if all observed auto-GC time vanished | Scenario: cut observed auto-GC time 50–80%, before barrier cost |
|---|---|---|---|
| gcl | 0.000% | 0.000000 s (0.000%) | 0.000000–0.000000 s (0.000–0.000%) |
| typing | 0.000% | 0.000000 s (0.000%) | 0.000000–0.000000 s (0.000–0.000%) |
| fontlock | 2.227% | 0.702385 s (2.227%) | 0.351192–0.561908 s (1.113–1.781%) |

These are ceilings/scenarios at the observed schedule, not forecasts that a generational collector attains them. The 50–80% cut is an explicit assumption. A complete measured barrier tax may exceed the small font-lock opportunity. Earlier/more frequent minors could alter major size, retained state and cadence; that requires a separate matched experiment. Explicit full-GC rows remain full. No measured speedup for untested `indreg`, Org exports, agenda or other everyday rows is claimed.

### Reproduction, validation and evidence location

Raw drivers and checked summaries are under `cx/gengc1/.lane-tmp/`; review-facing summaries/inventory/recipes are also copied beside this document under `shared/gengc-evidence/`. `census.py` uses ptrace and `/proc/<child>/mem`; `store-probe.py` generates scratch assembly only. `workload-census.el` preserves the original suppressed census operations; `workload.el` adds timing/default-policy telemetry and the GNU declaration fix. No private files are used. The census’s heap-stop durations and instrumented work/GC timings are **not** benchmark times.

Example replay from this tree (all output/temp paths under `.lane-tmp`):

```sh
export HOME="$PWD/.lane-tmp/home" TMPDIR="$PWD/.lane-tmp/tmp"
export OPENBLAS_NUM_THREADS=1
ulimit -v 8388608
taskset -c 10 python3 .lane-tmp/store-probe.py
GENGC_FIXTURE=.lane-tmp/workload-census.el GENGC_STORES=1 timeout 900 python3 .lane-tmp/census.py gcl
GENGC_SOFT=1 timeout 600 python3 .lane-tmp/census.py gcl
bash .lane-tmp/run.sh gcl nl
GENGC_POLICY=default bash .lane-tmp/run.sh fontlock nl
```

Run types sequentially and choose/recheck idle allowed CPUs before replay; do not reuse 7/10 blindly on a busy machine. The scripts’ current CPU constants document this measured session and must be parameterized for another host. GNU uses the tree’s Org source load path. The raw census replays may take minutes and require several GiB for external arrays; analysis now uses compact numeric family labels rather than a 160-byte Unicode label per object. Large raw arrays/logs are archived or removed only after their summaries/checks and hashes are saved.

Validation performed: all three census completion markers and checked nonempty stage sets; owner boundary/string-header tests; survival ordering; mapped native event IDs; actual paired nonzero Ir; source-anchor resolution; deliberate rejection of empty cohorts, impossible survival, unknown site IDs, and zero-event receipts. This validates the data pipeline’s checks, **not a missing production barrier or minor collector**. The current full weak/GNU/buffer/par suites were not rerun for a nonexistent production change; their execution is a landing requirement below. Existing c2 fixture receipts remain historical evidence.
## Barrier inventory (pinned source, not a claim that a barrier already exists)

Paths below are relative to `cx/gengc1`, revision `28b1c8e720dc8ad2694f2094748b87c05db1437f`. `B` means `scripts/nelisp-standalone-build.el`; `A` means `lisp/nelisp-aot-compiler.el`. The accompanying `barrier-sinks.tsv` contains 9,054 textual candidate occurrences in 215 non-vendor Lisp files, including 5,843 `ptr-write-u64` occurrences, smaller-width stores, atomic operations and higher-level setters. A text inventory over-approximates stores and does not establish control-flow or semantic completeness. Generated, inlined copies must be audited too. Vendor Lisp must continue to use the public primitives and remain verbatim.

| Store family | Source anchors | Choke point / bypass / required treatment |
|---|---|---|
| Tagged value normalization and publication | `lisp/nelisp-cc-val-load.el:261` (`nl_val_clone_into`) | A major shared publication point, **not** the only store sink. Instrument after conversion, using the actual destination owner. Legacy cloning can allocate before publishing. |
| `setcar`, `setcdr` | `lisp/nelisp-cc-nlconsbox-set-car.el:65`; `lisp/nelisp-cc-nlconsbox-set-cdr.el:44`; `B:46231`, `B:46235` | Helpers ultimately publish car/cdr words, but FX/VM/direct-word implementations can store inline. Cons side metadata must find typed and image/legacy owners. |
| Destructive list algorithms: `nconc`, `nreverse`, sort, delete/delq and plist splicing | `B:22688`, `B:27055`; `lisp/nelisp-stdlib-plist-str.el:56`, `:1148`, `:1163` | Ordinary Lisp uses setters; native/VM loops have direct tail rewrites. Barrier every link publication, including restoring/reversing links. There is no nconc-only sufficient barrier. |
| `aset`/aref-set, vector element mutation | `lisp/nelisp-cc-nlvector-set-slot.el:71`; `B:40747`, `B:40754`, `B:41111` | Standard element stores normalize through `nl_val_clone_into`. String/bool-vector variants write bytes/bits and do not create Lisp edges; classify rather than charge all byte writes as pointer barriers. VM/FX variants also exist. |
| Record, closure and native-function object slots | `lisp/nelisp-cc-nlrecord-set-slot.el:71`; `B:7470`, `B:34768`; `A:22699` | Compact records have inline words. Kind-17 byte-code bodies and kind-23 prepared boxes are not ordinary vectors. Cache/function/epoch-bearing pointer fields must be covered even when Lisp `aset` is bypassed. |
| Lexical/value cells and alias/pair cells | `lisp/nelisp-cc-nlcell-set-value.el:50`, `:55`; `B:68035`; `lisp/nelisp-cc-val-load.el:250` | Common cell setter plus N3/FX raw stores, captured environments, and cell-pair flag transitions. Do not mistake scalar flags for edges or forget the stored pair/vector. |
| Symbol value, function, plist, names and obarray links | `B:7534`, `B:7568`, `B:7571`, `B:7612`, `B:7932`, `B:42882`, `B:43208`, `B:43231`, `B:43284` | `nl_symbol_set_function` is documented as the function-cell primitive. `nl_ent_set` handles ordinary slots; forwarded, aliased, buffer-local and slow paths reach other storage. `set`, `setq`, `fset`, `fmakunbound`, `defvar`, `defconst`, `defalias`, `put` and `setplist` must converge on covered publications, not just their dispatch arms. |
| Symbol-entry mirrors and insertion | `lisp/nelisp-env.el:103`, `:114`, `:119`, `:177`, `:218`; `B:4933` | Mirror records, hash buckets and symbol cells all hold references. An entry replaced in place still needs a barrier. Rehashes and alias changes publish new backing storage. |
| Hash insertion, replacement, removal, clear, reserve/rehash | `B:21565`, `B:22040`, `B:22171`, `B:22180`, `B:22207`; `lisp/nelisp-stdlib-fast-hash.el:159`; `lisp/nelisp-stdlib-hash.el:144` | Kind-22 object -> metadata/index vectors -> keys/values/ordering/free-slot structures. A barrier on `puthash` alone misses reserve, metadata replacement and internal updates. Weak entries require a weak remembered channel, not a strong key/value root. |
| Char/sub-char tables, syntax/case tables | `B:39521`, `B:40242`, `B:40249`, `B:40894`, `B:41055`; `lisp/nelisp-stdlib-casetab.el:92` | `nl_ct_store_word` is a useful local choke point; not universal because legacy, compact/subtable and owner paths differ. Parent/default/extra slots also contain references. |
| Buffer-local/default values and buffer extension state | `packages/emacs-lib-core/src/emacs-buffer.el:129`, `:135`, `:141`, `:741`, `:785`, `:861`; `B:43231` | Record/vector stores under ordinary Lisp, plus native buffer fast paths and forwarded symbol cells. Include undo history, local alists, current-buffer ownership and extension replacement. |
| Text properties, interval/runs and string intervals | `packages/emacs-lib-core/src/emacs-buffer.el:208`, `:416`, `:461`, `:1476`, `:1506`, `:1592`, `:1637`, `:1664`, `:1705`, `:1735`; `lisp/nelisp-cc-string-blocks.el:541` | Interval/runs are partly ordinary lists, not a separately tagged arena species. Cover splice/replacement plus buffer/string owner links. String-header interval pointers need barriers; string bytes and numeric positions do not. |
| Markers and overlays | `packages/emacs-lib-core/src/nelisp-emacs-compat.el:216`, `:219`, `:222`, `:877`, `:890`, `:927`; `packages/emacs-lib-core/src/emacs-buffer.el:2934`, `:3015` | Record/structure fields and buffer marker/overlay chains, attach/detach/move/copy and plist changes. A marker's buffer reference matters; integer offsets are not heap edges. |
| Buffer storage pointers and native insert/delete/copy | `lisp/nelisp-cc-fx-call-primitives.el:323`, `:343`, `:1912`; `B:14599` | Backing-store replacement publishes raw pointers; text byte copies do not normally publish Lisp values. Property/marker/undo side effects do. Separate raw buffer lifetime/pins from character data. |
| Dynamic binding/specpdl/unwind restoration | `B:68307`, `B:72604`, `B:72612`, `B:72655`; `lisp/nelisp-lexframe.el:253`, `:428` | Push, set, pop, error unwinding and restoration write old values and owners. A restore is a store too. Continuously scan active binding/frame roots, or maintain a distinct root remembered set. |
| Evaluator/VM frames and root stacks | `B:7410`, `B:7413`, `B:13879`, `B:71295`, `B:71371`, `B:72080`; `lisp/nelisp-native-load.el:2052` | Native stack roots are rescanned each minor. Heap-resident frames/stacks, promoted frames, argument arrays, in-flight/return/exit values and loader roots also publish references. BSS roots cannot be represented by heap cards alone. |
| Runtime caches and registries | `B:12610`, `B:12623`, `B:12765`, `B:12776`, `B:12813`, `B:36688`; `B:7568` | Macroexpansion/FX/free-variable/aref caches, threads, callbacks, process objects and native descriptor/constants registries. Distinguish strong, weak, transient and invalidated entries. A cache outside the arena is a root contract, not an exemption. |
| Raw/atomic/bulk pointer publication | `A:19445`, `A:24104`, `A:24120`, `A:24210`, `A:24218`; raw sink TSV | `ptr-write-u64` is emitted inline, not necessarily a call to `nl_ptr_write_u64`. CAS publication needs a post-success barrier and release ordering; integer-only fetch-add can be exempt. Unaligned or smaller-width pointer copies and bulk copies require an explicit owner/range publication API or a conservative fallback. |
| Native compiler, FX units, baked/runtime-loaded code | `A:14138`, `A:18077`, `A:19445`, `A:22699`, `A:22828`, `A:22992`, `A:24613`, `A:24687`, `A:25020`, `A:25096`, `A:26005`; `lisp/nelisp-cc-fxir-native.el:532`, `:1375`; `B:3800`, `B:4488` | High-level mutators often call helpers; raw DSL stores and FX lowered stores are inline. Instrument before inlining, include inline imports, cached units, baked code, JIT/native loading, x86 and ARM64, and force cache-key/ABI compatibility. A helper-only patch is incomplete. |
| Dump/cold restore, relocation, compaction and string movement | `B:12999`, `B:13053`, `B:13179`, `B:64562`, `B:64573`, `B:64622`; `lisp/nelisp-cc-string-blocks.el:492`, `:541`; `lisp/nelisp-native-load.el:1073`, `:1082` | Whole-image initialization may use a no-GC bulk phase, then publish as old with complete metadata. Later image mutation and relocations into live owners require barriers/root registration. Moving string data must preserve header identity and raw-pointer pinning. Collector-internal rewrites are audited bulk operations, not unclassified exemptions. |
| Foreign/OS writes | `lisp/nelisp-native-load.el:1073`; FFI and raw pointer API call sites in sink inventory | Byte I/O into declared byte buffers creates no Lisp reference. Foreign code allowed to write Lisp slots must use a dirty-owner/range contract or force a full GC. Kernel writes and native code loaded after startup are holes in this round's static MOV probe. |

There is no C or Rust collector in `src/`, `lisp/` or `scripts/`. Some stale docstrings still say “Rust helper”; the bodies above are Lisp source compiled to native code. The repository does contain C FFI test fixtures and the optional Win32 GUI C wrapper under `packages/`; that is different from a C/Rust GC runtime. No C, Rust, vendor edits, runtime source edits or rebuilds were introduced in this round.

## Shared correctness contract for all three options

### Generations, pins and boot ownership

Use generation/age metadata separate from major reachability, minor reachability, allocation starts and conservative pin state. A sticky old bit must never mean “reachable in this major”. Full GC must clear/recompute reachability and weak liveness even for unchanged image objects. Explicit `(garbage-collect)` remains a full collection; weak/finalizer conformance tests must not silently change to a minor.

The boot image is **immortal storage, not universally read-only payload** (`B:11517`, `B:7571`). Its symbol cells, globals/mirrors and other mutable objects can point to post-boot allocations. Initialize image objects old, record their subsequent mutations, and scan current root cells. Do not retain all image marks as reachability: removing a root can make an object weakly dead without writing the target.

Conservative scanning remains enabled and is performed before reclamation/evacuation. Find the owner of interior pointers and integer-valued raw addresses through validated allocation metadata. Preserve the current pin-to-precise traversal behavior: a pinned owner is not necessarily fully traversed. For old ambiguous raw buffers, remembered raw-pointer ranges need conservative treatment; a precise layout cannot be invented. Pinning has to cover parked threads, spill slots, stack maps, alignment pads and exposed string sdata. False roots are retention, not a reason to disable scanning or scrub arbitrary stack frames. The Notes `nelisp-weak-false-root` procedure remains the diagnostic method for weak regressions.

### Weak tables and finalizers

Maintain an allocation registry for weak tables, and a remembered channel for tables with potentially young endpoints; do not trace their entry cards as ordinary strong cards. In minor collection, an old endpoint is provisionally live until a full GC. A young endpoint is live only under the minor mark relation (including pins and the finalizer ordering below). Repeatedly apply:

| Weakness | Keep criterion | Conditional propagation |
|---|---|---|
| `key` | key live | Mark value when key is live |
| `value` | value live | Mark key when value is live |
| `key-or-value` | either endpoint live | Mark the other endpoint |
| `key-and-value` | both endpoints live | Do not bootstrap either endpoint from the entry alone |

Iterate propagation to a fixed point across all participating tables before deleting any entries. Include reverse chains and cross-generation cycles; an untouched old table may still participate through a young key marked elsewhere. Retain an old table in the weak-young registry while it contains young endpoints; a dirtied-card epoch alone is insufficient after a young object survives one minor. Clear/update pairs, hash/index vectors, free/order chains and counts consistently. Old-to-old unreachable weak entries may wait for a full GC, as old objects do; explicit collection remains full.

GNU 31.1 source was rechecked locally: `src/alloc.c:5927` queues doomed finalizers, `:5928` marks the doomed finalizer list, `:5931` processes weak tables, and `:5960` runs callbacks after GC. Reachability through finalizer functions therefore participates before weak deletion. Queue once, root queued functions/arguments, tolerate resurrection and nested allocation, run callbacks after allocator/collector invariants are restored, and preserve error handling. Promotion or pinning must not enqueue a callback twice. Also audit the existing image-string always-live exception in `B:10160` against GNU pure/dumped-string rules instead of equating permanent storage with current major reachability. Initially, force a full collection whenever finalizers may be involved; enable young finalization only after the same order has an independent differential gate.

**Existing finalizer gap:** `packages/emacs-lib-core/src/emacs-cc-alloc-1.el:28` merely constructs a `finalizer` record; the standalone native collector calls `nl_gc_weak_finish` before sweep (`B:13602`) without a doomed-finalizer phase. `src/nelisp-gc.el:217` and `src/nelisp-gc-inner.el:465` contain separate Lisp GC APIs/queues; their presence does not prove this baked standalone path runs them. This round does not claim GNU finalizer conformance. Establish the baseline behavior and repair or explicitly gate this gap before enabling minors for such programs.

### Completeness checker and fixture gates

The debug checker must compare **independent reachability**, not the already sticky major bits:

1. Stop/park all mutators. Save root/conservative scan inputs once and use them for both traversals, avoiding a checker frame creating extra false roots.
2. Compute candidate minor marks into shadow bitmaps, using remembered heap cards, root slots, weak registries and normal pins. Do not free, reuse, move or run callbacks yet.
3. Independently full-mark the same heap with fresh major shadow marks and the same weak/finalizer ordering. Every young object required by the oracle must be in the minor set. Validate table keep/delete decisions and finalizer queue decisions too. Extra minor survivors are permitted retention, but are measured and bounded; missing survivors are fatal.
4. On failure, print the missing owner, generation, type, predecessor/root, raw/native store family and card epoch, then abort before reclamation. A full mark **after** memory is freed cannot establish safety. For a copying candidate, compare before evacuation and verify all precise references and pinned/interior owners again afterwards.
5. Deliberately remove one barrier in **each family**, including FX, restore/unwind, image mutation, hash rehash, string intervals, BSS roots and successful CAS. Every mutation must make the checker fail. Include no-op/same-value stores, young-to-old promotion, address reuse, cached/native unit loading and multiple threads. Zero executed tests, a silent oracle failure, stale source maps or empty sets are failures.

Run the entire strict weak fixture in its original order (24 cases, including `weak-string-unrooted` and `weak-cycle-key`), GNU 56, buffer 21, and all current `test/par-*.el` rows against fresh GNU 31.1 results. Use the current par-known-failures ledger and require no new failures; do not invent a clean baseline. Include AFRT's existing known failure separately. Add dedicated generational rows for all four modes, cross-table chains in both insertion orders, old tables whose young endpoints survive multiple minors, last-root removal without target writes, finalizer/weak ordering, resurrection, buffer kill/undo, marker/overlay moves, unibyte/multibyte property mutations, raw interior pins, image restore/relocation, native loading, CAS and parked threads. Run with every allocation boundary eligible for a debug minor, then normal cadence. No production enablement merely because an ERT host test passes.

## Options and pause model

The measured barrier kernel is a small scratch x86 ELF assembled for this investigation, not a NeLisp change. Callgrind paired `n=0`/`n=1,000,000` windows measure **+11 Ir per old-reference store, +7 for old-immediate, +5 for young-destination**, above one direct store. It assumes a known heap destination, a page-age byte and a card byte. It excludes mixed arena/typed/string ownership lookup, ABI/spills, cache misses, root/weak special handling, concurrency and generated-code integration. Initialization may elide the barrier only with an explicit proof that the owner is unpublished young and no safepoint intervenes. Do not multiply only old-to-young events by 11 and call that the total overhead: old-to-old stores and rejected young stores also execute checks.

For each workload let `Y` be allocated cohort bytes, `L` the marked young bytes, `C` remembered card/page bytes, `R` current precise/conservative root work, `W` weak fixed-point/finalizer work, and `H` the number of young headers still walked. A useful model is:

`Tminor = T(R) + T(scan L + scan C) + T(W) + T(reclaim young extents/typed blocks) + T(metadata)`.

These are work terms, not a conversion of an Ir percentage into wall time. The census measures small survivors and remembered footprints; it does not measure an implemented minor's root, weak or owner-lookup latency. The current full-GC samples are the comparison, not attained minor timings.

### (a) Non-moving sticky-age generations with software cards — recommended architecture

Keep object addresses, split old/young allocation domains, and keep separate age, allocation-start, major and minor maps. Start with one-minor promotion for simplicity; evaluate a two-survival promotion policy from the measured first/second survival and page amplification. An old object may contain young children for several cycles: cards/remembered owners remain present until rescanned after promotion, not merely until the next mark starts. Rebuild remembered state during full GC and after bulk image/native publication.

Prefer a 512-byte card at first, with owner lookup that includes objects crossing card boundaries. A dirty card is a range of **slots**, not “objects whose headers happen to start on this card”. Remember whole ambiguous raw owners when necessary. Typed blocks may mix ages, so a block-wide old flag alone is unsound. Promotion must enumerate the promoted object’s outgoing young references and enter its cards/weak registrations; the old-to-young edge may have been created while the destination was still young and therefore generated no old-store event. Include stable string headers/intervals, symbol cells and off-heap root slots. Keep weak entry cards in their own channel. Pins retain addresses and trigger the same traversal as full GC; image stores use the same barrier contract.

Expected barrier cost: the +11/+7/+5 Ir kernel is a **lower-level measured reference**, with additional NeLisp ownership/ABI cost to be measured. A reasonable implementation gate is a measured full generated barrier, not a promised 11 Ir ceiling. Normal calls that never mutate pointers must have no added setup work.

Expected pause: simply skipping old tracing **does not remove the young dead-header walk**. In gcl, nearly all ~8.8 million generic headers are young garbage; the rechecked 28.44 ms generic sweep remains, and the old ~23.5 ms start-index fill gap is not removed by sticky bits. An incremental/persistent start index, generation-separated free lists and reclamation by young allocation extents are prerequisites for a much shorter minor. For a collector retaining the existing header/index passes, use **roughly 70–110 ms as a provisional gcl planning band**, anchored by those existing pass costs and residual root/weak work; it is not a measured minor or a guaranteed upper bound. With those passes replaced by validated persistent metadata and bulk reclamation of empty young extents, **10–40 ms is a design target**, conditional on the measured small live/remembered footprint and bounded roots/weak work. Reject either band if a prototype measures otherwise. Typing/font-lock have different footprints; do not scale those gcl bands into claimed pauses for them. No validated numeric minor-pause prediction is available for them: the measured full pause is a comparison budget, and a bad minor can even exceed it. Actual prototype timing is required.

A monotonic bump nursery made of non-moving extents is useful even without copying: sort/index young **live** owners, reclaim dead gaps/empty extents without visiting each dead header, and promote live survivors while preserving starts. Handle spanning and large objects explicitly. Reusing the current global free buckets and clearing/rebuilding them on every minor would forfeit this benefit or corrupt old free space.

### (b) Copying nursery with pinning — defer

The same remembered heap/root/weak coverage is required. Conservatively discovered owners and all objects exposed by raw/interior pointers must be pinned **before** deciding to evacuate. Use a non-moving pinned subspace or pin whole allocation pages, update every precise reference/constant/cache/weak entry, and preserve object identity. A forwarding pointer cannot repair an unrewritable conservative interior address. Boot/old storage remains non-moving. Strings additionally have independently moving sdata and pinning rules.

Barrier cost is at least the same store barrier reference; a target-range test or forwarding/read barrier adds work, and the compiler/register/root-map audit is substantially larger. No honest single Ir number for those additions exists yet.

Pause is the root/remembered/weak work plus live copying and pinned-fragment handling, offset by cheap nursery reset. The surviving cohort is small, so copy bandwidth alone looks attractive, but the census does **not** measure pin frequency, transitive pin closure or precise update coverage. Therefore **no defensible numerical minor-pause prediction is established for this option (a bad implementation can exceed Tfull)**. Use the 10–40 ms gcl target only as a shared aspiration after measuring pins; do not advertise copying as faster than (a). A prototype needs bytes/objects pinned by reason and minimum pin-page retention before it can be selected.

### (c) Linux soft-dirty pages plus a non-moving nursery — useful completeness oracle/fallback

Clear soft-dirty state at a stopped GC boundary, then read bit 55 of the process's pagemap at the next boundary for pages holding old objects. Old dirty pages form a conservative **4 KiB** remembered range. This records inline, dynamically loaded, raw, byte and OS writes which the static MOV probe can miss. Enumerate old roots separately; preserve the same generation, weak, finalizer and image rules as (a). Never interpret a dirty weak table page as strong reachability of its entries.

The per-store **user-space** added Ir is zero; the first write to a clean PTE/page has kernel fault/bookkeeping cost, and clearing/re-reading maps has a per-cycle cost. Zero Ir does not mean zero wall cost. This round records the dirty old-page counts and work-time comparison; repeated/paired fault and map-reset overhead needs a prototype-specific measurement. Soft-dirty supports a diagnostic oracle on this Linux host, not a portable GC guarantee. Check pagemap access, swapped/missing entries, VMA splits, new mappings, unmaps/address reuse, huge-page behavior, kernel-copy paths and all supported kernels. Missing coverage or read failure must force a full collection. Non-Linux targets require a software barrier or an independently implemented page-protection handler.

Pause is option (a)'s non-moving young work with 4-KiB dirty ranges and pagemap I/O instead of software cards. The observed dirty-page table supplies the scan footprint, but no measured minor time exists. The 70–110/10–40 ms gcl bands retain the same qualifications; kernel overhead and false dirty pages can make this worse. A comparison based only on its zero user-space Ir would be invalid.

## Recommendation, everyday effect and risks

Proceed with **(a)**, using (c) as an independent dirty-page witness on Linux while bringing barriers up. Keep (b) behind a separate precise-roots/pinning design. This recommendation selects the correctness/portability architecture; it does not claim this census proves an end-to-end speedup.

The immediate payoff is avoiding repeated traversal of the old graph. Allocation volume and almost entirely dead young storage also make **bulk young reclamation and eliminating full start-index rebuilds** necessary parts of the design, rather than optional polish. The census is not evidence that copying, sticky bits alone or a card table alone fixes the mutator's expensive Org operations.

The everyday timing table above separates automatic collections from the explicit forced-GC cycles. At unchanged scheduling, **rows with no automatic GC gain zero mutator time from a faster minor and pay whatever barriers they execute**. Explicit `gcl`/`gct`/`mark1-gc` collections stay major; they do not become a 10-ms row merely by renaming the collector. Earlier minors may reduce a later major's heap, but that requires a changed, measured cadence and a matched retained-state comparison.

Potential beneficiaries when automatic collection actually occurs are long `fl`, `indreg`/`indreg2x`, Org `ofv`/`ogc`/`oxh`/`oag`, repeated typing/undo and sustained allocation/parse workloads. The census directly covers synthetic font-lock, typing and gcl only, not measured predictions for every named row. Allocation-heavy rows may spend less time paused but still allocate the same number of temporary views. Direct pointer-mutating rows (`setcar`/`setcdr`, destructive list operations, hash insertion/rehash, symbol binding, property/marker/overlay updates, VM argument/frame changes, native installation) pay barriers even when no GC occurs. Read-only arithmetic, search or motion should pay no new setup work. Initialization stores can be omitted only under the proof above. Do not infer that all regex/motion rows are free of indirect Lisp bindings/cache writes.

The evidence table gives observed per-window stores/s and remembered footprints, and a **ceiling from deleting all observed automatic GC time**, not a delivered speedup. For a hypothetical automatic collection substituted at the same boundary, a pause saving `Tfull - Tminor` can be divided by the measured work+pause interval; subtract the **complete** barrier cost. The partial candidate-store counts cannot determine that total tax. Consequently there is no defensible positive numerical promise for unmeasured everyday rows yet.

Main risks are incomplete native/raw/root barriers, false roots and pinned raw owners, old weak tables with young endpoints across multiple minors, missing GNU finalizer ordering, boot payload mutation, stale allocation starts after split/coalesce/reuse, mixed-age typed blocks, global free-list rebuilding, collector metadata dirtying the page oracle, and poor cache/locality or barrier cost in allocation-heavy native code. Treat source/ABI/cache changes as a coordinated rollout; do not mix old unbarriered native units with an enabled minor collector. Major-only fallback must be safe and cheap to select.

## Staged landing plan and independently gateable exits

No stage below is landed by this document. Each stage stays disabled by default until its own exit passes; do not change default cadence in a metadata/barrier-only stage.

| Stage | Change | Required exit gate |
|---|---|---|
| 0 — census closure | Replace/augment the partial MOV trace with a complete compiler/IR publication census (including runtime-loaded code, roots, smaller/bulk stores and all targets); add allocation identities and interval-owner attribution where current scalar shapes cannot distinguish them. Measure pins and full generated barrier overhead. | Same three synthetic workloads, allocation/birth-survival reconciliation, counted rejected/missing stores, mutation controls, repeatable matched timing. No extrapolating static-site coverage into event coverage. |
| 1 — metadata only | Persistent allocation starts/owners, ages and nursery extents; integrate bump/split/coalesce, typed pools, string mappings, reuse, cold image and chunk reclaim. Collector remains full. | Cross-check every indexed owner/interior pointer against the slow walk; address-reuse and spanning-object mutation controls; all current full-GC fixtures unchanged; metadata-only timing gate. |
| 2 — barriers and remembered roots only | Add typed publication IR/API and common helpers; annotate bulk/root/weak publications; regenerate all baked/FX/native units and verify compatibility. Collector remains full. | Software remembered ranges cover all independently reconstructed old-to-young edges on dirty old pages; byte/scalar-only dirty pages need not have cards. Allow documented extra cards. Every omitted-family mutation fails. Measure baseline/candidate mutator Ir and elapsed on 3–5 shared rows, then complete self-gate, no new regressions. |
| 3 — shadow minors | Compute minor reachability without reclaiming. Always perform the independent full shadow mark before real full GC. Finalizer presence uses full path. | Zero missing young survivors/weak decisions across stress, weak24, GNU56, buffer21, par corpus, image/native/threads and reuse; nonzero executed case counts and negative controls. |
| 4 — opt-in non-moving minors | Reclaim only young memory with generation-separated free lists/extent handling; conservative/metadata failures fall back before mutation. Explicit GC stays full. | Every-minor shadow oracle; GC counters/cadence and no-auto controls; finalizers force full until separately gated; weak-root diagnosis on failures; bounded retained/RSS/virtual memory. |
| 5 — nursery reclamation and tuning | Remove full young header/index walks using proven start metadata and bulk empty-extent/dead-gap reclamation; tune nursery size and promotion after 1 vs 2 survivals. | Three-workload paired minor/major timing, p50/p95/max pauses, work per second, allocation and remembered/pin bytes. Meet an agreed interactive pause target without slowing shared non-GC rows; long-session major frequency and retention limits. |
| 6 — finalizer and weak policy completeness | Integrate GNU doomed-finalizer order, resurrection/once/error rules, persistent weak-young registry and all four modes. | Differential GNU tests, including finalizer function keeping a weak key alive, cross-generation reverse chains, old-table multi-minor survival and callback allocation/re-entry. Full fallback remains available. |
| 7 — default enablement | Enable only supported artifact/architecture combinations with a compatible native-code ABI. | Fresh complete lane self-gate, major-only control, independent review in an authorized separate context, long editing/font-lock/undo soak and tested rollback. No claim based on an old status receipt. |
| Separate research | Optional copying nursery/pin islands or a platform page-write backend. | Independent precise-root/update proof, pin census, mutation oracle, all above semantic and performance gates; not bundled into the first non-moving landing. |

The principal unresolved evidence items are explicitly visible in stage 0: exact complete event rates, interval ownership rather than raw/list storage counts, pins, and generated NeLisp barrier/minor wall cost. The supplied tables are useful measurements and bounds; they are **not** a completed proof of profitability or barrier completeness. Keep the design in review/draft state until those exits pass.
