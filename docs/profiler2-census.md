# Profiler census on r58

This report covers Step 1 at `5ba1637bce82c268bfda7ce3120220d0d6199262`. The historical advice-on figures of 182 ms and 384 ms imply 2.11× for that run. The historical profiler1 package-load validation reported 3.43× for source and 3.48× for bytecode. On r58, the exact profiler took 2.75× for Org from bytecode, 2.40× for Evil from bytecode and 3.03× for the expansion pass. The baked runtime ran the GNU profiler UI with empty logs in every mode. [Historical package validation](profiler1-validation.md)

## NeLisp activation profiler

### Measurement

The benchmark uses the Linux x86-64 dynamic reader and a baked runtime built directly from r58 with its checked-in native row tables. The host is an Intel Xeon Platinum 8573C. Both modes use the same executable, dump, Lisp inputs and scratch home, with each timed process pinned to a logical CPU. The enabled runs set `NELISP_PROFILE` to a new snapshot path. The plain runs leave it unset. The workload timer excludes startup and the exit snapshot. Process wall time includes both. Rendering ran separately with `python3 tools/dev/nelisp-profiler.py render SNAPSHOT REPORT`. A third mode writes to `/dev/null` as an output control.

I used the seven checked-in Embark keymap gate rows and the nine evaluator micro rows as the speed-gate workload set for this census. Keymap rows use the GNU 31.1 byte-compiled versions of `embark-load-ir-{dv,dn,dp,ks,vv,vn,vp}`, with `text-mode` loaded and GC threshold raised before timing 500 iterations. Evaluator rows use the iteration counts and result checks in `measure.el`, with FX disabled for the tree rows as in its runner. The advice rows use 100,000 calls to an increment function via `funcall`, with and without a named pass-through `:around` advice. They are an independent comparison because the original advice harness was unavailable. [Keymap gate](../bench/embark-load-ir.el) · [Evaluator driver](../tools/ai/tree-eval/measure.el) · [Evaluator runner](../tools/ai/tree-eval/run.sh)

Org uses the installed GNU Emacs 31.1 `org.elc`. Evil uses GNU 31.1 bytecode from Evil `76e094309f615594ced89afa7b32c2051715b402` and goto-chg `72f556524b88e9d30dc7fc5b0dc32078c166fda7`. Both timed forms call `require` from an initially absent feature and verify the provider through `load-history` and `symbol-file`. The expansion row reads all 52 top-level forms of the public GNU `pcase.el` before timing one `mapcar` of `macroexpand-all` over those forms. [Public source](../vendor/emacs-lisp/emacs-lisp/pcase.el)

### Wall time

These are medians of five interleaved rounds per row. Each round randomized plain, file and null output. The paired ratio is the median of the five file/plain workload ratios. Accounting is the profiler's own elapsed total inside accounting windows for the entire process. The package and macroexpand figures use a repeat cohort with less concurrent work. The earlier cohort measured 2.24× for Org, 2.20× for Evil and 2.99× for expansion.

| Workload | Pairs | Plain work ms | Profiled work ms | Paired ratio | Plain / profiled process ms | Accounting ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `keymap-dv` | 5 | 1.53 | 3.34 | 2.18× | 62.6 / 143.8 | 29.2 |
| `keymap-dn` | 5 | 37.63 | 118.16 | 2.77× | 111.2 / 230.2 | 53.8 |
| `keymap-dp` | 5 | 42.49 | 149.99 | 2.83× | 108.7 / 283.9 | 75.9 |
| `keymap-ks` | 5 | 143.61 | 433.34 | 2.93× | 205.0 / 586.8 | 186.3 |
| `keymap-vv` | 5 | 1.79 | 4.68 | 2.72× | 76.2 / 152.1 | 18.8 |
| `keymap-vn` | 5 | 62.73 | 140.21 | 2.35× | 119.4 / 274.6 | 63.4 |
| `keymap-vp` | 5 | 68.33 | 174.71 | 2.69× | 142.3 / 301.2 | 90.1 |
| `advice-off` | 5 | 190.90 | 754.65 | 4.10× | 250.1 / 867.0 | 327.2 |
| `advice-on` | 5 | 359.80 | 1350.52 | 4.22× | 407.3 / 1447.4 | 564.1 |
| `loop` | 5 | 244.55 | 1571.41 | 6.43× | 351.8 / 1817.4 | 737.1 |
| `call` | 5 | 242.82 | 615.11 | 2.61× | 337.9 / 797.2 | 240.5 |
| `setq` | 5 | 2870.19 | 5720.29 | 1.69× | 2977.1 / 5894.2 | 1408.0 |
| `specbind` | 5 | 1782.99 | 3377.15 | 2.08× | 1904.4 / 3626.5 | 987.6 |
| `handler` | 5 | 56.33 | 162.22 | 2.88× | 149.5 / 382.9 | 101.5 |
| `macro-fresh` | 5 | 353.91 | 748.54 | 2.05× | 444.8 / 933.7 | 250.4 |
| `macro-eager` | 5 | 2003.50 | 4091.16 | 2.11× | 2127.0 / 4308.7 | 1241.1 |
| `bytecode` | 5 | 117.53 | 419.10 | 3.49× | 203.1 / 538.4 | 186.8 |
| `native` | 5 | 140.35 | 671.58 | 4.54× | 205.0 / 809.3 | 304.8 |
| `org-elc` | 5 | 848.61 | 2277.52 | 2.75× | 889.7 / 2363.7 | 753.1 |
| `evil-elc` | 5 | 421.22 | 1037.26 | 2.40× | 466.4 / 1116.9 | 331.9 |
| `macroexpand-all` | 5 | 11.60 | 35.72 | 3.03× | 70.1 / 171.6 | 52.3 |

Output to `/dev/null` retained the slowdown. In the repeat cohort, the median null-output workload times were about 2.37 s for Org, 1.04 s for Evil and 36.6 ms for expansion. The advice-on wrapper and its target each recorded exactly 100,000 calls. Among the named self-time leaders were `define-key` for the keymap group, `setq` for the tree loop and `macroexp--expand-all` for expansion. These are baseline ranking checks for a future sampling mode.

### Where the overhead goes

- **Per-call instrumentation.** Entry and matched exit normally take two monotonic timestamps each. On Linux x86-64 these reach the kernel through raw `clock_gettime(CLOCK_MONOTONIC)` syscalls. The hooks also reconcile the shadow activation stack, charge self and child time, classify the final execution tier, and update counters. Calibrating the clock floor adjusts attributed self time. The clock reads still occur. Exact mode can route calls away from some direct fast paths. The snapshot's accounting-window total includes name/edge lookup and counter updates bracketed by clocks. It excludes outer clock and hook instructions, tier hooks and snapshot export. It is a whole-session counter, including startup/reinit, so compare it with the whole-process delta. [Activation accounting](../scripts/nelisp-standalone-profiler.el#L86) · [Linux clock](../scripts/nelisp-standalone-build.el#L53194)
- **Hashing.** On every named entry, `nl_prof_fn` reads and hashes the name bytes with a multiplier of 33, takes a modulo, and linearly probes the function table. Matching candidates compare name bytes. Names are copied only on the first insert. On close, `nl_prof_edge` hashes the caller and callee indices, probes the edge table and updates its count and inclusive time. The compiler inlines these helpers into larger hook bodies, so symbol-level Callgrind self counts include hash work in those bodies. [Name and edge tables](../scripts/nelisp-standalone-profiler.el#L43)
- **Allocation.** One 11 MiB anonymous mapping per session contains the shadow stack, 16,384 function slots and 131,072 edge slots. First touches can fault in pages and first sightings copy bytes into existing slots. The profiler allocates no Lisp objects or new native blocks per instrumented call. This is separate from workload allocation and GC, which can run within a profiled activation. [Session allocation](../scripts/nelisp-standalone-profiler.el#L18) · [Linux mapping](../scripts/nelisp-standalone-build.el#L8246)
- **I/O.** The exit writer opens/truncates the output, writes a 56-byte header and 8 MiB of table storage, and closes the descriptor. It writes 8,388,664 bytes regardless of how many slots the workload used. The driver performs no per-call file writes and the output path does not fsync. Python formatting and TSV output are offline. [Snapshot writer](../scripts/nelisp-standalone-profiler.el#L209) · [Renderer](../tools/dev/nelisp-profiler.py)

At one export per fresh destination, an in-process check of the stopped profiler's export command gave a median of **1.01 ms** to a file and **0.018 ms** to `/dev/null` across 12 exports per sink. The first file export took 15.2 ms. The output was a cached filesystem write. The observed variation makes whole-process file/null subtraction unreliable as an I/O estimate. Offline rendering across the 21 representative snapshots had a median of 150 ms, including Python startup and output.

### Instruction attribution

Callgrind captured workload instructions independently of wall time. The keymap totals subtract the zero-iteration run per mode. Added clock calls count the raw clock wrapper only. The profiler column is the added self instructions inside named `nl_prof_*` functions, including inlined hash work there, divided by added workload Ir. It excludes profiler instructions inlined into evaluator symbols, fast-path effects and kernel instructions. The clock column counts raw-clock calls, so it also captures calls reached through inlined hooks.

| Workload | Plain Ir | Exact Ir | Added Ir | Added clock calls | Named profiler share of added Ir |
| --- | ---: | ---: | ---: | ---: | ---: |
| `keymap-dv` | 3,869,485 | 4,972,950 | 1,103,465 | 4,108 | 83% |
| `keymap-dn` | 142,993,570 | 199,600,580 | 56,607,010 | 212,000 | 62% |
| `keymap-dp` | 163,238,624 | 237,592,761 | 74,354,137 | 288,000 | 55% |
| `keymap-ks` | 344,460,253 | 553,852,255 | 209,392,002 | 916,000 | 50% |
| `keymap-vv` | 4,603,884 | 6,636,063 | 2,032,179 | 8,108 | 68% |
| `keymap-vn` | 157,664,469 | 232,841,693 | 75,177,224 | 292,000 | 59% |
| `keymap-vp` | 177,909,523 | 270,833,874 | 92,924,351 | 368,000 | 54% |
| `org-elc` | 3,518,104,826 | 4,984,844,591 | 1,466,739,765 | 6,651,374 | 40% |
| `evil-elc` | 1,802,618,284 | 2,421,976,945 | 619,358,661 | 2,777,906 | 49% |
| `macroexpand-all` | 59,697,053 | 85,788,049 | 26,090,996 | 111,370 | 55% |
| `advice-on` | 1,114,991,853 | 1,806,552,740 | 691,560,887 | 3,214,322 | 48% |

An instruction-address pass isolated the name hashing, probing and equality loop in `nl_prof_enter` and the edge hash and probe in `nl_prof_close`. Together these blocks executed about 0.49 million instructions in `keymap-dv`, 5.79 million in expansion and 82.5 million with advice on. These counts cover those two copies of the blocks, so they are lower bounds across all inlined sites. First-insert name copying in the same entry block accounted for 140, 1,020 and 127 instructions respectively. This separates the repeated hash and compare work from first-insert copying. The measured calibration floor ranged from 124 to 156 ns. Callgrind charges only the userspace instruction wrapper, so its instruction shares cannot apportion elapsed cost between hashing and kernel clock work.

## GNU `profiler.el` parity

The bare r58 standalone loads the vendored UI with the vendor directory on `load-path`. `profiler-start 'cpu` and `'cpu+mem` signal `void-function profiler-cpu-start`. `'mem` signals `void-function profiler-memory-start`. `profiler-report` and `profiler-stop` signal `void-function profiler-memory-running-p`. The CPU checks in those commands have `fboundp` guards. The standalone native inventory lists all eight primitives and `function-equal` as absent. The Emacs compatibility bootstrap includes the Lisp shims below. Explicitly loading the shim on bare standalone allowed both profilers to start and stop, but the report also encountered a missing window operation in that configuration. [Native inventory](../tools/nelisp-c-primitive-inventory.txt#L919) · [Vendor commands](../vendor/emacs-lisp/profiler.el#L807) · [Compatibility shims](../packages/emacs-lib-core/src/emacs-cc-profiler-1.el)

| Name | Behavior of the NeLisp compatibility provider |
| --- | --- |
| `profiler-cpu-start` | Checks for a positive integer and duplicate start, sets the running flag, and allocates an empty `equal` table. The interval never reaches a timer. |
| `profiler-cpu-log` | Returns an empty table after start and replaces it with an empty one while running. The stopped table is retained on subsequent reads. |
| `profiler-cpu-running-p` | Returns the CPU Boolean. |
| `profiler-cpu-stop` | Clears the CPU Boolean and returns its previous value. |
| `profiler-memory-start` | Checks duplicate start, sets the running flag, and allocates an empty `equal` table. Allocations never reach a sampler. |
| `profiler-memory-log` | Returns an empty table after start and replaces it with an empty one while running. The stopped table is retained on subsequent reads. |
| `profiler-memory-running-p` | Returns the memory Boolean. |
| `profiler-memory-stop` | Clears the memory Boolean and returns its previous value. |
| `function-equal` | Uses `eq`. Separately instantiated closures from the same code therefore lack GNU's grouping semantics. |

`profiler-sampling-interval` is a Lisp variable with default 1,000,000 ns. The UI passes it to CPU start. The compatibility layer validates the value without using it to collect data. The baked bootstrap also declares `profiler-log-size` and `profiler-max-stack-depth` with GNU defaults of 10,000 and 16. The shim starts use the default Lisp hash-table sizing and capture no stack vectors. [Sampling interval](../vendor/emacs-lisp/profiler.el#L39) · [Compatibility variables](../packages/emacs-lib-core/src/emacs-c-vars-gnu.el#L552)

GNU 31.1 uses a POSIX CPU timer delivering `SIGPROF` on this host, confirmed by tracing `timer_create` and `timer_settime`. It takes bounded backtraces and updates a preallocated log in the handler. Other builds can fall back to `ITIMER_PROF`. Its memory mode uses allocation probes with byte weights and intermittent sampling of small allocations. Export builds ordinary `equal` tables with leaf-first stack vectors and integer weights, and drains the internal logs. The vendor UI builds the call tree from those vectors. CPU counters are sample/tick weights. Memory counters represent sampled allocation bytes. [GNU 31.1 profiler implementation](https://git.savannah.gnu.org/cgit/emacs.git/tree/src/profiler.c?h=emacs-31.1) · [Vendor tree builder](../vendor/emacs-lisp/profiler.el#L399)

### Cost relative to GNU

Each mode ran a fresh process on the same engine as its plain control. The common workload was a byte-compiled 500,000-iteration loop that constructs an eight-element list per iteration and stores it in a global sink. The timed workload starts after `profiler-start` and ends before log export, report or stop. The table uses ten GNU rounds and seven NeLisp rounds, with the order shuffled within rounds. The percentages are paired medians. These measurements compare overhead within each engine.

| Mode | NeLisp work ms | NeLisp paired change | GNU work ms | GNU paired change |
| --- | ---: | ---: | ---: | ---: |
| Plain | 111.40 | — | 635.45 | — |
| CPU, 1 ms | 109.88 | −1.96% | 665.28 | +3.88% |
| Memory | 112.63 | +0.57% | 644.11 | +0.12% |
| CPU + memory, 1 ms | 111.81 | −1.24% | 687.09 | +3.08% |
| CPU, 0.1 ms | 109.88 | −1.90% | 687.72 | +2.40% |
| CPU, 10 ms | 109.45 | −3.41% | 696.47 | +6.01% |

The elapsed deltas were noisy and their observed ranges included zero in all modes. NeLisp's near-zero workload deltas reflect the absence of collection. In the detailed run, GNU CPU-only returned 5,405, 543 and 54 tick weights at 0.1, 1 and 10 ms respectively, and found the named loop at all three rates. GNU's memory-only log contained three entries totaling 58,161,474 sampled bytes, including the hot loop. The CPU and memory vectors were up to 16 frames. The NeLisp equivalents returned zero entries at every setting.

Median NeLisp start and stop commands were about 1.1–1.2 ms and 1.0 ms. GNU took 0.15–0.26 ms to start and 0.66–3.12 ms to stop, with messages and log capture included in the commands. One active-report observation per mode took 133 ms CPU, 134 ms memory and 158 ms combined on NeLisp, versus 5.8, 5.8 and 5.4 ms on GNU. This includes report construction and switching windows. On the baked NeLisp runtime, `profiler-report` also succeeded after stop and created both report buffers with zero log rows. Before a fresh run it signaled `No profiler run recorded`. In the bare runtime with only the shim manually loaded, the window switch signaled `void-function switch-to-buffer-other-window`.

## Existing hook points for Step 2

The census used the base revision's hooks. If the sampler uses a safe-point design, first try the common N4 records and keep polling state in profiler-owned storage. A signal handler would need a safe way to read the published stack and avoid dereferencing moving Lisp objects.

| Purpose | Base file and line |
| --- | --- |
| Shared activation entry and exit | `scripts/nelisp-standalone-build.el:70126` (`nl_n4_push`), `:70169` (`nl_n4_push_words`), `:70308`–`:70351` (finish/restore) |
| Tree fast path that writes its own activation | `scripts/nelisp-standalone-build.el:73978`, `:73990` |
| Bytecode paths that publish or restore frames separately | `scripts/nelisp-standalone-build.el:28543`, `:28575`, `:28593`, `:29323`, `:29443`, `:29540`, `:30539`, `:30612`, `:31948` |
| Native FX frame and tier emission | `lisp/nelisp-cc-fxir-native.el:1968`, `:1976`, `:2027` |
| Driver lifecycle and Lisp control | `scripts/nelisp-standalone-build.el:2201`, `:65296`, `:64958`, `:15020`, `:44764` |
| Candidate for memory-profiler allocation accounting | `scripts/nelisp-standalone-build.el:1832` (`nl_alloc_bytes`) and `:11289`–`:11324` (allocation-debt budget). Check typed and inline allocators before claiming coverage. |

The exact path currently gates some direct-call fast paths on profiler inactivity at `scripts/nelisp-standalone-build.el:33853`, `:35024`, `:35039`, and `:72707`. Keep CPU sampling out of those exact-mode guards. A runtime check for memory collection belongs at the existing allocation seam if measurement shows that it stays inside the disabled instruction budget. CPU and memory logs can share offline vector/counter export. No loader or GUI hook is indicated by this census.

## Reproduce

Build with the repository's pinned GNU 31.1 toolchain. This census used the checked-in r58 native row catalog directly. No row regeneration or runtime changes are needed.

```sh
make standalone-reader-dynamic
make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=. \
  NELISP_BIN="$PWD/target/nelisp-dynamic" EMACS="$EMACS --batch"
```

Use one fresh process per run with `NELISP_HOME` set to the repository and an empty scratch home. For bytecode requires, put the Org, Evil and goto-chg directories on the load path before the first action. The example runs Org. Use the Evil directories and require Evil for its corresponding run.

```sh
env -u NELISP_PROFILE target/nelisp-dynamic --cold-load-from build/nemacs-runtime.dump \
  -L "$ORG_ELC_DIR" --eval '(nemacs-runtime-dump-reinit)' \
  --eval "(let ((start (float-time))) (require 'org)
            (princ (- (float-time) start)))"
NELISP_PROFILE="$SCRATCH/org.snapshot" target/nelisp-dynamic \
  --cold-load-from build/nemacs-runtime.dump \
  -L "$ORG_ELC_DIR" --eval '(nemacs-runtime-dump-reinit)' \
  --eval "(let ((start (float-time))) (require 'org)
            (princ (- (float-time) start)))"
python3 tools/dev/nelisp-profiler.py render "$SCRATCH/org.snapshot" "$SCRATCH/org.txt"
```

For the evaluator rows, set `TREE_BENCH_ROW` and `TREE_BENCH_MICRO` and load `tools/ai/tree-eval/measure.el` after reinit. The keymap instruction counts use Callgrind 3.24 with the client's zero/dump requests around the row and subtract the same mode's zero-iteration run. Package and expansion instruction counts bracket the same workload as the elapsed timer. [Callgrind client](../tools/ai/word-heap-frames-ir-probe.el) · [Keymap gate procedure](../bench/embark-load-ir.el)

For GNU parity, load `profiler`, set `profiler-sampling-interval` if needed, start the requested mode, run the allocation loop, and capture the running flags and logs before calling `profiler-stop`. Test reporting in a separate fresh process or export after reporting, since `profiler-report` reads the active logs. Capture the report mode and log counts before inspecting the rendered text.

## Verification

The dynamic binary reported r58 at build time and has SHA-256 `0f358f031902b12cb1540107ba84a788f4c141e4f3a1bcefa2fb3d75422d1e9c`. The runtime dump has SHA-256 `b95822865642dafc998eea4de793ad261a56d923a22bc6940e4865c0bbb84c17`. All 315 timed processes in the table completed, and all 21 representative snapshots rendered to text and TSV. The 105 exact snapshots from those rounds recorded zero dropped edges and zero recovered frames. Named rows coexist with the unattributed bucket.

The repository check on the base already failed in compilation, the Doc 200 census ledger the partial inventory, and the namespace gate. I stopped the mutation stage during a rebuild and verified that its cleanup restored the tracked source. I then stopped the remaining check stages. The census commit contains this report only. Step 2 acceptance, including the disabled-mode Ir ratchet and full parity suite, has yet to be exercised.
