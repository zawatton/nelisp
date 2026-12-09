# Regexp instruction census

The NeLisp baseline is `c061624151c95de4966dbc107c4bcec388e739ae`, the native assertions branch fast-forwarded onto r104 (`af90c0045`). The oracle is GNU Emacs 31.1 built without native compilation from `a360712c9d272d950d8d8255ef74570f7e90b7d9`. The fixture is the checkout's 338,196-byte `vendor/emacs-lisp/subr.el`.

## Method

Both runtimes byte-compile the same workload and loop from `regexp-parity1.el`. Each run checks its warm-up and final result. Warm-up executes the shape once with `i = -1`, so P3 measures a new pattern at `i = 0`. The P1 form follows the brief exactly. The existing `prl` row also calls `looking-at` before each replacement.

Valgrind 3.24.0 Callgrind ran each workload in a fresh process on CPU 3 with `--compress-pos=no --compress-strings=no`. Each figure subtracts `N=0` from `N=1`. Exclusive instructions are counted at the executing symbol and exclude call-edge costs. Lisp bytecode that shares evaluator symbols is identified by tracing the route independently. The instruction deltas also include loop, buffer-switch and result-check instructions. Small deltas can include startup or allocator differences between processes.

To reproduce from the repository root, set `REGEXP_ROW=P1` through `P9` and run each command with `REGEXP_N=0` and `REGEXP_N=1`. Prefix the commands with `taskset -c 3 valgrind --tool=callgrind --compress-pos=no --compress-strings=no --callgrind-out-file=OUT` and use a different output file for each run.

```sh
emacs-31.1 -Q --batch -l bench/census/regexp-parity1.el -f regexp-parity-main

target/nelisp --cold-load-from build/nemacs-runtime.dump --eval \
  '(progn (nemacs-runtime-dump-reinit)
          (load (expand-file-name "bench/census/regexp-parity1.el") nil t t)
          (regexp-parity-main)
          (kill-emacs 0))'
```

The NeLisp binary SHA-1 is `f622065d062c6bcc91a7bc5f3eafa0c89aafa2de` and its baked dump SHA-1 is `d0867fe41893f99527324c0347868bb779daed57`. Callgrind emitted hexadecimal function names for the NeLisp ELF. These were resolved with `nm -n target/nelisp` and the `nc_NNNN` registrations in `lisp/nelisp-fxir-native-data.el`. GNU inline source locations were combined under their enclosing function.

## Routes and instruction counts

GNU's compilation column gives exclusive `compile_pattern` and `re_compile_pattern` Ir. Those functions are at `src/search.c:199` and `src/regex-emacs.c:5340` in Emacs 31.1. `re_search_2` is at `src/regex-emacs.c:3408`. Costs in the rightmost column are exclusive and show the executing functions with the largest relevant deltas.

| Row | NeLisp route | NeLisp Ir | GNU Ir | GNU compilation Ir | GNU `re_search_2` Ir | NeLisp cost centres |
|---|---|---:|---:|---:|---:|---|
| P1 | `nlre--nat-bsearch` (`lisp/nelisp-stdlib-regexp.el:3610`) searches one snapshot. Edits invalidate it and `nlre--window-search` (`:4351`) handles the subsequent searches. Its Lisp path invokes the native starter scan as well. | 866,708,229 | 24,335,546 | 27,028 / 0 | 14,833,299 | `m5_rx_search` (`scripts/nelisp-standalone-build.el:79551`) 113,401,629, `nlre--match-list` (`lisp/nelisp-stdlib-regexp.el:2479`) 83,049,474, `nlre--match-atom1` (`:2386`) 35,091,768, `m5_rx_scan` (`scripts/nelisp-standalone-build.el:79650`) 20,890,392. |
| P2 | `nlre--nat-cache-entry` (`lisp/nelisp-stdlib-regexp.el:3232`) has a cached decline. Both the assertion and syntax-class routes decline. `nlre--string-match-lisp-1` (`:3915`) evaluates the set against ASCII through the portable matcher. | 3,650,507 | 1,856 | 202 / 0 | 696 | `wf_bytecode_execute_frame` (`scripts/nelisp-standalone-build.el:31254`) 909,685, `wf_bytecode_w_fast_run` (`:29103`) 773,458, `wf_bytecode_w_function` (`:27783`) 324,714, `nlre--set-match` (`lisp/nelisp-stdlib-regexp.el:1927`) 300,328. |
| P3 | `nlre--nat-cache-entry` (`lisp/nelisp-stdlib-regexp.el:3232`) misses and `nlre--nat-compile` (`:3132`) invokes `nlre--compiled-pattern-slow` (`:534`) before building a VM program. Matching then uses the native VM. | 1,318,018 | 7,204 | 403 / 359 | 264 | `m5_fx_run_body` (`scripts/nelisp-standalone-build.el:35477`) 189,728, `wf_bytecode_w_fast_run` (`:29103`) 144,766, `m5_fx_call_subr_resolved` (`lisp/nelisp-cc-fx-call-primitives.el:2089`) 97,896, `bf_aset_unibyte_string_w` (`scripts/nelisp-standalone-build.el:39780`) 29,808. |
| P4 | `nlre--nat-sm` (`lisp/nelisp-stdlib-regexp.el:3525`) runs a cached native folded set program. There is one VM call and the class fallback is unvisited. | 60,536 | 3,230 | 195 / 0 | 171 | `m5_fx_run_body` (`scripts/nelisp-standalone-build.el:35477`) 4,590, `nlre--nat-sm` (`lisp/nelisp-stdlib-regexp.el:3525`) 1,624, `m5_fx_env_ok` (`scripts/nelisp-standalone-build.el:34623`) 1,444, `wf_bytecode_execute_frame` (`:31254`) 1,289. |
| P5 | The anchored class prefilter `nlre--sm-quick` (`lisp/nelisp-stdlib-regexp.el:4811`) returns the continue sentinel on an ASCII hit. `nlre--nat-sm` (`:3525`) returns the native match. | 26,830 | 1,653 | 189 / 0 | 180 | `m5_fx_watch_shape` (`scripts/nelisp-standalone-build.el:34522`) 1,917, `m5_fx_prepared_rec` (`:34542`) 1,758, `nlre--nat-sm` (`lisp/nelisp-stdlib-regexp.el:3525`) 1,331, `nlre--sm-quick` (`:4811`) 1,201. |
| P6 | Default folding skips the unanchored literal quick plan in `nlre--sm-quick` (`lisp/nelisp-stdlib-regexp.el:4811`). `nlre--nat-sm` (`:3525`) uses the cached native program. | 18,112 | 1,679 | 208 / 0 | 290 | `nlre--nat-sm` (`lisp/nelisp-stdlib-regexp.el:3525`) 1,624, `m5_fx_watch_shape` (`scripts/nelisp-standalone-build.el:34522`) 1,283, `m5_fx_prepared_rec` (`:34542`) 1,172, `nlre--string-match-entry` (`lisp/nelisp-stdlib-regexp.el:4866`) 649, `m5_rx_scan` (`scripts/nelisp-standalone-build.el:79650`) 555. |
| P7 | First use warms the program and defers a full snapshot. The measured second use builds it and runs the anchored VM via `nlre--nat-looking-at-program` (`lisp/nelisp-stdlib-regexp.el:3679`). Later calls can reuse the snapshot. | 413,088 | 6,443 | 195 / 0 | 0 | `nl_gb_substring` (`lisp/nelisp-cc-fx-call-primitives.el:545`) 264,670, `m5_fx_watch_spine` (`scripts/nelisp-standalone-build.el:34506`) 10,098, `m5_fx_run_body` (`:35477`) 8,770, `nlre--nat-looking-at-program` (`lisp/nelisp-stdlib-regexp.el:3679`) 1,663. |
| P8 | `nlre--nat-bsearch` (`lisp/nelisp-stdlib-regexp.el:3610`) reuses the warm snapshot. The native first-byte scan rejects most bytes one at a time. | 12,321,598 | 607,718 | 0 / 0 | 0 | `m5_rx_scan` (`scripts/nelisp-standalone-build.el:79650`) 12,177,496, `m5_rx_run` (`:79364`) 19,594, `m5_fx_watch_spine` (`:34506`) 9,507. |
| P9 | `nlre--nat-bsearch` (`lisp/nelisp-stdlib-regexp.el:3610`) and `nlre--nat-forward-text` (`:3593`) reuse the warm snapshot. Native scanning skips to line starts and publishes 282 grouped matches. | 11,499,551 | 17,749,833 | 25,575 / 0 | 12,732,867 | `m5_rx_scan` (`scripts/nelisp-standalone-build.el:79650`) 3,860,585, `m5_rx_run` (`:79364`) 1,439,992, `nlre--nat-bsearch` (`lisp/nelisp-stdlib-regexp.el:3610`) 536,256, `nlre--nat-publish` (`:3489`) 413,976. |

GNU P7 enters `looking_at_1` (`src/search.c:264`) and `re_match_2` once. GNU P8 enters the trivial-regexp search in `search_buffer` (`src/search.c:1518`) and spends 599,855 exclusive Ir in `boyer_moore` (`:1762`). GNU P1 calls `re_search_2` 299 times and `Freplace_match` (`src/search.c:2344`) 298 times. GNU P9 calls `re_search_2` 283 times.

The P1 trace counted one full snapshot and 298 windowed searches, including the final miss. The trace counted 12,588 native execution attempts across the initial search, the windowed lookups and their starter scans. The existing `prl` gate also repeats an anchored recheck and exercises the second-use snapshot path that P1's form omits. P2's cache hit avoids re-parsing and still leaves 13 ASCII candidates for the table-aware range walk. P4 and P5 did not invoke the syntax-property safety scan on this fixture. P9 executes fewer instructions than GNU locally and still takes longer in wall time.

## Local baseline wall times

The coordinator's `premise-measure.sh` and CPUs 12/14 were unavailable in this checkout and container. These are five alternating low/high pairs on CPU 4 with the trip counts in `regexp-parity1.el`. Each estimate is the median of `(elapsed_high - elapsed_low) / (high - low)`. P1 and P9 both validate the number of matches.

| Row | NeLisp ns/step | GNU ns/step | NeLisp / GNU |
|---|---:|---:|---:|
| P1 | 203,286,963 | 2,394,649 | 84.89× |
| P2 | 393,523 | 94.0 | 4187.01× |
| P3 | 356,698 | 734.6 | 485.60× |
| P4 | 9,192 | 252.1 | 36.47× |
| P5 | 1,879 | 107.5 | 17.48× |
| P6 | 1,470 | 135.3 | 10.86× |
| P7 | 5,507 | 590.2 | 9.33× |
| P8 | 1,951,637 | 407,832 | 4.79× |
| P9 | 1,955,200 | 1,448,195 | 1.35× |
