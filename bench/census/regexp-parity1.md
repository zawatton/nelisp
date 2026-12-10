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

## Everyday commands on r106

The untouched control is `a2e390929` with dump SHA-1 `4f1b8f3c6bdbed217bb7d0a25484c80c926113cf`. The gate pins use `d4bcb8d67`, which merges r106 into the first regexp-parity1 push, with dump SHA-1 `e3faee90b80984207e398987e275dcc400f92464`. The existing `rcj` row searches a Japanese buffer for a category run followed by a literal. `rcjs` measures the short string category run. Both runtime builds found 298 literal replacements in the checked-in `subr.el` fixture.

| Row | Trip count | Untouched r106 Ir/step | Merged base Ir/step |
|---|---:|---:|---:|
| `rsr` | 3 | 260,524,381 | 252,592,781 |
| `rcjs` | 2,000 | 314,370 | 314,006 |
| `smd` | 2,000 | 82,746 | 82,564 |
| `gmd` | 2,000 | 65,202 | 65,019 |

The following counts use Callgrind on untouched r106 and GNU 31.1. Each figure subtracts `N=0` from `N=1` for `rsr` and `N=100` for the shorter calls, then divides by N. The `rsr` first-step delta includes a collection and 154,863,775 exclusive Ir preparing its image index in `nl_boot_build`. The three-trip gate amortizes that cost. Inclusive edges below include their callees and overlap when one calls another.

| Row | NeLisp Ir/step | GNU Ir/step | NeLisp route and cost centres | GNU cost centres |
|---|---:|---:|---|---|
| `rsr` | 863,410,665 | 6,442,732 | `nlre--nat-bsearch` (`lisp/nelisp-stdlib-regexp.el:3705`) falls back through `nlre--search-forward-entry-lisp` (`:5057`) after each edit. Searching takes 117,167,440 inclusive Ir inside that retry, with 299 calls to `nelisp-buffer-string` (`scripts/nelisp-stdlib-prelude.el:13174`) taking 93,412,824 inclusive Ir. `nl_gb_substring` (`lisp/nelisp-cc-fx-call-primitives.el:545`) takes 86,322,096 exclusive Ir across snapshots and match slices. `replace-match` (`scripts/nelisp-stdlib-prelude.el:19823`) takes 81,521,109 inclusive Ir. The low-level edit calls take 1,677,811 inclusive Ir in `nl_gb_delete_text` (`lisp/nelisp-cc-fx-call-primitives.el:843`) and 348,928 in `nl_gb_insert_run` (`:637`). | `Fsearch_forward` (`src/search.c:2218`) takes 4,207,551 inclusive Ir, including 1,157,753 exclusive Ir in `boyer_moore` (`:1762`). |
| `rcjs` | 314,770 | 30,062 | The native VM declines category instructions. The portable scanner in `nlre--string-match-lisp-1` (`lisp/nelisp-stdlib-regexp.el:4016`) retries at successive start positions. `nlre--match-list` (`:2479`) uses 12,819 exclusive Ir and `nlre--match-atom1` (`:2386`) uses 5,891. Evaluator dispatch accounts for 27,456 exclusive Ir in `m5_fx_run_body` and 24,924 in `wf_bytecode_w_fast_run` (`scripts/nelisp-standalone-build.el`). | `re_search_2` (`src/regex-emacs.c:3408`) takes 26,725 inclusive Ir. Fastmap construction and category-table lookups dominate. |
| `smd` | 82,789 | 1,274 | The three pairs miss the two-pair fast path in `emacs-stub--set-match-data-spine-adapter` (`packages/emacs-lib-core/src/emacs-stub.el:1022`), which takes 3,884 exclusive and 79,907 inclusive Ir. The storage backend `nlre--set-match-data-entry` (`lisp/nelisp-stdlib-regexp.el:5069`) takes 24,994 inclusive Ir. `nreverse` and `vconcat` take 2,345 and 1,696 exclusive Ir. | `Fset_match_data` (`src/search.c`) takes 201 exclusive and 356 inclusive Ir. |
| `gmd` | 65,448 | 2,636 | The native matcher publishes three spans via `nlre--nat-publish` (`lisp/nelisp-stdlib-regexp.el:3541`, 2,025 exclusive Ir). `match-data` calls `nlre-match-data` (`:4279`) to flatten the registers and takes 47,870 inclusive Ir. `nreverse` accounts for 1,417 exclusive Ir. | `re_search_2` takes 908 inclusive Ir. `Fmatch_data` (`src/search.c`) uses 173 exclusive Ir. |

On r106, the measured P5 and P6 calls still spend 1,201 and 584 exclusive Ir in `nlre--sm-quick` (`lisp/nelisp-stdlib-regexp.el:4912`), followed by 5,976 and 6,897 inclusive Ir in `nlre--nat-sm` (`:3578`). P7's second call still takes a full snapshot with 264,670 exclusive Ir in `nl_gb_substring`. P4 reaches a cached folded VM program. P3 on untouched r106 still enters the native compiler on each fresh pattern. The merged base already includes the first regexp-parity1 literal compiler shortcut.

## Fresh compilation on init-style patterns

`rfc` prepares 361 regexp and subject pairs before timing, then compiles and matches pair zero during warm-up. The byte-compiled measured loop requests the next pair on every call and checks every result. Each pattern contains a unique counter. The corpus mixes extension alternations generated by `regexp-opt`, auto-mode-style patterns with character classes, and file-handler-style anchored patterns. The last timed pair contains the 70-extension alternation. Pattern generation is identical for `N=0` and `N=360`.

Callgrind measured 9,983,848 Ir per fresh pattern on the merged r106 base and 9,715,848 on untouched r106, compared with 13,644 on GNU 31.1. On untouched r106, `nlre--nat-cache-entry` (`lisp/nelisp-stdlib-regexp.el:3284`) takes 9,666,951 inclusive Ir. Its call into `nlre--compiled-pattern` (`:508`) takes 3,701,637 inclusive Ir, including construction of the portable matching plans. The native program serialization in `nlre--nat-words-string` (`:3108`) contributes to about 994 unibyte `aset` calls per pattern. The native search engine's `m5_rx_search` (`scripts/nelisp-standalone-build.el:79697`) takes 4,499 inclusive Ir. GNU spends 6,056 exclusive Ir in `re_compile_pattern` (`src/regex-emacs.c:5340`), 466 in `compile_pattern` (`src/search.c:199`), and 3,246 in `re_match_2_internal` (`src/regex-emacs.c`).

The red check used the same base binary and compiled a second, equivalent regexp with a noncapturing group around each pattern. Every match still completed. The measured 17,954,266 Ir per step was 79.83% above the pin and failed the self-gate's +0.3% limit.
