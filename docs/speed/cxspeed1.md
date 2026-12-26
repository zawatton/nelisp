# Primitive speed census, part 1

This is local wall time per call in microseconds. `perf stat` and callgrind were unavailable. The byte-compiled driver was run three times in GNU Emacs 31.1 and the runtime, with an empty-loop baseline subtracted. Reusable strings and read-only collections were created before timing; rows marked `*` still include fresh argument construction because those operations mutate their inputs. Ratios are runtime / GNU. “After” includes the original census changes; measured dynamic-build follow-ups for `string-to-number` and `string-search` are listed below because their link mode does not match the census binaries. ELP profiles used 100 calls per shape and report up to three visible instrumented functions with call counts; direct/native work may not appear as a separate entry.

| Function | Shape | GNU μs | Runtime before μs | Runtime after μs | After ratio | ELP top entries |
|---|---|---:|---:|---:|---:|---|
| `concat` | short | 0.024 | 0.294 | 0.294 | 12.2× | concat×100; nreverse×16 |
| `concat` | long | 7.151 | 1.009 | 1.009 | 0.1× | concat×100; nreverse×16 |
| `concat` | multibyte | 0.025 | 0.502 | 0.502 | 20.1× | concat×100; nreverse×16 |
| `substring` | short | 0.062 | 0.461 | 0.461 | 7.4× | substring×100 |
| `substring` | long | 3.195 | 0.744 | 0.744 | 0.2× | substring×100 |
| `substring` | multibyte | 0.067 | 3.902 | 3.902 | 58.2× | substring×100 |
| `string=` | short | 0.032 | 0.231 | 0.231 | 7.2× | string=×100 |
| `string=` | long | 0.035 | 0.412 | 0.412 | 11.8× | string=×100 |
| `string=` | multibyte | 0.031 | 0.284 | 0.284 | 9.2× | string=×100 |
| `string<` | short | 0.030 | 0.428 | 0.251 | 8.4× | string<×100 |
| `string<` | long | 0.037 | 2.624 | 2.487 | 67.2× | string<×100 |
| `string<` | multibyte | 0.028 | 0.444 | 0.226 | 8.1× | string<×100 |
| `compare-strings` | short | 0.055 | 0.523 | 0.523 | 9.5× | compare-strings×100 |
| `compare-strings` | long | 0.296 | 0.657 | 0.657 | 2.2× | compare-strings×100 |
| `compare-strings` | multibyte | 0.104 | 0.817 | 0.817 | 7.9× | compare-strings×100 |
| `string-to-number` | short | 0.188 | 0.877 | 0.877 | 4.7× | string-to-number×100 |
| `string-to-number` | long | 1.478 | 2.018 | 2.018 | 1.4× | string-to-number×100 |
| `string-to-number` | multibyte | 0.093 | 6.256 | 6.256 | 67.3× | string-to-number×100; nelisp-stdlib--digit-value×400; nelisp-stdlib--whitespace-p×100 |
| `number-to-string` | small | 0.065 | 0.598 | 0.598 | 9.2× | number-to-string×100 |
| `number-to-string` | large | 1.557 | 0.661 | 0.661 | 0.4× | number-to-string×100 |
| `number-to-string` | negative | 0.076 | 0.643 | 0.643 | 8.5× | number-to-string×100 |
| `format` | short | 1.726 | 0.674 | 0.674 | 0.4× | format×100 |
| `format` | long | 6.014 | 1.193 | 1.193 | 0.2× | format×100 |
| `format` | multibyte | 0.252 | 3.637 | 3.637 | 14.4× | format×100 |
| `format-message` | short | 1.568 | 8.642 | 8.642 | 5.5× | format-message×100 |
| `format-message` | long | 7.305 | 5.243 | 5.243 | 0.7× | format-message×100 |
| `format-message` | multibyte | 0.268 | 5.548 | 5.548 | 20.7× | format-message×100 |
| `symbol-name` | short | 0.025 | 0.305 | 0.305 | 12.2× | symbol-name×119 |
| `symbol-name` | long | 0.027 | 0.346 | 0.346 | 12.8× | symbol-name×119 |
| `symbol-name` | multibyte | 0.023 | 0.295 | 0.295 | 12.8× | symbol-name×119 |
| `intern` | short | 0.061 | 0.858 | 0.858 | 14.1× | intern×100 |
| `intern` | long | 0.063 | 1.320 | 1.320 | 21.0× | intern×100 |
| `intern` | multibyte | 0.090 | 0.801 | 0.801 | 8.9× | intern×100 |
| `intern-soft` | short | 0.058 | 0.638 | 0.638 | 11.0× | intern-soft×100 |
| `intern-soft` | long | 0.064 | 0.607 | 0.607 | 9.5× | intern-soft×100 |
| `intern-soft` | multibyte | 0.073 | 0.685 | 0.685 | 9.4× | intern-soft×100 |
| `upcase` | short | 1.546 | 2.357 | 2.357 | 1.5× | upcase×100 |
| `upcase` | long | 4.586 | 9.412 | 9.412 | 2.1× | upcase×100 |
| `upcase` | multibyte | 0.250 | 16.392 | 16.392 | 65.6× | upcase×100; nelisp--case-object×100; nelisp--case-prepare-table×100 |
| `downcase` | short | 1.464 | 3.033 | 3.033 | 2.1× | downcase×100 |
| `downcase` | long | 8.495 | 19.993 | 19.993 | 2.4× | downcase×100 |
| `downcase` | multibyte | 1.556 | 36.748 | 36.748 | 23.6× | downcase×100; nelisp--case-object×100; nelisp--case-prepare-table×100 |
| `capitalize` | short | 0.441 | 30.641 | 30.641 | 69.5× | capitalize×100; nelisp--case-object×100; nelisp--case-prepare-table×100 |
| `capitalize` | long | 4.286 | 169.391 | 169.391 | 39.5× | capitalize×100; nelisp--case-object×100; nelisp--case-prepare-table×100 |
| `capitalize` | multibyte | 0.249 | 35.102 | 35.102 | 141.0× | capitalize×100; nelisp--case-object×100; nelisp--case-prepare-table×100 |
| `string-trim` | short | 1.472 | 2.195 | 2.195 | 1.5× | string-trim×100 |
| `string-trim` | long | 4.179 | 3.722 | 3.722 | 0.9× | string-trim×100 |
| `string-trim` | multibyte | 0.371 | 2.160 | 2.160 | 5.8× | string-trim×100 |
| `string-prefix-p` | short | 0.105 | 1.106 | 1.106 | 10.5× | string-prefix-p×100; compare-strings×100 |
| `string-prefix-p` | long | 0.311 | 1.201 | 1.201 | 3.9× | string-prefix-p×100; compare-strings×100 |
| `string-prefix-p` | multibyte | 0.180 | 1.225 | 1.225 | 6.8× | string-prefix-p×100; compare-strings×100 |
| `string-search` | short | 0.038 | 0.251 | 0.251 | 6.6× | string-search×100 |
| `string-search` | long | 0.607 | 5.642 | 5.642 | 9.3× | string-search×100 |
| `string-search` | multibyte | 0.024 | 0.327 | 0.327 | 13.6× | string-search×100 |
| `assoc` | short | 0.026 | 0.275 | 0.275 | 10.6× | assoc×100 |
| `assoc` | long | 0.092 | 0.558 | 0.558 | 6.1× | assoc×100 |
| `assoc` | multibyte | 0.023 | 0.328 | 0.328 | 14.3× | assoc×100 |
| `assq` | short | 1.573 | 0.415 | 0.415 | 0.3× | assq×120 |
| `assq` | long | 0.087 | 0.533 | 0.533 | 6.1× | assq×120 |
| `assq` | multibyte | 0.062 | 0.481 | 0.481 | 7.8× | assq×123 |
| `alist-get` | short | 0.059 | 0.496 | 0.496 | 8.4× | no dynamic call (macro/native or ELP unavailable) |
| `alist-get` | long | 0.111 | 1.186 | 1.186 | 10.7× | no dynamic call (macro/native or ELP unavailable) |
| `alist-get` | multibyte | 0.107 | 1.237 | 1.237 | 11.6× | no dynamic call (macro/native or ELP unavailable) |
| `plist-get` | short | 0.049 | 0.403 | 0.403 | 8.2× | no dynamic call (macro/native or ELP unavailable) |
| `plist-get` | long | 0.317 | 0.437 | 0.437 | 1.4× | no dynamic call (macro/native or ELP unavailable) |
| `plist-get` | multibyte | 0.085 | 0.355 | 0.355 | 4.2× | no dynamic call (macro/native or ELP unavailable) |
| `plist-put` | short* | 1.464 | 1.407 | 1.407 | 1.0× | no dynamic call (macro/native or ELP unavailable) |
| `plist-put` | long* | 13.947 | 7.737 | 7.737 | 0.6× | no dynamic call (macro/native or ELP unavailable) |
| `plist-put` | multibyte* | 1.413 | 1.134 | 1.134 | 0.8× | no dynamic call (macro/native or ELP unavailable) |
| `member` | short | 0.029 | 0.366 | 0.366 | 12.6× | no dynamic call (macro/native or ELP unavailable) |
| `member` | long | 0.085 | 0.424 | 0.424 | 5.0× | no dynamic call (macro/native or ELP unavailable) |
| `member` | multibyte | 0.034 | 0.303 | 0.303 | 8.9× | no dynamic call (macro/native or ELP unavailable) |
| `memq` | short | 0.023 | 0.232 | 0.232 | 10.1× | no dynamic call (macro/native or ELP unavailable) |
| `memq` | long | 0.113 | 0.363 | 0.363 | 3.2× | no dynamic call (macro/native or ELP unavailable) |
| `memq` | multibyte | 0.023 | 0.386 | 0.386 | 16.8× | no dynamic call (macro/native or ELP unavailable) |
| `append` | short | 0.040 | 0.770 | 0.770 | 19.2× | no dynamic call (macro/native or ELP unavailable) |
| `append` | long | 13.594 | 7.899 | 7.899 | 0.6× | no dynamic call (macro/native or ELP unavailable) |
| `append` | multibyte | 0.038 | 0.706 | 0.706 | 18.6× | no dynamic call (macro/native or ELP unavailable) |
| `nconc` | short* | 1.162 | 0.712 | 0.712 | 0.6× | no dynamic call (macro/native or ELP unavailable) |
| `nconc` | long* | 13.701 | 24.667 | 24.667 | 1.8× | no dynamic call (macro/native or ELP unavailable) |
| `nconc` | multibyte* | 1.447 | 0.594 | 0.594 | 0.4× | no dynamic call (macro/native or ELP unavailable) |
| `reverse` | short | 0.075 | 1.056 | 1.056 | 14.1× | no dynamic call (macro/native or ELP unavailable) |
| `reverse` | long | 12.355 | 9.121 | 9.121 | 0.7× | no dynamic call (macro/native or ELP unavailable) |
| `reverse` | multibyte | 1.437 | 0.979 | 0.979 | 0.7× | no dynamic call (macro/native or ELP unavailable) |
| `nreverse` | short* | 0.062 | 1.569 | 1.569 | 25.3× | no dynamic call (macro/native or ELP unavailable) |
| `nreverse` | long* | 17.685 | 23.557 | 23.557 | 1.3× | no dynamic call (macro/native or ELP unavailable) |
| `nreverse` | multibyte* | 0.080 | 1.653 | 1.653 | 20.7× | no dynamic call (macro/native or ELP unavailable) |
| `copy-sequence` | short | 1.284 | 0.968 | 0.968 | 0.8× | no dynamic call (macro/native or ELP unavailable) |
| `copy-sequence` | long | 14.359 | 11.049 | 11.049 | 0.8× | no dynamic call (macro/native or ELP unavailable) |
| `copy-sequence` | multibyte | 0.077 | 1.016 | 1.016 | 13.2× | no dynamic call (macro/native or ELP unavailable) |
| `length` | short | 0.033 | 0.482 | 0.482 | 14.6× | no dynamic call (macro/native or ELP unavailable) |
| `length` | long | 0.167 | 0.454 | 0.454 | 2.7× | no dynamic call (macro/native or ELP unavailable) |
| `length` | multibyte | 0.030 | 0.337 | 0.337 | 11.2× | no dynamic call (macro/native or ELP unavailable) |
| `nth` | short | 0.040 | 0.756 | 0.756 | 18.9× | no dynamic call (macro/native or ELP unavailable) |
| `nth` | long | 0.092 | 0.513 | 0.513 | 5.6× | no dynamic call (macro/native or ELP unavailable) |
| `nth` | multibyte | 0.040 | 0.267 | 0.267 | 6.7× | no dynamic call (macro/native or ELP unavailable) |
| `nthcdr` | short | 0.026 | 0.449 | 0.449 | 17.3× | no dynamic call (macro/native or ELP unavailable) |
| `nthcdr` | long | 0.106 | 0.612 | 0.612 | 5.8× | no dynamic call (macro/native or ELP unavailable) |
| `nthcdr` | multibyte | 0.034 | 0.371 | 0.371 | 10.9× | no dynamic call (macro/native or ELP unavailable) |
| `last` | short | 0.033 | 0.305 | 0.305 | 9.2× | no dynamic call (macro/native or ELP unavailable) |
| `last` | long | 0.205 | 1.645 | 1.645 | 8.0× | no dynamic call (macro/native or ELP unavailable) |
| `last` | multibyte | 0.031 | 0.615 | 0.615 | 19.8× | no dynamic call (macro/native or ELP unavailable) |
| `butlast` | short | 1.336 | 1.972 | 1.972 | 1.5× | no dynamic call (macro/native or ELP unavailable) |
| `butlast` | long | 10.747 | 12.970 | 12.970 | 1.2× | no dynamic call (macro/native or ELP unavailable) |
| `butlast` | multibyte | 1.149 | 1.013 | 1.013 | 0.9× | no dynamic call (macro/native or ELP unavailable) |
| `mapcar` | short | 0.125 | 1.206 | 1.206 | 9.6× | no dynamic call (macro/native or ELP unavailable) |
| `mapcar` | long | 12.579 | 9.281 | 9.281 | 0.7× | no dynamic call (macro/native or ELP unavailable) |
| `mapcar` | multibyte | 0.093 | 1.578 | 1.578 | 17.0× | no dynamic call (macro/native or ELP unavailable) |
| `mapc` | short | 0.096 | 0.859 | 0.859 | 8.9× | no dynamic call (macro/native or ELP unavailable) |
| `mapc` | long | 0.872 | 3.372 | 3.372 | 3.9× | no dynamic call (macro/native or ELP unavailable) |
| `mapc` | multibyte | 0.071 | 0.776 | 0.776 | 10.9× | no dynamic call (macro/native or ELP unavailable) |
| `mapcan` | short | 1.461 | 3.971 | 3.971 | 2.7× | mapcan×5000; mapcar×5004; list×20065 |
| `mapcan` | long | 15.698 | 44.597 | 44.597 | 2.8× | mapcan×5000; mapcar×5000; list×320006 |
| `mapcan` | multibyte | 0.136 | 23.005 | 23.005 | 169.2× | mapcan×5000; mapcar×5000; list×10006 |
| `seq-filter` | short | 3.025 | 6.244 | 6.244 | 2.1× | no dynamic call (macro/native or ELP unavailable) |
| `seq-filter` | long | 21.690 | 66.838 | 66.838 | 3.1× | no dynamic call (macro/native or ELP unavailable) |
| `seq-filter` | multibyte | 2.316 | 4.446 | 4.446 | 1.9× | no dynamic call (macro/native or ELP unavailable) |
| `seq-reduce` | short | 1.824 | 1.674 | 1.674 | 0.9× | no dynamic call (macro/native or ELP unavailable) |
| `seq-reduce` | long | 4.008 | 9.559 | 9.559 | 2.4× | no dynamic call (macro/native or ELP unavailable) |
| `seq-reduce` | multibyte | 3.166 | 1.655 | 1.655 | 0.5× | no dynamic call (macro/native or ELP unavailable) |
| `delete-dups` | short* | 0.226 | 2.418 | 2.418 | 10.7× | no dynamic call (macro/native or ELP unavailable) |
| `delete-dups` | long* | 27.823 | 91.020 | 91.020 | 3.3× | no dynamic call (macro/native or ELP unavailable) |
| `delete-dups` | multibyte* | 0.158 | 1.865 | 1.865 | 11.8× | no dynamic call (macro/native or ELP unavailable) |
| `number-sequence` | short range | 1.397 | 2.227 | 2.227 | 1.6× | no dynamic call (macro/native or ELP unavailable) |
| `number-sequence` | large range | 0.031 | 0.297 | 0.297 | 9.6× | no dynamic call (macro/native or ELP unavailable) |
| `number-sequence` | negative range | 2.600 | 4.681 | 4.681 | 1.8× | no dynamic call (macro/native or ELP unavailable) |
| `cl-loop` | short form | 0.180 | 5.203 | 5.203 | 28.9× | no dynamic call (macro/native or ELP unavailable) |
| `cl-loop` | long form | 14.316 | 15.831 | 15.831 | 1.1× | no dynamic call (macro/native or ELP unavailable) |
| `cl-loop` | list form | 1.575 | 5.424 | 5.424 | 3.4× | no dynamic call (macro/native or ELP unavailable) |

Retained follow-ups improve `string<`, `string-to-number`, and `string-search` in same-link measurements. Each still has a shape slower than GNU, and the census binary rows remain the GNU comparison reference. The table is local evidence, not instruction counts. See [handoff-cxspeed1.md](../../handoff-cxspeed1.md) for comparison rows, profile limits, and native-entry designs still needed.

## Callgrind instruction profiles

Profiles use 300 measured iterations after 20 warmups; counts are local evidence and include runtime dispatch. In order to run the r188d profiler on this r188c branch, its script was copied from `FETCH_HEAD` into `/tmp/cxspeed/tools/ai` and given `--root .`. `perf` remains unavailable. Explicit `valgrind --tool=callgrind` works despite the wrapper's default memcheck check failing.

| Function shape | Instructions/call | Top three visible functions (instructions/call) |
|---|---:|---|
| `substring` multibyte slice | 10,266.6 | `m5_fx_run_body` 1,055; `nl_alloc_bytes` 837; `nl_chunk_try_alloc` 748 |
| `mapcan` 8-element result | 20,824.8 | `wf_cb_lean_call` 2,808; `nconc` 2,390; `wf_mapcar_step` 1,653 |
| `string<` long common prefix | 7,914.9 | `nl_bi_strptr` 3,078; `nl_string_read64` 2,394; `bf_str_lt_bytes` 2,121 |
| `string-to-number` short multibyte | 31,601.6 | `wf_bytecode_w_fast_run` 5,155; `nelisp--string-to-number-walk` 3,616; `wf_bytecode_execute_frame` 2,920 |
| `string-to-number` long | 13,498.8 | `nl_bi_strptr` 5,125; `nl_string_read64` 2,625; `nl_read_int_or_bignum_w` 1,406 |
| `seq-filter` 64-item list | 353,766.4 | `m5_fx_run_body` 40,256; `wf_bytecode_execute_frame` 31,785.6; `nelisp--check-seq-list` 20,858 |
| `seq-reduce` 64-item list | 87,114.3 | `nelisp--check-seq-list` 10,429; `m5_fx_call_subr_resolved` 9,984; `m5_fx_funcall_site_slow` 9,024 |
| `delete-dups` 64-item copied list | 1,015,123.0 | `wf_vmproto_run` 245,305; `delete` 208,626; `wf_eqd` 197,568 |
| `string-prefix-p` short | 6,096.6 | `wf_vmproto_run` 702; `nl_string_read64` 671.1; `wf_arg_word` 642 |

## Rebuilt string-to-number candidate measurement

The change is in `scripts/nelisp-stdlib-prelude.el:nelisp--string-to-number-walk`: inline decimal/alphanumeric decoding removes three per-character helper calls while keeping the selected-radix check. The dynamic reader was rebuilt from the changed source. The comparison row passes 10/10 and `standalone-string-to-number-check.el` passes 932/932.

A byte-compiled 10,000-call loop (empty-loop subtracted, three runs) measured the prebuilt static baseline at 0.637/1.933/4.897 μs and rebuilt dynamic reader at 4.021/1.800/4.060 μs (short/long/multibyte). These binaries have different link modes, so use the figures as local trend evidence only: the changed fallback path is 17% faster for the multibyte case in this run, while the long case changed by 7%; the short fast path is not comparable. The main census remains the comparable source for GNU ratios until equivalent static before/after builds are available.

### Same-link-mode check and decision

A parent-revision dynamic reader was built in `/tmp/cxspeed-baseline` from commit `9fbc0ad61^`; it passed the same ten-case comparison. With the same byte-compiled 10,000-call driver and three runs, parent/candidate medians were short 1.153/5.359 μs, long 2.554/2.474 μs, and multibyte 8.736/4.693 μs. The inline candidate cut the multibyte path by 46% and changed long by 3%, but made the short fast path 4.6× slower. Since the target requires no worse shape and the short regression is repeatable, the inline source change was reverted. The prior cross-link-mode timing paragraph is superseded by this result.

## Isolated multibyte number-prefix helper

The following split candidate keeps `nelisp--string-to-number-walk-core` unchanged and routes multibyte fallback inputs through a separate integer-prefix scanner. Float markers decline to the existing generic walk. The common whole-number/float fast paths do not enter this helper.

| Shape | Parent dynamic μs | Candidate dynamic μs | Change |
|---|---:|---:|---:|
| short `"123.5"` | 1.153 | 1.105 | −4% |
| long `"123456789012345678901234567890"` | 2.554 | 1.575 | −38% |
| multibyte `"123é"` | 8.736 | 4.316 | −51% |

These are three-run medians from the same byte-compiled 10,000-iteration driver and matching dynamic builds. GNU parity is not reached (the original census table remains the GNU reference); the helper is retained because it improves the affected and long shapes without regressing short.

## String-search native scanner update

The fix is in `scripts/native/nk-search.el:m5_string_search_bytes`. After the first-byte scan succeeds, it compares the final needle byte before invoking recursive `m5_strmatch_at`. GNU `src/fns.c:Fstring_search` delegates compatible strings to `memmem`, so the change targets the runtime’s repeated full-prefix check for long near-misses.

| Shape | Parent dynamic μs | Candidate dynamic μs | Change | GNU census μs | Candidate/GNU |
|---|---:|---:|---:|---:|---:|
| short | 0.737 | 0.486 | −34% | 0.038 | 12.8× |
| long common-prefix miss | 5.846 | 1.271 | −78% | 0.607 | 2.1× |
| multibyte | 0.863 | 0.754 | −13% | 0.024 | 31.4× |

Timings are three-run medians from the same byte-compiled 100,000-iteration driver and matching dynamic builds. The comparison row covers 13 cases and matches GNU. The long shape remains slower than GNU.
