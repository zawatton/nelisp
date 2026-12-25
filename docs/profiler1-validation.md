# Profiler validation

The Linux x86-64 baseline was `15357bf48` with the builder-source
bound correction in `7982cc71f`. Both the baseline and profiler build
used the formal two-pass row harvest and the baked runtime and terminal
dumps. Their generated row catalogs were byte-identical. The profiler's
native metadata used 1,409,718 of the 2,261,797 allowed bytes. The 69
native compiler tests, 21-argument math smoke and runtime dump smoke passed.

## Timing

Nine interleaved pairs ran dump reinitialization with profiling disabled
on the same CPU. The baseline median was 65.8 ms (51.1–353.2 ms),
and the profiler build median was 67.6 ms (44.1–99.9 ms). The paired median change was
-4.2 ms, with an observed range of -264.9 to +38.6 ms.
The disabled runtime still checks the active evaluator pointer at instrumented calls.

Three interleaved pairs per package mode timed the same baked binary
with profiling disabled and enabled. Enabled runs include writing
the binary snapshot. Text and TSV rendering ran after timing.

| Package mode | Off median | On median | On/off | Measured accounting windows in table run |
| --- | ---: | ---: | ---: | ---: |
| source | 5.565 s | 19.068 s | 3.43× | 6.350 s |
| elc | 5.021 s | 17.474 s | 3.48× | 5.858 s |

## Synthetic call tree and init replay

The synthetic region called 80,000- and 20,000-iteration loops
50 times each. All nine CPU-pinned runs ranked the longer loop first
and recorded 50 calls on each parent-to-loop edge. The expected work
ratio was 4×. The measured median self-time ratio was 4.00×,
with an observed range of 3.27–4.86× (-18.3% to +21.5% vs. 4×).
The per-segment clock correction ranged from 122 to 136 ns.

The owner’s init file was absent. The repository's
`tools/nelisp-real-init-audit.sh` replayed the `init-smoke` fixture on
the baked dump and completed both forms with zero errors. The startup
profile includes `nemacs-runtime-dump-reinit`.

## Org workload

The workload loaded dash 2.20.0, s 1.13.1 and GNU Emacs 31.1's Org,
then called `org-element-at-point` at 50 positions in a 300,000-byte
UTF-8 Org file containing Japanese text.
GNU CPU samples use a 1 ms sampling interval. NeLisp records elapsed
wall time, calls and edges, so only function names and rankings are
directly comparable.

### Source package loads

All 50 Org queries were recorded. They took 1148.985 ms inclusive. Unattributed activations contributed 258.461 ms of self time.

| Rank | Function | Calls | Self (ms) | Inclusive (ms) | Dominant tier | Native row | GNU top-frame samples |
| ---: | --- | ---: | ---: | ---: | --- | --- | ---: |
| 1 | `nelisp--read-all-from-string-native` | 10048 | 748.015 | 748.015 | subr | no | – |
| 2 | `eq` | 1134194 | 255.633 | 314.028 | subr | no | 8 |
| 3 | `emacs-load--macro-alias-form-p` | 110359 | 217.529 | 2648.730 | native | yes | – |
| 4 | `memq` | 320473 | 204.564 | 204.900 | subr | no | 4 |
| 5 | `consp` | 2061316 | 186.135 | 186.137 | subr | no | – |
| 6 | `cdr` | 1727387 | 177.349 | 213.244 | subr | no | 4 |
| 7 | `nelisp--fxc-comp` | 22626 | 152.165 | 6612.592 | fx | no | – |
| 8 | `not` | 750325 | 149.991 | 221.997 | subr | no | – |
| 9 | `macroexp--expand-all` | 98073 | 139.590 | 11880.876 | bytecode | no | 41 |
| 10 | `nconc` | 24377 | 120.997 | 288.910 | fx | no | – |
| 11 | `car` | 1610984 | 116.134 | 117.485 | subr | no | – |
| 12 | `nreverse` | 44324 | 97.478 | 177.882 | fx | yes | – |
| 13 | `nelisp--fx-ll--same` | 16367 | 93.157 | 180.140 | fx | no | – |
| 14 | `nelisp--rx-exec` | 26237 | 89.181 | 89.181 | subr | no | – |
| 15 | `let` | 23142 | 84.093 | 17654.040 | tree | no | 4 |
| 16 | `length` | 192178 | 79.066 | 79.092 | subr | no | – |
| 17 | `macroexpand-1` | 101192 | 78.148 | 1191.429 | bytecode | no | 12 |
| 18 | `car-safe` | 185528 | 70.942 | 73.465 | bytecode | no | – |
| 19 | `vconcat` | 3058 | 69.452 | 163.134 | fx | yes | – |
| 20 | `nelisp--fxc-emit` | 32674 | 68.635 | 122.546 | fx | no | – |
| 21 | `gethash` | 140323 | 67.486 | 70.188 | subr | no | 4 |
| 22 | `eval` | 29157 | 65.968 | 8576.600 | tree | no | – |
| 23 | `symbolp` | 410838 | 62.494 | 62.674 | subr | no | – |
| 24 | `nelisp--compare-strings-1` | 7732 | 59.599 | 99.243 | fx | no | – |
| 25 | `emacs-load--symbolic-macro-alias-p` | 101766 | 57.888 | 91.537 | native | yes | – |
| 26 | `fboundp` | 363332 | 56.534 | 58.556 | subr | no | 4 |
| 27 | `string=` | 22426 | 56.059 | 124.989 | tree | no | – |
| 28 | `setcdr` | 262621 | 52.605 | 52.805 | subr | no | – |
| 29 | `macroexp-macroexpand` | 98062 | 51.113 | 1241.329 | bytecode | no | 24 |
| 30 | `nelisp-process-wait` | 4 | 50.907 | 50.907 | subr | no | – |
| 31 | `aset` | 103867 | 49.561 | 53.600 | subr | no | 4 |
| 32 | `emacs-keymap-builtins--where-is-visit` | 19298 | 48.905 | 100.063 | fx | yes | – |
| 33 | `nelisp--fx-setq-targets` | 269 | 45.798 | 80.445 | fx | no | – |
| 34 | `backquote-process` | 33611 | 45.628 | 212.389 | bytecode | no | 3 |
| 35 | `nelisp--fx-ll--declared` | 44116 | 42.980 | 689.662 | fx | no | – |
| 36 | `nelisp--fx-ll--walk-list` | 16367 | 42.748 | 4475.177 | fx | no | – |
| 37 | `let*` | 4013 | 42.456 | 7308.968 | tree | no | 8 |
| 38 | `nelisp--fx-ll--walk` | 44116 | 42.441 | 4779.486 | fx | no | – |
| 39 | `string-prefix-p` | 11256 | 38.301 | 158.747 | tree | no | – |
| 40 | `nelisp--casify-fast` | 20444 | 38.274 | 38.274 | subr | no | – |
| 41 | `compare-strings` | 7732 | 37.786 | 137.029 | tree | no | – |
| 42 | `nelisp--fx-boxed-names` | 140 | 37.350 | 96.213 | fx | no | – |
| 43 | `puthash` | 18938 | 36.575 | 160.883 | subr | no | – |
| 44 | `macroexp--all-forms` | 55528 | 35.590 | 9626.856 | bytecode | no | 24 |
| 45 | `nlre--nat-cache-entry` | 13364 | 34.946 | 245.232 | bytecode | no | – |
| 46 | `stringp` | 176413 | 33.723 | 33.723 | tree | no | – |
| 47 | `macrop` | 22940 | 32.944 | 106.764 | bytecode | yes | – |
| 48 | `function` | 7485 | 32.724 | 32.724 | tree | no | – |
| 49 | `nelisp-nc--orig-register-fn` | 267 | 32.537 | 2011.318 | fx | no | – |
| 50 | `featurep` | 227 | 32.192 | 32.193 | subr | no | – |

GNU 31.1 highest sampled frames.
- `read` with 151 samples
- `Automatic GC` with 132 samples
- `require` with 44 samples
- `insert-file-contents` with 44 samples
- `macroexp--expand-all` with 41 samples

### Byte-compiled package loads

All 50 Org queries were recorded. They took 1319.792 ms inclusive. Unattributed activations contributed 231.436 ms of self time.

| Rank | Function | Calls | Self (ms) | Inclusive (ms) | Dominant tier | Native row | GNU top-frame samples |
| ---: | --- | ---: | ---: | ---: | --- | --- | ---: |
| 1 | `nelisp--read-all-from-string-native` | 7240 | 526.223 | 526.223 | subr | no | – |
| 2 | `eq` | 1016967 | 202.065 | 262.452 | subr | no | – |
| 3 | `memq` | 294249 | 178.041 | 178.566 | subr | no | – |
| 4 | `consp` | 1774936 | 165.946 | 165.948 | subr | no | – |
| 5 | `cdr` | 1553751 | 162.241 | 199.460 | subr | no | – |
| 6 | `emacs-load--macro-alias-form-p` | 79410 | 151.241 | 1817.986 | native | yes | – |
| 7 | `not` | 647681 | 143.218 | 203.822 | subr | no | – |
| 8 | `macroexp--expand-all` | 91567 | 141.315 | 11507.815 | bytecode | no | – |
| 9 | `nelisp--fxc-comp` | 20881 | 141.120 | 6419.743 | fx | no | – |
| 10 | `nreverse` | 40709 | 125.757 | 205.489 | fx | yes | – |
| 11 | `nconc` | 22546 | 103.970 | 274.874 | fx | no | – |
| 12 | `car` | 1445195 | 103.933 | 105.291 | subr | no | – |
| 13 | `nelisp--rx-exec` | 27867 | 94.531 | 94.531 | subr | no | – |
| 14 | `let` | 21650 | 81.337 | 19984.959 | tree | no | – |
| 15 | `macroexpand-1` | 94315 | 74.761 | 1207.636 | bytecode | no | – |
| 16 | `nelisp--fxc-emit` | 30119 | 67.304 | 121.132 | fx | no | – |
| 17 | `vconcat` | 2964 | 66.716 | 155.212 | fx | yes | – |
| 18 | `car-safe` | 171860 | 65.582 | 70.133 | bytecode | no | – |
| 19 | `length` | 171774 | 64.320 | 64.349 | subr | no | – |
| 20 | `nelisp--eval-source-string` | 8 | 61.650 | 2900.997 | subr | no | – |
| 21 | `nelisp--compare-strings-1` | 7399 | 58.605 | 98.710 | fx | no | – |
| 22 | `gethash` | 132126 | 58.085 | 60.570 | subr | no | – |
| 23 | `symbolp` | 351270 | 54.906 | 55.109 | subr | no | – |
| 24 | `setcdr` | 252966 | 53.986 | 54.143 | subr | no | – |
| 25 | `macroexp-macroexpand` | 91556 | 53.931 | 1260.442 | bytecode | no | – |
| 26 | `aset` | 103454 | 53.826 | 57.559 | subr | no | – |
| 27 | `fboundp` | 333586 | 51.760 | 52.744 | subr | no | – |
| 28 | `eval` | 24836 | 51.629 | 5265.787 | tree | no | – |
| 29 | `string=` | 22219 | 48.557 | 112.040 | tree | no | – |
| 30 | `nelisp--fx-ll--declared` | 40987 | 47.131 | 707.667 | fx | no | – |
| 31 | `emacs-keymap-builtins--where-is-visit` | 19298 | 44.548 | 94.392 | fx | yes | – |
| 32 | `backquote-process` | 29682 | 41.273 | 195.467 | bytecode | no | – |
| 33 | `org-element-type` | 32341 | 41.249 | 77.560 | fx | no | – |
| 34 | `nelisp-process-wait` | 4 | 40.678 | 40.678 | subr | no | – |
| 35 | `compare-strings` | 7399 | 40.321 | 139.031 | tree | no | – |
| 36 | `nelisp--fx-ll--walk-list` | 15185 | 39.405 | 3189.120 | fx | no | – |
| 37 | `nelisp--fx-ll--same` | 15185 | 39.292 | 73.053 | fx | no | – |
| 38 | `nelisp--fx-boxed-names` | 130 | 38.227 | 82.613 | fx | no | – |
| 39 | `let*` | 3954 | 37.713 | 6700.364 | tree | no | – |
| 40 | `stringp` | 170346 | 37.475 | 37.475 | tree | no | – |
| 41 | `emacs-load--symbolic-macro-alias-p` | 73518 | 37.076 | 59.660 | native | yes | – |
| 42 | `macroexp--all-forms` | 51742 | 36.621 | 9251.058 | bytecode | no | – |
| 43 | `nelisp--fx-setq-targets` | 258 | 36.614 | 65.882 | fx | no | – |
| 44 | `null` | 223739 | 36.106 | 36.109 | subr | no | – |
| 45 | `nelisp--fx-ll--walk` | 40987 | 35.697 | 3368.887 | fx | no | – |
| 46 | `nlre--nat-cache-entry` | 13022 | 34.150 | 264.873 | bytecode | no | – |
| 47 | `closurep` | 60349 | 30.311 | 49.289 | native | yes | – |
| 48 | `emacs-keymap-builtins--where-is-map` | 1510 | 29.539 | 155.947 | fx | no | – |
| 49 | `nelisp--env-globals-op` | 6272 | 28.807 | 29.937 | tree | no | – |
| 50 | `function` | 6556 | 28.165 | 28.165 | tree | no | – |

GNU 31.1 highest sampled frames.
- `read` with 205 samples
- `Automatic GC` with 88 samples
- `find-coding-systems-region-internal` with 36 samples
- `require` with 36 samples
- `re-search-forward` with 8 samples

## Reproduce the Org run

Set `PROFILER1_DASH`, `PROFILER1_S`, and `PROFILER1_ORG` to the three
package paths for the selected mode. Set `PROFILER1_ORG_FILE` to a UTF-8
Org fixture. The benchmark used repeated Japanese headings, paragraphs,
and list items padded to 300,000 bytes.

```sh
python3 tools/dev/nelisp-profiler.py run org-profile.txt -- \
  target/nelisp-dynamic --cold-load-from build/nemacs-runtime.dump \
  -L vendor/emacs-lisp/org --eval '(nemacs-runtime-dump-reinit)' \
  --load test/perf/profiler1-org.el
emacs-31.1 -Q --batch -L vendor/emacs-lisp/org -l test/perf/profiler1-gnu.el
```

The source profile records `set-buffer → nelisp--live-buffer-arg` 1,257
times with 2.789 ms of inclusive time.
