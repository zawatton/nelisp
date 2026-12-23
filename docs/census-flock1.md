# Flock1 instruction census

The control is `82acc15d173bacb182c4224993a3d6b549076c66` (`origin/lane/speed-base-r178`).
Both runtimes ran on the same Linux x86-64 Cloud machine (AMD EPYC 9V74).
GNU Emacs 31.1 was built without native compilation. The NeLisp reader used
the committed r178 native catalog and a freshly baked application dump.
The boot and baked harvests found 668 and 1,081 rows respectively. The baked
catalog reproduced the committed catalog and the metadata check passed
at 2,206,129 bytes. The five vendor entry files match the GNU 31.1 sources.

The [workload probe](../tools/ai/selfgate/flock1-workloads.el) byte-compiles
and checks both the caller and the loop. Each operation gets a fresh
buffer in the appropriate major mode. The checks cover three faces in
each fontified definition, the entire edited text for comment and
indent, and heading and body visibility for all 300 Org headings.

| Operation | r178 best ms | GNU 31.1 best ms | r178 / GNU |
| --- | ---: | ---: | ---: |
| Fontify 500 Elisp lines | 158.068 | 8.430 | 18.75× |
| Comment 1,000 lines, including 500 blank lines | 18.420 | 1.208 | 15.25× |
| Indent 500 Elisp lines | 217.375 | 3.103 | 70.05× |
| First global cycle in a 300-heading buffer | 208.231 | 3.875 | 53.74× |

Times are the best of three checked calls on CPU 4 after one checked
warm-up. Buffer creation, mode setup, and result checks are outside the
clock interval. These are synthetic fixtures with the requested sizes.
The timing runs use the runtime's ordinary garbage collection settings.

## Instruction measurement

The stock Callgrind 3.24.0 windows cover the first checked invocation in
each process, after mode and buffer setup. They include first-use work
such as lazy FX compilation. NeLisp used the repository's PCF client
markers. A temporary GNU module bracketed the same call with Callgrind's
collection toggle. The self-gate rows use the existing fresh-process
N=1 minus N=0 protocol for font, comment, and indent. Those totals
include fresh buffer setup and result checks. The Org gate uses an
operation window to keep its visibility checks outside the counter. All runtime runs used the 8 GiB virtual memory limit.
The host denied `perf_event_open`, so instruction decisions use Callgrind.

| Operation | r178 stock Ir | GNU stock Ir | r178 / GNU | r178 call machinery Ir | r178 bytecode VM Ir | GNU bytecode VM Ir |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Font | 544,495,871 | 81,618,020 | 6.67× | 16.08% | 6.37% | 4.82% |
| Comment | 142,375,680 | 14,017,637 | 10.16× | 23.18% | 7.48% | 6.30% |
| Indent | 589,600,761 | 75,083,368 | 7.85× | 19.09% | 10.65% | 9.75% |
| Org | 1,252,040,276 | 30,822,997 | 40.62× | 22.89% | 10.71% | 40.00% |

The stock machine-code shares use exclusive instructions. The NeLisp
call group comprises `nc_call*`, `nc_enter*`, `nc_leave*`,
`nc_boxed_subr_call*`, `m5_fx_call*`, `m5_fx_subr_argv*`,
`nl_directcall_*`, `nl_n4_*`, and `nl_subr_argv_call*`. The VM groups
are `wf_bytecode_*` and `wf_vmproto_*` on NeLisp and `exec_byte_code`
on GNU. NeLisp addresses were resolved against the exact reader's
symbol table.

For Lisp attribution, a scratch reader copy routed the existing
activation profiler's clock reads to a Callgrind Ir client request.
The Callgrind handler returned the current thread's `EG_IR` cost.
All profiler clock call sites, including inlined activation hooks,
used that request. This preserved the executable's layout and the
regular runtime clock. The profiler attributes self instructions to
the active function and adds descendant costs for inclusive Ir.
Profiling leaves some hook and dispatch work in the measured segments,
so these instruction totals represent the instrumented runs. The stock
windows above are the benchmark totals. Inclusive rows overlap and
may include argument evaluation in a tree activation. The outer
`funcall` includes the invocation of the workload itself.
The Org run recovered 113 activation frames, so its attribution is
approximate at those boundaries.

The primitive tables classify public names by their GNU implementation.
GNU Lisp counts come from a separate advice run on loaded editing and
Org providers. The primitive count column labeled GNU Lisp entries
counts C entry calls made by GNU's Lisp dispatcher or bytecode engine.
The full GNU C column also includes direct calls from within C.
Inlining, shared C bodies, and earlier-open Callgrind frames limit
comparability, particularly for `funcall` and simple cell operations.
A dash marks an unavailable comparable count. Bytecode self Ir in the
details refers to the recorded NeLisp activation tier.

## Ownership

Regexp entry and matching, syntax motion, string functions, line
positions, edits and undo, text properties, type predicates, calls,
and formatting already have lane coverage. Overlay allocation and
overlay writes have their own implementation and were treated as
unclaimed by the flat text-property work. Column movement and
indentation widths are separate from line-position primitives.
The main unclaimed candidates are `make-overlay`, `move-to-column`,
`overlay-put`, `current-indentation`, and `mapcar`. The `make-overlay`
total includes about 30.0M Ir of Org argument evaluation charged to its
tree activation. The overlay helper itself accounts for 25.6M Ir.
The most expensive standalone uncovered primitive body and descendants
in the four operations are therefore the 51.8M Ir in `move-to-column`.
The `message` cost under indentation mainly reflects extra timed progress
updates and formatting is already assigned. No direct-call IDs were
added by the census.

## Extra calls

| Operation | Entry | NeLisp | GNU | Cause |
| --- | --- | ---: | ---: | --- |
| Font | `syntax-table` | 2,437 | 408 | NeLisp calls it 1,425 times in `nlre--nat-cls-fill`, with other entries from syntax caching, scan setup, and the Lisp calls shared with GNU. |
| Font | `buffer-substring` | 900 | 814 | Both expose match text through Lisp. NeLisp adds 100 calls in the windowed backward-search fallback, where GNU scans buffer storage directly. |
| Comment | `skip-chars-forward` | 500 | 10 | NeLisp's `move-to-column` uses one Lisp-visible ASCII run scan per nonblank line. GNU performs column scanning inside the C primitive. |
| Comment | `goto-char` | 3,505 | 47 Lisp / 100 C | NeLisp's bytecode `end-of-line` route calls `goto-char` 2,500 times. The column scan and excursion restoration add 500 each. GNU moves point internally on those paths. |
| Indent | `message` | 98 | 5 | All 98 NeLisp calls come from `progress-reporter-echo-area`. Its elapsed-time thresholds are crossed more often on the slower instrumented runtime. `lisp-indent-line` still runs 400 times on each runtime. |
| Org | `memq` | 53,764 | 49,633 Lisp / 50,333 C | The NeLisp compiler's emit and compile functions account for 29,112 of these calls. Its 28 calls to `nelisp--fx-register-fn` account for 930.2M overlapping inclusive Ir and introduce additional list and symbol operations. |

The syntax parser itself has equal entry counts for font and indent
(1,102 and 1,801 respectively). Comment calls `move-to-column` and
`current-indentation` 500 times each on both runtimes. Org actually
allocates fewer overlay entries on this workload (300 vs 303), so the
overlay cost comes from the work done per entry.

## Font

Recorded 266,605 activations and 616,224,947 self Ir. The profiler counted 2,327 unnamed activations, recovered 0 frames, and dropped 0 edges. The accounting windows used 265,634,190 Ir.

| Tier | Self Ir | Share of recorded self Ir |
| --- | ---: | ---: |
| tree | 1,354,445 | 0.22% |
| fx | 51,038,227 | 8.28% |
| bytecode | 55,867,428 | 9.07% |
| native | 393,305,385 | 63.82% |
| subr | 114,659,462 | 18.61% |

GNU-named primitives accounted for 142,643 recorded activations (53.50%) and 118,219,178 self Ir (19.18%).

### Ten primitives by inclusive Ir

| Primitive | Self Ir | Inclusive Ir | NeLisp calls | GNU Lisp entries | GNU C entries | Call share | Coverage |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| `funcall` | 3,598,548 | 622,071,220 | 1,529 | — | 4 | 0.57% | Call paths |
| `parse-partial-sexp` | 2,312,618 | 278,259,682 | 1,102 | 1,102 | 1,102 | 0.41% | Syntax motion |
| `re-search-forward` | 1,262,824 | 101,759,923 | 718 | 757 | 757 | 0.27% | Regexp entry and matching |
| `scan-sexps` | 2,812,255 | 44,029,397 | 200 | 200 | 200 | 0.08% | Syntax motion |
| `skip-syntax-forward` | 1,453,881 | 29,278,576 | 500 | 500 | 500 | 0.19% | Syntax motion |
| `put-text-property` | 455,233 | 27,320,350 | 600 | 600 | 600 | 0.23% | Text properties |
| `buffer-substring` | 848,708 | 26,672,776 | 900 | 814 | 814 | 0.34% | String and text-property handling |
| `re-search-backward` | 510,224 | 20,715,042 | 100 | 107 | 107 | 0.04% | Regexp entry and matching |
| `buffer-modified-tick` | 5,645,435 | 13,281,872 | 1,606 | — | — | 0.60% | Edit tracking |
| `syntax-table` | 3,279,486 | 11,736,669 | 2,437 | 408 | 408 | 0.91% | Syntax motion and regexp matching |

<details>
<summary>All recorded functions and primitives</summary>

| Function | Kind | Self Ir | Inclusive Ir | NeLisp calls | GNU calls | Bytecode self Ir |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `emacs-syntax-table--parse-interval` | Lisp | 141,524,177 | 182,988,725 | 1,000 | — | 0 |
| `emacs-syntax-table-parse-partial-sexp` | Lisp | 38,321,168 | 275,947,064 | 1,102 | — | 0 |
| `emacs-syntax-table--parse-ascii-run` | Lisp | 15,318,212 | 15,318,212 | 5,132 | — | 0 |
| `nelisp--cc03-scan` | Lisp | 14,219,049 | 25,326,281 | 200 | — | 0 |
| `nelisp--rx-exec` | runtime primitive | 11,758,159 | 11,758,159 | 723 | — | 0 |
| `ash` | primitive | 11,197,441 | 11,197,441 | 6,197 | — | 0 |
| `[unattributed]` | unnamed | 10,613,255 | 1,311,065,386 | 2,327 | — | 4,576,896 |
| `boundp` | primitive | 10,230,942 | 10,230,942 | 19,793 | 53 | 0 |
| `emacs-syntax-table-current` | Lisp | 9,958,972 | 13,775,827 | 4,039 | — | 0 |
| `nelisp-syntax-table-properties-p` | Lisp | 9,174,070 | 46,136,909 | 1,700 | — | 0 |
| `nlre--nat-cls-fill` | Lisp | 8,381,388 | 22,536,557 | 1,425 | — | 0 |
| `nelisp--syntax-keys-ranges` | Lisp | 8,271,978 | 18,304,425 | 1,505 | — | 0 |
| `nlre--nat-compile` | Lisp | 7,059,351 | 32,180,038 | 33 | — | 0 |
| `nelisp--syntax-tree-properties` | Lisp | 6,534,863 | 10,485,135 | 409 | — | 0 |
| `fboundp` | primitive | 6,176,385 | 6,176,385 | 18,594 | 844 | 0 |
| `nelisp--char-table-epoch` | runtime primitive | 5,722,600 | 5,722,600 | 3,631 | — | 0 |
| `buffer-modified-tick` | primitive | 5,645,435 | 13,281,872 | 1,606 | — | 0 |
| `emacs-syntax-table--skip-syntaxes` | Lisp | 5,466,058 | 27,509,695 | 500 | — | 0 |
| `lisp--el-funcall-position-p` | Lisp | 5,186,890 | 234,244,895 | 200 | 200 | 5,186,890 |
| `emacs-buffer--native-buffer-substring-around` | Lisp | 5,041,958 | 25,824,068 | 900 | — | 5,041,958 |
| `emacs-syntax-table--parse-comment-style` | Lisp | 5,023,808 | 22,096,624 | 2,616 | — | 0 |
| `nelisp--syntax-pending-propertize` | Lisp | 5,013,780 | 7,850,838 | 1,402 | — | 0 |
| `lsh` | Lisp | 4,971,200 | 14,367,872 | 5,232 | — | 0 |
| `nlre--nat-syntax-properties-safe-p` | Lisp | 4,875,695 | 30,372,051 | 714 | — | 0 |
| `vector` | primitive | 4,642,896 | 4,642,896 | 6,302 | — | 0 |
| `nelisp--syntax-keys-owner` | Lisp | 4,547,158 | 6,211,688 | 1,505 | — | 0 |
| `looking-at` | primitive | 4,502,046 | 9,221,546 | 404 | 419 | 0 |
| `nlre--nat-bsearch-cls` | Lisp | 4,365,315 | 80,074,270 | 709 | — | 0 |
| `aset` | primitive | 4,134,874 | 4,134,874 | 3,093 | — | 0 |
| `nelisp--syntax-scan-ascii` | Lisp | 4,022,589 | 5,586,771 | 701 | — | 0 |
| `nlre--nat-node` | Lisp | 3,900,096 | 49,270,951 | 1,090 | — | 3,900,096 |
| `nelisp--tp-copy-clipped` | Lisp | 3,844,076 | 8,177,708 | 300 | — | 0 |
| `nelisp--tp-cut-found` | Lisp | 3,641,041 | 8,768,952 | 1,100 | — | 0 |
| `funcall` | primitive | 3,598,548 | 622,071,220 | 1,529 | — | 0 |
| `syntax-ppss` | Lisp | 3,531,605 | 198,031,601 | 201 | 201 | 3,531,605 |
| `emacs-syntax-table-set-current` | Lisp | 3,461,466 | 4,989,354 | 408 | — | 3,461,466 |
| `nelisp--tp-attach` | runtime primitive | 3,329,086 | 3,329,086 | 1,100 | — | 0 |
| `nelisp--tp-find` | runtime primitive | 3,313,501 | 3,313,501 | 2,400 | — | 0 |
| `syntax-table` | primitive | 3,279,486 | 11,736,669 | 2,437 | 408 | 0 |
| `point-max` | primitive | 3,224,340 | 3,224,340 | 5,118 | — | 0 |
| `lisp--el-match-keyword` | Lisp | 3,146,083 | 314,567,538 | 201 | 201 | 3,146,083 |
| `logior` | primitive | 3,139,032 | 3,139,032 | 6,000 | — | 0 |
| `emacs-syntax-table--parse-comment-action` | Lisp | 3,096,712 | 3,096,712 | 5,132 | — | 0 |
| `nlre--nat-publish` | Lisp | 2,877,678 | 2,877,678 | 702 | — | 0 |
| `fixnump` | Lisp | 2,865,614 | 4,084,194 | 4,201 | — | 0 |
| `scan-sexps` | primitive | 2,812,255 | 44,029,397 | 200 | 200 | 0 |
| `reverse` | primitive | 2,797,386 | 2,797,386 | 2,226 | — | 0 |
| `buffer-base-buffer` | primitive | 2,741,808 | 3,967,508 | 1,700 | — | 0 |
| `emacs-buffer-builtins--mutate-current-text-properties` | Lisp | 2,689,072 | 25,513,730 | 602 | — | 0 |
| `match-string` | Lisp | 2,658,372 | 29,801,091 | 900 | — | 0 |
| `nlre--nat-emit` | Lisp | 2,623,053 | 2,623,053 | 642 | — | 2,623,053 |
| `emacs-buffer--native-buffer-substring` | runtime primitive | 2,612,529 | 20,782,110 | 900 | — | 0 |
| `nlre--nat-words-string` | Lisp | 2,583,852 | 5,912,460 | 83 | — | 0 |
| `emacs-syntax-table--parse-ascii-codes` | Lisp | 2,573,508 | 6,143,026 | 1,102 | — | 0 |
| `gethash` | primitive | 2,395,768 | 2,395,768 | 4,372 | — | 0 |
| `nelisp--tp-add` | Lisp | 2,367,248 | 16,078,697 | 600 | — | 0 |
| `parse-partial-sexp` | primitive | 2,312,618 | 278,259,682 | 1,102 | 1,102 | 2,312,618 |
| `emacs-buffer-builtins--note-property-commit` | Lisp | 2,266,326 | 3,552,587 | 600 | — | 0 |
| `plist-member` | primitive | 2,261,336 | 3,950,272 | 2,888 | — | 0 |
| `nelisp--w202-property-find` | Lisp | 2,181,395 | 4,019,885 | 500 | — | 0 |
| `nlre--match-list` | Lisp | 2,162,531 | 12,449,151 | 700 | — | 0 |
| `emacs-syntax-table--parse-subject` | Lisp | 2,155,028 | 2,768,842 | 1,102 | — | 0 |
| `nelisp--tp-copy-buffer-range-to-string` | Lisp | 2,027,681 | 12,512,107 | 900 | — | 0 |
| `nelisp--tp-span` | runtime primitive | 2,024,216 | 2,024,216 | 600 | — | 0 |
| `emacs-buffer--native-property-state` | Lisp | 2,017,939 | 3,700,224 | 803 | — | 2,017,939 |
| `aref` | primitive | 1,901,164 | 1,901,164 | 2,412 | — | 0 |
| `nlre--nat-cache-entry` | Lisp | 1,867,068 | 34,259,344 | 837 | — | 0 |
| `nelisp--tp-apply-mutation` | Lisp | 1,867,004 | 17,951,062 | 602 | — | 0 |
| `nlre--nat-class-properties-safe-p` | Lisp | 1,866,444 | 33,777,587 | 714 | — | 0 |
| `goto-char` | primitive | 1,811,866 | 1,811,866 | 2,403 | 960 | 0 |
| `font-lock-default-fontify-syntactically` | Lisp | 1,780,344 | 126,024,352 | 1 | 1 | 1,780,344 |
| `nlre--nat-bsearch` | Lisp | 1,690,145 | 20,422,829 | 718 | — | 0 |
| `nelisp--plist-member-eq` | runtime primitive | 1,688,936 | 1,688,936 | 2,888 | — | 0 |
| `emacs-buffer--native-property-owner` | Lisp | 1,682,285 | 1,682,285 | 803 | — | 1,682,285 |
| `eql` | primitive | 1,659,506 | 1,685,867 | 4,639 | 142 | 0 |
| `eval` | primitive | 1,622,849 | 9,964,602 | 417 | — | 0 |
| `font-lock-fontify-keywords-region` | Lisp | 1,619,772 | 488,745,899 | 1 | 1 | 1,619,772 |
| `lisp--match-hidden-arg` | Lisp | 1,575,157 | 84,244,969 | 1 | 1 | 1,575,157 |
| `point-marker` | primitive | 1,563,826 | 3,744,652 | 602 | — | 0 |
| `point-min` | primitive | 1,558,746 | 1,558,746 | 2,502 | — | 0 |
| `nlre--nat-run-buffer` | Lisp | 1,507,205 | 13,263,271 | 722 | — | 0 |
| `nlre--parse-seq` | Lisp | 1,458,279 | 10,998,205 | 164 | — | 0 |
| `skip-syntax-forward` | primitive | 1,453,881 | 29,278,576 | 500 | 500 | 0 |
| `hash-table-count` | primitive | 1,444,194 | 1,444,194 | 3,975 | — | 0 |
| `nlre--set-node-match` | Lisp | 1,403,851 | 2,370,319 | 1,152 | — | 0 |
| `nlre-match-end` | Lisp | 1,364,800 | 3,114,800 | 900 | — | 0 |
| `nlre-match-beginning` | Lisp | 1,364,382 | 3,114,382 | 900 | — | 0 |
| `markerp` | primitive | 1,357,892 | 1,357,892 | 4,204 | — | 0 |
| `nelisp-marker-delete` | Lisp | 1,356,105 | 3,230,245 | 603 | — | 0 |
| `not` | primitive | 1,352,061 | 2,311,926 | 4,154 | — | 0 |
| `line-end-position` | primitive | 1,344,551 | 2,040,709 | 500 | 502 | 0 |
| `special-form-p` | runtime primitive | 1,339,716 | 1,339,716 | 618 | — | 0 |
| `nlre--nat-syntax-masks` | Lisp | 1,316,106 | 3,652,698 | 714 | — | 0 |
| `<=` | primitive | 1,307,540 | 1,307,540 | 2,257 | — | 0 |
| `nelisp--fxc-comp` | Lisp | 1,302,114 | 18,844,574 | 51 | — | 0 |
| `puthash` | primitive | 1,268,824 | 1,268,824 | 991 | — | 0 |
| `re-search-forward` | primitive | 1,262,824 | 101,759,923 | 718 | 757 | 0 |
| `point` | primitive | 1,254,501 | 1,254,501 | 1,804 | — | 0 |
| `lisp-string-after-doc-keyword-p` | Lisp | 1,244,098 | 30,021,286 | 100 | 100 | 1,244,098 |
| `nelisp--tp-mutate` | Lisp | 1,191,168 | 26,904,762 | 602 | — | 0 |
| `nlre--nat-program-syn` | Lisp | 1,151,247 | 15,063,832 | 818 | — | 0 |
| `emacs-buffer-builtins--apply-property-change` | Lisp | 1,066,363 | 22,570,012 | 602 | — | 0 |
| `nelisp--tp-copy-plist` | Lisp | 1,049,887 | 1,049,887 | 1,500 | — | 0 |
| `nelisp--tp-seek` | runtime primitive | 1,046,590 | 1,046,590 | 500 | — | 0 |
| `make-closure` | primitive | 1,034,516 | 1,034,516 | 408 | 651 | 0 |
| `nelisp--scan-raw-at` | Lisp | 1,033,665 | 1,033,665 | 800 | — | 0 |
| `nelisp--syntax-prepare-comment-cache` | Lisp | 1,032,481 | 2,752,072 | 100 | — | 0 |
| `string=` | primitive | 1,023,131 | 1,454,798 | 201 | — | 0 |
| `nlre--nat-nodes` | Lisp | 1,022,139 | 26,556,776 | 306 | — | 1,022,139 |
| `nelisp--gb-substring` | runtime primitive | 1,017,970 | 1,017,970 | 901 | — | 0 |
| `nlre--regex-last-match-before` | Lisp | 999,797 | 8,159,284 | 100 | — | 999,797 |
| `nlre--nat-searchable-text` | Lisp | 963,089 | 1,105,752 | 722 | — | 0 |
| `nelisp-buffer-p` | Lisp | 952,500 | 952,500 | 1,905 | — | 0 |
| `intern-soft` | primitive | 929,600 | 6,639,659 | 900 | 903 | 0 |
| `nlre--re-search-backward` | Lisp | 921,918 | 19,525,205 | 100 | — | 0 |
| `*` | primitive | 903,725 | 903,725 | 977 | — | 0 |
| `nelisp-buffer-tick` | Lisp | 903,137 | 903,137 | 2,309 | — | 0 |
| `nlre--nat-cls-ensure` | Lisp | 892,907 | 44,977,208 | 711 | — | 0 |
| `backward-prefix-chars` | primitive | 884,123 | 3,318,905 | 100 | 100 | 0 |
| `current-buffer` | primitive | 883,573 | 883,573 | 2,328 | 447 | 0 |
| `nreverse` | primitive | 874,590 | 874,590 | 462 | — | 0 |
| `nelisp--syntax-scan-vec` | Lisp | 859,574 | 859,574 | 600 | — | 0 |
| `nlre--parse-atom` | Lisp | 851,228 | 9,500,708 | 259 | — | 0 |
| `stringp` | primitive | 849,676 | 849,676 | 3,078 | — | 0 |
| `buffer-substring` | primitive | 848,708 | 26,672,776 | 900 | 814 | 0 |
| `nelisp--syntax-comment-style` | Lisp | 841,801 | 1,152,001 | 300 | — | 0 |
| `set-syntax-table` | primitive | 841,635 | 6,083,187 | 408 | 411 | 0 |
| `nelisp--scan-skip-fwd` | Lisp | 825,083 | 825,083 | 400 | — | 0 |
| `emacs-char-table--storage` | Lisp | 809,397 | 1,527,888 | 408 | — | 0 |
| `nlre--nat-read-syntax-masks` | Lisp | 803,450 | 1,219,665 | 14 | — | 0 |
| `nelisp--tp-node` | Lisp | 794,549 | 1,255,464 | 401 | — | 0 |
| `eq` | primitive | 785,513 | 841,253 | 1,831 | 527 | 0 |
| `macrop` | Lisp | 782,352 | 2,134,739 | 549 | — | 782,352 |
| `let` | special | 779,856 | 17,378,020 | 102 | — | 0 |
| `nelisp--tp-build` | Lisp | 775,966 | 1,868,097 | 300 | — | 0 |
| `nelisp--tp-build-range` | Lisp | 766,281 | 1,665,289 | 500 | — | 0 |
| `nelisp--tp-cut` | Lisp | 759,809 | 5,377,060 | 500 | — | 0 |
| `nlre--nat-unsafe-p` | Lisp | 757,436 | 1,101,410 | 714 | — | 0 |
| `nelisp-buffer-substring` | Lisp | 750,500 | 1,748,383 | 900 | — | 0 |
| `nlre--nat-cls-mask` | Lisp | 747,658 | 747,658 | 62 | — | 747,658 |
| `nlre--nat-cls-code` | Lisp | 736,703 | 1,139,819 | 128 | — | 736,703 |
| `nelisp--cc03-scan-args` | Lisp | 717,561 | 3,720,233 | 200 | — | 0 |
| `lisp-string-in-doc-position-p` | Lisp | 702,124 | 9,583,645 | 100 | 100 | 702,124 |
| `nelisp--fxc-emit` | Lisp | 699,139 | 943,212 | 71 | — | 0 |
| `emacs-cc-search-1--line-end-position-scan` | runtime primitive | 696,158 | 696,158 | 500 | — | 0 |
| `nelisp-buffer-len` | Lisp | 682,040 | 682,040 | 2,006 | — | 0 |
| `nelisp--scan-run-end` | Lisp | 660,758 | 1,018,139 | 600 | — | 0 |
| `emacs-stub--indirect-function` | Lisp | 656,806 | 658,762 | 549 | — | 0 |
| `nlre--compiled-pattern` | Lisp | 648,426 | 2,992,143 | 100 | — | 0 |
| `nlre--window-search-backward` | Lisp | 618,662 | 16,119,544 | 100 | — | 618,662 |
| `nlre--nat-forward-text` | Lisp | 613,632 | 1,711,397 | 718 | — | 0 |
| `nlre--nat-entry-ready` | Lisp | 611,179 | 45,686,481 | 712 | — | 0 |
| `bufferp` | primitive | 608,600 | 608,600 | 1,700 | — | 0 |
| `nelisp-buffer--chain-marker` | Lisp | 593,963 | 1,269,995 | 602 | — | 0 |
| `nelisp-buffer--unchain-marker` | Lisp | 581,032 | 1,140,892 | 602 | — | 0 |
| `nlre--nat-program-cls` | Lisp | 571,236 | 17,976,106 | 809 | — | 0 |
| `remhash` | primitive | 571,210 | 571,210 | 603 | — | 0 |
| `nelisp--env-globals-op` | runtime primitive | 568,913 | 568,913 | 120 | — | 0 |
| `nlre--parse-alt` | Lisp | 559,814 | 11,576,947 | 86 | — | 559,814 |
| `nelisp-buffer-text-properties` | Lisp | 546,380 | 546,380 | 1,607 | — | 0 |
| `record` | primitive | 536,067 | 536,067 | 603 | — | 0 |
| `indirect-function` | primitive | 525,631 | 1,352,387 | 549 | 1,115 | 0 |
| `nlre--set-match` | Lisp | 521,974 | 966,468 | 256 | — | 0 |
| `re-search-backward` | primitive | 510,224 | 20,715,042 | 100 | 107 | 0 |
| `nlre--boundary-properties-p` | Lisp | 508,756 | 1,391,159 | 100 | — | 508,756 |
| `nlre--ascii-set-plan-build` | Lisp | 492,186 | 943,954 | 5 | — | 492,186 |
| `nelisp--record-set` | Lisp | 492,000 | 492,000 | 1,200 | — | 0 |
| `emacs-char-table--native-syntax-p` | Lisp | 469,611 | 592,011 | 408 | — | 0 |
| `syntax-after` | Lisp | 469,314 | 2,061,582 | 100 | — | 0 |
| `nlre--nat-set-map` | Lisp | 468,326 | 2,838,645 | 21 | — | 0 |
| `nelisp--tp-has-all` | Lisp | 463,755 | 688,055 | 600 | — | 0 |
| `forward-sexp-default-function` | Lisp | 460,550 | 48,084,452 | 200 | — | 0 |
| `put-text-property` | primitive | 455,233 | 27,320,350 | 600 | 600 | 0 |
| `nelisp--fx-ll--declared` | Lisp | 451,376 | 3,885,614 | 90 | — | 0 |
| `nelisp--fx-setq-targets` | Lisp | 450,970 | 655,740 | 1 | — | 0 |
| `nelisp-point-max` | Lisp | 448,479 | 788,479 | 500 | — | 0 |
| `nelisp--tp-set-intervals` | Lisp | 440,300 | 987,822 | 300 | — | 0 |
| `memq` | primitive | 437,474 | 437,474 | 813 | 26,610 | 0 |
| `nelisp--fx-ll--same` | Lisp | 426,537 | 598,819 | 33 | — | 0 |
| `looking-back` | Lisp | 421,795 | 22,847,375 | 100 | — | 421,795 |
| `nelisp--syntax-scan-aliased-p` | Lisp | 414,665 | 608,865 | 200 | — | 0 |
| `mod` | primitive | 393,800 | 498,200 | 200 | — | 0 |
| `/=` | primitive | 384,392 | 384,392 | 852 | — | 0 |
| `nlre--match-atom1` | Lisp | 383,495 | 515,295 | 200 | — | 0 |
| `text-property-not-all` | primitive | 379,908 | 4,399,793 | 500 | 400 | 0 |
| `concat` | primitive | 376,457 | 376,457 | 34 | 120 | 0 |
| `nelisp--fx-ll--walk-list` | Lisp | 375,745 | 9,152,599 | 33 | — | 0 |
| `nelisp--cc03-search-args` | Lisp | 369,101 | 514,101 | 100 | — | 0 |
| `emacs-char-table--native-ref` | Lisp | 365,312 | 647,340 | 128 | — | 0 |
| `nelisp-buffer--ambient` | Lisp | 363,010 | 363,010 | 803 | — | 0 |
| `append` | primitive | 360,113 | 360,113 | 414 | 68 | 0 |
| `nelisp--scan-window` | Lisp | 357,381 | 357,381 | 200 | — | 0 |
| `nelisp--syntax-scan-boring` | Lisp | 339,713 | 677,191 | 200 | — | 0 |
| `nelisp-point` | Lisp | 314,095 | 484,095 | 500 | — | 0 |
| `nelisp--syntax-class` | Lisp | 307,600 | 307,600 | 200 | — | 0 |
| `match-beginning` | primitive | 302,400 | 690,800 | 200 | 2,834 | 0 |
| `nlre--parse-tree` | Lisp | 301,796 | 5,030,311 | 34 | — | 301,796 |
| `lisp-font-lock-syntactic-face-function` | Lisp | 296,600 | 39,901,531 | 200 | 200 | 296,600 |
| `consp` | primitive | 294,732 | 294,732 | 952 | — | 0 |
| `nelisp-point-min` | Lisp | 287,595 | 457,595 | 500 | — | 0 |
| `nelisp--fx-ll--walk` | Lisp | 283,834 | 10,211,446 | 90 | — | 0 |
| `nelisp--scan-skip-back` | Lisp | 283,081 | 283,081 | 200 | — | 0 |
| `line-beginning-position` | primitive | 272,770 | 502,707 | 100 | 109 | 0 |
| `emacs-char-table--native-p` | Lisp | 262,268 | 512,266 | 132 | — | 0 |
| `car` | primitive | 261,015 | 261,015 | 1,397 | 4,048 | 0 |
| `nelisp--cc03-escaped-p` | Lisp | 258,533 | 1,064,333 | 200 | — | 0 |
| `nlre--buffer-search-regexp` | Lisp | 255,273 | 1,021,482 | 100 | — | 0 |
| `nelisp--tp-check-object` | Lisp | 255,100 | 255,100 | 500 | — | 0 |
| `emacs-buffer-builtins--note-hook-key` | Lisp | 254,646 | 254,646 | 602 | — | 0 |
| `nelisp--native-equal` | runtime primitive | 253,380 | 253,380 | 201 | — | 0 |
| `syntax-ppss--data` | Lisp | 252,305 | 330,759 | 201 | 201 | 252,305 |
| `emacs-syntax-table--check-table` | Lisp | 252,198 | 252,198 | 408 | — | 0 |
| `nlre--nat-bsearch-back` | Lisp | 248,305 | 1,179,261 | 100 | — | 0 |
| `nlre--set-in-ranges` | Lisp | 246,094 | 246,094 | 256 | — | 0 |
| `syntax-ppss--update-stats` | Lisp | 234,110 | 234,110 | 205 | 205 | 234,110 |
| `nlre--ct-epoch` | Lisp | 232,636 | 631,048 | 104 | — | 0 |
| `nelisp--tp-pl-find` | Lisp | 224,300 | 224,300 | 600 | — | 0 |
| `syntax-propertize` | Lisp | 223,409 | 1,276,911 | 202 | 202 | 223,409 |
| `forward-sexp` | Lisp | 222,076 | 48,306,528 | 200 | — | 222,076 |
| `get-text-property` | primitive | 221,595 | 433,426 | 101 | 1 | 0 |
| `throw` | primitive | 213,517 | 213,517 | 201 | 202 | 0 |
| `nlre--match-star` | Lisp | 207,965 | 2,914,487 | 100 | — | 0 |
| `cdr` | primitive | 203,926 | 205,352 | 1,058 | 4,048 | 0 |
| `macroexp--expand-all` | Lisp | 202,389 | 6,584,442 | 51 | — | 202,389 |
| `nlre--can-consume-p` | Lisp | 197,700 | 197,700 | 300 | — | 0 |
| `make-vector` | primitive | 196,436 | 196,436 | 101 | — | 0 |
| `cond` | special | 194,800 | 1,520,000 | 100 | — | 0 |
| `nlre--seq-nodes` | Lisp | 189,032 | 189,032 | 236 | — | 0 |
| `get-char-property` | primitive | 184,798 | 711,668 | 100 | — | 0 |
| `nlre--sm-plain-p` | Lisp | 175,441 | 182,170 | 33 | — | 175,441 |
| `nlre--parse-set` | Lisp | 172,004 | 1,486,783 | 16 | — | 0 |
| `match-string-no-properties` | Lisp | 171,277 | 1,313,225 | 100 | — | 0 |
| `nelisp-buffer-narrow-end` | Lisp | 170,000 | 170,000 | 500 | — | 0 |
| `nelisp-buffer-narrow-start` | Lisp | 170,000 | 170,000 | 500 | — | 0 |
| `nelisp-buffer-pend` | Lisp | 170,000 | 170,000 | 500 | — | 0 |
| `nlre--install-syntax-cache-hook` | Lisp | 169,163 | 939,575 | 104 | — | 0 |
| `ignore` | Lisp | 168,378 | 168,378 | 550 | — | 0 |
| `nlre--current-translate-table` | Lisp | 167,190 | 269,067 | 101 | — | 0 |
| `nelisp--fx-macros-used` | Lisp | 163,413 | 298,405 | 1 | — | 163,413 |
| `length` | primitive | 162,542 | 162,542 | 471 | 499 | 0 |
| `make-local-variable` | primitive | 157,622 | 1,077,268 | 13 | 57 | 157,622 |
| `vconcat` | primitive | 153,212 | 477,430 | 3 | — | 0 |
| `nelisp-nc--orig-register-fn` | Lisp | 153,191 | 8,667,593 | 1 | — | 0 |
| `match-end` | primitive | 151,400 | 345,600 | 100 | 1,530 | 0 |
| `nelisp--tp-fix` | Lisp | 150,100 | 150,100 | 200 | — | 0 |
| `nlre--nat-maps-fill-1` | Lisp | 149,393 | 1,329,283 | 1 | — | 0 |
| `get` | primitive | 147,843 | 6,036,074 | 104 | 19,098 | 0 |
| `closurep` | primitive | 146,730 | 195,202 | 146 | — | 0 |
| `nlre--nat-first-node` | Lisp | 141,147 | 3,332,758 | 54 | — | 141,147 |
| `car-safe` | primitive | 139,084 | 147,523 | 98 | — | 139,084 |
| `emacs-char-table-ref-slow` | Lisp | 134,353 | 1,283,643 | 128 | — | 0 |
| `emacs-cc-search-1--line-beginning-position-scan` | runtime primitive | 132,300 | 132,300 | 100 | — | 0 |
| `nelisp-buffer-local--redirect-vector` | Lisp | 131,708 | 539,095 | 23 | — | 131,708 |
| `floatp` | primitive | 130,761 | 130,761 | 501 | — | 0 |
| `macroexp-macroexpand` | Lisp | 126,501 | 792,057 | 51 | — | 126,501 |
| `recordp` | primitive | 123,594 | 123,594 | 412 | — | 0 |
| `-` | primitive | 122,408 | 122,408 | 104 | — | 0 |
| `char-after` | primitive | 121,176 | 121,176 | 102 | 400 | 0 |
| `equal` | primitive | 119,744 | 119,744 | 134 | — | 0 |
| `assq` | primitive | 119,174 | 119,174 | 60 | 2,532 | 0 |
| `multibyte-string-p` | primitive | 116,153 | 116,153 | 151 | — | 0 |
| `macroexpand-1` | Lisp | 115,903 | 665,556 | 52 | — | 115,903 |
| `nlre--match-candidate` | Lisp | 115,369 | 3,557,187 | 100 | — | 0 |
| `nlre--nat-literal-probe` | Lisp | 114,174 | 175,120 | 22 | — | 114,174 |
| `nelisp--fx-compile-1` | Lisp | 113,065 | 7,980,562 | 1 | — | 0 |
| `nlre--fold-char` | Lisp | 112,896 | 112,896 | 256 | — | 0 |
| `macroexp--all-forms` | Lisp | 112,880 | 5,574,031 | 31 | — | 112,880 |
| `make-string` | primitive | 109,813 | 109,813 | 126 | — | 0 |
| `nlre--nat-finite-wide-set` | Lisp | 106,710 | 106,710 | 8 | — | 106,710 |
| `max` | primitive | 106,600 | 106,600 | 200 | — | 0 |
| `emacs-char-table--standalone-p` | Lisp | 106,348 | 149,508 | 130 | — | 0 |
| `nelisp--tp-textget` | Lisp | 106,000 | 106,000 | 100 | — | 0 |
| `nelisp--check-seq-list` | Lisp | 105,802 | 129,016 | 73 | — | 0 |
| `buffer-substring-no-properties` | primitive | 105,548 | 105,548 | 100 | 100 | 0 |
| `nlre--ct-epoch-sync` | Lisp | 102,906 | 770,412 | 104 | — | 0 |
| `emacs-char-table-ref` | Lisp | 102,831 | 1,386,474 | 128 | — | 0 |
| `nconc` | primitive | 101,549 | 133,118 | 50 | — | 0 |
| `nlre--nat-atom-words` | Lisp | 101,050 | 1,142,845 | 54 | — | 0 |
| `nelisp-buffer-local--new-cell` | Lisp | 99,136 | 275,860 | 16 | — | 0 |
| `nelisp--string-mark-intervals` | runtime primitive | 97,800 | 97,800 | 300 | — | 0 |
| `nlre--parse` | Lisp | 97,280 | 4,539,803 | 22 | — | 97,280 |
| `intern` | primitive | 96,802 | 96,802 | 16 | — | 0 |
| `put` | primitive | 95,638 | 95,638 | 32 | 1,449 | 0 |
| `nlre--caps-clear` | Lisp | 88,161 | 88,161 | 100 | — | 0 |
| `nelisp--fxc-emit-call` | Lisp | 87,092 | 394,374 | 17 | — | 0 |
| `last` | Lisp | 86,916 | 141,866 | 102 | — | 0 |
| `quote` | special | 86,344 | 86,344 | 502 | — | 0 |
| `nlre--search-translate-table` | Lisp | 85,613 | 354,680 | 101 | — | 0 |
| `nlre--character-byte` | Lisp | 85,504 | 85,504 | 256 | — | 0 |
| `nlre--nat-first-atom` | Lisp | 82,308 | 1,517,253 | 23 | — | 0 |
| `indirect-variable` | primitive | 79,553 | 378,873 | 69 | — | 79,553 |
| `font-lock-compile-keyword` | Lisp | 76,789 | 76,789 | 20 | 18 | 0 |
| `nlre--nat-star` | Lisp | 76,302 | 1,727,409 | 19 | — | 76,302 |
| `backward-sexp` | Lisp | 76,000 | 25,572,903 | 100 | — | 76,000 |
| `keywordp` | primitive | 73,478 | 87,899 | 51 | — | 0 |
| `logand` | primitive | 71,925 | 71,925 | 137 | — | 0 |
| `nelisp--fxc-late-ir` | Lisp | 71,654 | 329,253 | 15 | — | 0 |
| `nlre--first-map-fill` | Lisp | 70,423 | 108,910 | 26 | — | 70,423 |
| `font-lock-set-defaults` | Lisp | 68,503 | 1,179,489 | 6 | 4 | 68,503 |
| `nelisp-ov--native-properties-empty-p` | Lisp | 68,264 | 109,616 | 102 | — | 0 |
| `or` | special | 63,762 | 1,049,764 | 103 | — | 0 |
| `nlre--nat-layout-ok` | Lisp | 63,700 | 63,700 | 100 | — | 0 |
| `integerp` | primitive | 55,195 | 55,195 | 201 | — | 0 |
| `safe-length` | primitive | 54,950 | 54,950 | 102 | 111 | 0 |
| `let*` | special | 52,171 | 17,820,658 | 2 | — | 0 |
| `mapcar` | primitive | 49,081 | 996,841 | 9 | 250 | 0 |
| `atom` | primitive | 48,718 | 48,718 | 180 | — | 0 |
| `font-lock-default-fontify-region` | Lisp | 48,272 | 615,016,868 | 1 | 1 | 48,272 |
| `nelisp--fxc-pair-local` | Lisp | 46,727 | 63,443 | 17 | — | 0 |
| `nelisp--fxc-jump` | Lisp | 44,457 | 217,392 | 13 | — | 0 |
| `nelisp-buffer-local-make` | Lisp | 44,208 | 311,023 | 4 | — | 44,208 |
| `nlre--la-note` | Lisp | 44,052 | 60,368 | 4 | — | 44,052 |
| `nlre--retry-fixed-repeat` | Lisp | 43,811 | 43,811 | 100 | — | 0 |
| `symbolp` | primitive | 43,392 | 43,392 | 132 | — | 0 |
| `nlre--set-kind-ranges` | Lisp | 42,962 | 42,962 | 16 | — | 42,962 |
| `nelisp-buffer-local--note` | Lisp | 42,608 | 58,976 | 16 | — | 0 |
| `rx--to-expr` | Lisp | 42,541 | 483,907 | 1 | — | 0 |
| `proper-list-p` | primitive | 40,838 | 40,838 | 10 | — | 40,838 |
| `rx--translate-form` | Lisp | 38,718 | 1,157,780 | 6 | — | 0 |
| `rx--translate` | Lisp | 36,805 | 1,614,714 | 9 | — | 0 |
| `nelisp--fx-loopy-p` | Lisp | 36,300 | 56,757 | 1 | — | 0 |
| `nlre--nat-unicode-set-p` | Lisp | 35,776 | 39,004 | 43 | — | 0 |
| `nlre--bounded-inner-literal` | Lisp | 35,661 | 50,372 | 18 | — | 35,661 |
| `nelisp--fx-ll--lambda-of` | Lisp | 35,286 | 81,731 | 5 | — | 0 |
| `nlre--nat-looking-at-program` | Lisp | 34,398 | 4,626,344 | 4 | — | 0 |
| `nlre--nat-bol-ascii-start-p` | Lisp | 33,750 | 34,620 | 22 | — | 33,750 |
| `nlre--nat-set-bytes` | Lisp | 33,134 | 366,676 | 19 | — | 0 |
| `font-lock-unfontify-region` | Lisp | 32,765 | 89,551 | 1 | 1 | 32,765 |
| `nlre--nat-posix-set` | Lisp | 32,513 | 312,335 | 2 | — | 0 |
| `nelisp--nconc-tail` | runtime primitive | 31,569 | 31,569 | 79 | — | 0 |
| `nelisp--fxc-place` | Lisp | 31,209 | 31,209 | 12 | — | 0 |
| `nlre--nat-first-seq` | Lisp | 30,535 | 1,638,352 | 25 | — | 30,535 |
| `nelisp--fxc-body` | Lisp | 30,521 | 10,479,002 | 5 | — | 0 |
| `add-hook` | Lisp | 30,421 | 315,576 | 2 | — | 0 |
| `nlre--ascii-text-p` | Lisp | 30,006 | 30,006 | 2 | — | 30,006 |
| `copy-sequence` | primitive | 29,817 | 60,474 | 41 | 2 | 0 |
| `nlre--ascii-set-plan` | Lisp | 29,756 | 1,182,406 | 13 | — | 0 |
| `nlre--nat-repeat` | Lisp | 28,980 | 192,312 | 16 | — | 28,980 |
| `delete` | primitive | 28,459 | 53,560 | 3 | 1 | 0 |
| `nlre--required-chars` | Lisp | 27,895 | 80,759 | 16 | — | 27,895 |
| `nlre--nat-new-loop` | Lisp | 27,360 | 27,360 | 19 | — | 27,360 |
| `rx--normalize-char-pattern` | Lisp | 26,772 | 36,221 | 3 | — | 0 |
| `null` | primitive | 26,629 | 26,629 | 64 | 101 | 0 |
| `nelisp--function-epoch` | runtime primitive | 26,145 | 26,145 | 105 | — | 0 |
| `files--buffer-modified-value` | Lisp | 25,452 | 92,919 | 3 | — | 0 |
| `autoload-do-load` | primitive | 25,369 | 51,163 | 29 | — | 0 |
| `nlre--nat-letter-p` | Lisp | 25,362 | 25,362 | 31 | — | 25,362 |
| `sequencep` | primitive | 23,848 | 23,848 | 75 | — | 0 |
| `nelisp--fx-ll--node` | Lisp | 22,715 | 112,860 | 1 | — | 0 |
| `nlre--nat-opt` | Lisp | 22,487 | 1,868,710 | 11 | — | 22,487 |
| `special-variable-p` | primitive | 22,335 | 48,732 | 11 | — | 0 |
| `nelisp--fx-special-p` | Lisp | 22,210 | 49,513 | 6 | — | 22,210 |
| `defvar` | special | 21,394 | 21,394 | 16 | — | 0 |
| `emacs-syntax-table--skip-fastmap` | Lisp | 20,805 | 27,639 | 1 | — | 0 |
| `nelisp--fxc-irk` | Lisp | 20,469 | 20,469 | 17 | — | 0 |
| `nlre--nat-reuse-syntax-program` | Lisp | 20,292 | 44,768 | 14 | — | 0 |
| `nelisp--fxc-label` | Lisp | 20,029 | 20,029 | 12 | — | 0 |
| `nlre--nat-decline` | Lisp | 19,527 | 19,527 | 11 | — | 0 |
| `rx--translate-symbol` | Lisp | 19,305 | 404,390 | 2 | — | 0 |
| `emacs-cc-search-1--note-line-motion` | Lisp | 19,275 | 97,637 | 1 | — | 0 |
| `and` | special | 19,094 | 206,105 | 8 | — | 0 |
| `rx--optimize-or-args` | Lisp | 18,426 | 43,692 | 1 | — | 0 |
| `rx--translate-syntax` | Lisp | 17,163 | 58,705 | 2 | — | 0 |
| `rx--translate-or` | Lisp | 16,920 | 278,141 | 1 | — | 0 |
| `rx--lookup-def` | Lisp | 16,640 | 21,405 | 1 | — | 0 |
| `char-to-string` | primitive | 15,980 | 15,980 | 5 | — | 0 |
| `comment-normalize-vars` | Lisp | 15,835 | 504,566 | 1 | 1 | 15,835 |
| `rx--reduce-to-char-alt` | Lisp | 15,358 | 21,925 | 3 | — | 0 |
| `nelisp--cc03-regexp-set-end` | Lisp | 15,139 | 18,984 | 1 | — | 0 |
| `nelisp--live-loop-p` | Lisp | 14,818 | 14,818 | 1 | — | 0 |
| `nlre--prefix-byte-width` | Lisp | 14,711 | 14,711 | 14 | — | 14,711 |
| `nlre--starter-context-dependent-p` | Lisp | 14,696 | 14,696 | 1 | — | 14,696 |
| `elisp-mode-syntax-propertize` | Lisp | 14,599 | 433,673 | 1 | — | 14,599 |
| `symbol-name` | primitive | 14,421 | 14,421 | 52 | — | 0 |
| `nlre--compile-pattern` | Lisp | 13,964 | 138,629 | 1 | — | 13,964 |
| `symbol-function` | primitive | 13,898 | 13,898 | 2 | — | 0 |
| `rx--expand-def-symbol` | Lisp | 13,783 | 48,447 | 1 | — | 0 |
| `nlre--nat-wide-range` | Lisp | 13,663 | 13,663 | 11 | — | 13,663 |
| `nelisp--chartab-native-object-p` | Lisp | 13,629 | 18,660 | 3 | — | 0 |
| `font-lock-remove-keywords` | Lisp | 13,343 | 116,276 | 2 | 1 | 13,343 |
| `regexp-quote` | primitive | 12,859 | 16,989 | 3 | 9 | 0 |
| `derived-mode-p` | Lisp | 12,708 | 15,973 | 5 | — | 0 |
| `nth` | primitive | 12,646 | 12,646 | 34 | — | 0 |
| `nelisp--cc03-validate-regexp` | Lisp | 11,754 | 30,738 | 1 | — | 0 |
| `nelisp--fxc-late-bind-p` | Lisp | 11,722 | 11,722 | 5 | — | 0 |
| `nlre--compiled-pattern-slow` | Lisp | 11,630 | 209,068 | 1 | — | 0 |
| `macroexpand-all` | Lisp | 11,553 | 1,134,844 | 1 | — | 0 |
| `nelisp--fx-arglist-shape` | Lisp | 11,366 | 13,241 | 1 | — | 11,366 |
| `apply` | primitive | 11,071 | 676,324 | 19 | — | 0 |
| `nlre--read-translate-table` | Lisp | 11,054 | 64,940 | 1 | — | 0 |
| `when` | Lisp | 10,913 | 8,877,209 | 8 | — | 0 |
| `rx--translate-seq` | Lisp | 10,506 | 745,767 | 3 | — | 0 |
| `syntax-propertize-wholelines` | Lisp | 10,396 | 12,372 | 2 | 2 | 10,396 |
| `nlre--expand-search-spaces` | Lisp | 10,230 | 10,230 | 22 | — | 10,230 |
| `nelisp--fx-make-record` | Lisp | 10,163 | 14,455 | 1 | — | 0 |
| `nlre--pattern-syntax-dependent-p` | Lisp | 10,090 | 10,090 | 1 | — | 10,090 |
| `mapcan` | primitive | 9,912 | 116,092 | 2 | 1 | 0 |
| `string` | primitive | 9,719 | 38,161 | 2 | — | 0 |
| `nelisp--fx-register` | Lisp | 9,715 | 8,779,090 | 1 | — | 0 |
| `emacs-buffer--copy-sequence` | Lisp | 9,314 | 23,342 | 2 | — | 9,314 |
| `nlre--cache-add` | Lisp | 9,308 | 17,032 | 1 | — | 9,308 |
| `font-lock-add-keywords` | Lisp | 9,049 | 145,567 | 2 | 1 | 9,049 |
| `nlre--nat-anchored-program` | Lisp | 9,041 | 2,652,116 | 8 | — | 0 |
| `cl-some` | Lisp | 8,965 | 22,719 | 2 | — | 0 |
| `nlre--nat-maps-fill` | Lisp | 8,740 | 1,345,082 | 1 | — | 0 |
| `make-hash-table` | primitive | 8,593 | 8,593 | 2 | — | 0 |
| `nelisp-buffer-local--redirect` | Lisp | 8,156 | 46,279 | 5 | — | 8,156 |
| `nelisp--fx-inline-local-lambdas` | Lisp | 8,121 | 2,213,117 | 1 | — | 0 |
| `rx--all-string-branches-p` | Lisp | 8,017 | 20,256 | 1 | — | 0 |
| `nlre--nat-high-class` | Lisp | 7,876 | 7,876 | 11 | — | 7,876 |
| `member` | primitive | 7,769 | 7,769 | 5 | 113 | 0 |
| `nelisp--fx-register-1` | Lisp | 7,715 | 8,769,375 | 1 | — | 0 |
| `memql` | primitive | 7,669 | 10,241 | 4 | — | 0 |
| `local-variable-p` | primitive | 7,645 | 36,816 | 2 | — | 7,645 |
| `nlre--setup-syntax-table` | Lisp | 7,372 | 24,866 | 1 | — | 0 |
| `nlre--nat-unicode-set` | Lisp | 7,342 | 321,157 | 2 | — | 7,342 |
| `run-hook-wrapped` | primitive | 7,273 | 28,437 | 1 | 1 | 0 |
| `rx--translate-rep` | Lisp | 7,219 | 316,121 | 1 | — | 0 |
| `all` | Lisp | 6,994 | 12,239 | 1 | — | 0 |
| `cdr-safe` | primitive | 6,960 | 6,960 | 5 | — | 6,960 |
| `nelisp--bytecode-set-marker` | Lisp | 6,931 | 11,406 | 1 | — | 0 |
| `nlre--nat-context-fill` | Lisp | 6,895 | 13,970 | 1 | — | 6,895 |
| `buffer-modified-p` | primitive | 6,808 | 99,727 | 3 | 9 | 0 |
| `nlre--nat-sm` | Lisp | 6,788 | 389,622 | 1 | — | 0 |
| `nelisp--syntax-tree-key-ranges` | Lisp | 6,774 | 7,282 | 1 | — | 0 |
| `nlre--nat-syntax-key` | Lisp | 6,648 | 21,066 | 3 | — | 0 |
| `nelisp--fx-active-p` | Lisp | 6,617 | 8,645 | 2 | — | 0 |
| `nelisp--closure-cons` | runtime primitive | 6,387 | 20,285 | 5 | — | 0 |
| `lisp-mode--search-key` | Lisp | 6,330 | 2,842,809 | 2 | 2 | 6,330 |
| `macroexp--all-clauses` | Lisp | 6,225 | 353,150 | 1 | — | 6,225 |
| `nelisp--fx-compile` | Lisp | 6,187 | 7,989,578 | 1 | — | 0 |
| `nelisp--looking-at-reference` | Lisp | 6,119 | 4,643,260 | 4 | — | 0 |
| `emacs-char-table-extra-slot` | Lisp | 6,051 | 21,498 | 1 | — | 0 |
| `bytecomp--check-memq-args` | Lisp | 6,019 | 7,880 | 1 | — | 6,019 |
| `nlre--nat-wide-set-p` | Lisp | 5,787 | 5,787 | 7 | — | 5,787 |
| `nlre--nat-looking-at` | Lisp | 5,586 | 4,631,930 | 4 | — | 0 |
| `nlre--node-anchored-p` | Lisp | 5,493 | 8,697 | 4 | — | 5,493 |
| `font-lock-compile-keywords` | Lisp | 5,482 | 112,281 | 1 | 1 | 5,482 |
| `nlre--nat-syn-ensure` | Lisp | 5,396 | 53,273 | 3 | — | 0 |
| `emacs-char-table-p` | Lisp | 5,376 | 11,765 | 3 | — | 0 |
| `nelisp-buffer-local-default` | Lisp | 5,374 | 23,112 | 2 | — | 5,374 |
| `nlre--nat-cache-valid-p` | Lisp | 5,330 | 5,330 | 13 | — | 0 |
| `rx--atomic-regexp` | Lisp | 5,310 | 13,438 | 1 | — | 0 |
| `nelisp--syntax-table-object-p` | Lisp | 5,301 | 12,012 | 1 | — | 0 |
| `nlre--looking-at-1` | Lisp | 5,211 | 4,637,141 | 4 | — | 0 |
| `sort` | primitive | 5,181 | 10,083 | 1 | 5 | 0 |
| `nelisp-buffer-string` | Lisp | 5,110 | 27,085 | 1 | — | 0 |
| `nlre--nat-buffer-text` | Lisp | 5,097 | 32,182 | 2 | — | 0 |
| `nlre--bsr-analyze` | Lisp | 4,957 | 4,957 | 1 | — | 4,957 |
| `nlre--refresh-translate-memo` | Lisp | 4,766 | 76,728 | 1 | — | 4,766 |
| `nelisp--fx-trace-file` | Lisp | 4,742 | 5,446 | 1 | — | 0 |
| `string-as-unibyte` | primitive | 4,627 | 4,627 | 7 | — | 0 |
| `condition-case` | special | 4,396 | 9,019,662 | 4 | — | 0 |
| `font-lock-extend-region-multiline` | Lisp | 4,357 | 6,113 | 1 | 1 | 4,357 |
| `nlre--canon-builtin-equal-p` | Lisp | 4,336 | 21,335 | 1 | — | 4,336 |
| `font-lock-default-unfontify-region` | Lisp | 4,299 | 28,050 | 1 | 1 | 4,299 |
| `emacs-buffer--ext-text-props` | Lisp | 4,268 | 4,268 | 2 | — | 4,268 |
| `nelisp--fx-register-fn` | Lisp | 4,229 | 8,756,673 | 1 | — | 0 |
| `nlre--prefilter` | Lisp | 4,196 | 41,894 | 2 | — | 4,196 |
| `nelisp--fx-env-ok-p` | Lisp | 4,137 | 4,137 | 1 | — | 4,137 |
| `nelisp--fx-retry-errored` | Lisp | 4,106 | 4,106 | 1 | — | 0 |
| `nlre--native-case-table-p` | Lisp | 4,069 | 16,509 | 2 | — | 4,069 |
| `nelisp--profiler-control` | runtime primitive | 3,977 | 3,977 | 1 | — | 0 |
| `local-variable-if-set-p` | primitive | 3,970 | 60,572 | 2 | 17 | 0 |
| `current-case-table` | primitive | 3,933 | 8,692 | 1 | — | 0 |
| `lisp--match-confusable-symbol-character` | Lisp | 3,926 | 2,058,321 | 1 | 1 | 3,926 |
| `nlre--translate-owner-p` | Lisp | 3,902 | 7,022 | 1 | — | 3,902 |
| `nelisp--check-symbol` | Lisp | 3,839 | 3,839 | 11 | — | 0 |
| `files--buffer-key` | Lisp | 3,750 | 5,862 | 3 | — | 0 |
| `string-match` | primitive | 3,695 | 393,317 | 1 | 142 | 0 |
| `font-lock-choose-keywords` | Lisp | 3,644 | 7,181 | 1 | 1 | 3,644 |
| `syntax-ppss-flush-cache` | Lisp | 3,565 | 4,238 | 1 | 1 | 3,565 |
| `standard-category-table` | primitive | 3,530 | 4,297 | 1 | — | 0 |
| `rx--bracket` | Lisp | 3,524 | 7,416 | 1 | — | 0 |
| `default-boundp` | primitive | 3,354 | 26,466 | 2 | 22 | 3,354 |
| `if` | special | 3,330 | 8,966,016 | 2 | — | 0 |
| `characterp` | primitive | 3,254 | 3,254 | 8 | — | 0 |
| `nlre--nodes-anchored-p` | Lisp | 3,224 | 11,921 | 4 | — | 3,224 |
| `font-lock-fontify-region` | Lisp | 3,090 | 615,025,035 | 1 | 1 | 3,090 |
| `nlre--suffix-plan` | Lisp | 2,940 | 6,169 | 1 | — | 2,940 |
| `nlre--nat-maps-evict` | Lisp | 2,799 | 4,431 | 1 | — | 2,799 |
| `font-lock-eval-keywords` | Lisp | 2,760 | 7,099 | 2 | 2 | 2,760 |
| `nelisp--check-character` | Lisp | 2,610 | 2,610 | 5 | — | 0 |
| `kill-local-variable` | primitive | 2,544 | 39,943 | 1 | 1 | 2,544 |
| `files--buffer-initial-tick-value` | Lisp | 2,489 | 2,489 | 3 | — | 0 |
| `emacs-buffer--native-copy-sequence` | Lisp | 2,404 | 9,674 | 2 | — | 0 |
| `remove-text-properties` | primitive | 2,381 | 23,133 | 1 | 1 | 0 |
| `standard-case-table` | primitive | 2,380 | 3,660 | 2 | — | 0 |
| `buffer-name` | primitive | 2,359 | 4,809 | 1 | 10 | 0 |
| `remove-list-of-text-properties` | primitive | 2,339 | 21,232 | 1 | 2 | 0 |
| `assoc` | primitive | 2,326 | 2,326 | 2 | 76 | 0 |
| `font-lock--filter-keywords` | Lisp | 2,321 | 8,532 | 1 | 1 | 2,321 |
| `rx--enclose` | Lisp | 2,063 | 3,892 | 1 | — | 0 |
| `rx--sequence` | Lisp | 2,050 | 2,676 | 1 | — | 0 |
| `emacs-char-table--check-table` | Lisp | 1,941 | 9,352 | 1 | — | 0 |
| `nlre--first-map` | Lisp | 1,843 | 11,265 | 1 | — | 1,843 |
| `emacs-cc-census-other-w302--arity` | Lisp | 1,827 | 2,121 | 1 | — | 0 |
| `emacs-char-table-ascii-values` | Lisp | 1,774 | 1,774 | 3 | — | 0 |
| `buffer-live-p` | primitive | 1,527 | 2,450 | 1 | — | 0 |
| `font-lock-ensure` | Lisp | 1,512 | 616,211,965 | 1 | 1 | 1,512 |
| `nlre--cache-push` | Lisp | 1,488 | 1,488 | 1 | — | 1,488 |
| `nlre--nat-ascii-ranges-p` | Lisp | 1,480 | 1,480 | 2 | — | 0 |
| `functionp` | primitive | 1,478 | 1,478 | 3 | 85 | 0 |
| `char-table-p` | primitive | 1,455 | 1,455 | 3 | — | 0 |
| `nthcdr` | primitive | 1,436 | 9,875 | 2 | 120 | 0 |
| `set-match-data` | primitive | 1,345 | 1,345 | 1 | 208 | 0 |
| `nlre--literal-text` | Lisp | 1,343 | 1,343 | 1 | — | 1,343 |
| `nelisp--hook-alist-set` | Lisp | 1,322 | 1,322 | 1 | — | 0 |
| `nlre--leading-literal-text` | Lisp | 1,315 | 1,315 | 1 | — | 1,315 |
| `nelisp-casetab--ensure-standard-initialized` | Lisp | 1,280 | 1,280 | 2 | — | 0 |
| `nelisp-buffer-tcache` | Lisp | 1,208 | 1,208 | 1 | — | 0 |
| `nlre--posix-ranges` | Lisp | 1,183 | 1,183 | 1 | — | 1,183 |
| `nelisp--synmemo-clip` | Lisp | 1,138 | 1,501 | 1 | — | 0 |
| `nlre--setrun-plan` | Lisp | 1,092 | 1,092 | 1 | — | 1,092 |
| `numberp` | primitive | 1,088 | 1,088 | 4 | — | 0 |
| `nelisp--check-string` | Lisp | 1,084 | 1,084 | 3 | — | 0 |
| `nlre--cache-find` | Lisp | 1,083 | 2,864 | 1 | — | 0 |
| `make-marker` | primitive | 1,053 | 1,942 | 1 | 1 | 0 |
| `unless` | Lisp | 1,034 | 8,043 | 2 | — | 0 |
| `unwind-protect` | special | 987 | 616,224,947 | 1 | — | 0 |
| `nlre--single-atom-node` | Lisp | 882 | 882 | 1 | — | 882 |
| `nlre--nat-ascii-start-atom-p` | Lisp | 870 | 870 | 1 | — | 870 |
| `nlre--syntax-run-plan` | Lisp | 856 | 856 | 1 | — | 856 |
| `nlre--greedy-suffix-plan` | Lisp | 847 | 847 | 1 | — | 847 |
| `match-data` | primitive | 820 | 820 | 1 | 208 | 0 |
| `vectorp` | primitive | 816 | 816 | 3 | — | 0 |
| `font-lock-fontify-syntactically-region` | Lisp | 788 | 126,025,140 | 1 | 1 | 788 |
| `font-lock-extend-region-wholelines` | Lisp | 786 | 6,971 | 1 | 1 | 786 |
| `nelisp--fx-hopeless-p` | Lisp | 778 | 778 | 1 | — | 0 |
| `shorthands-font-lock-shorthands` | Lisp | 773 | 773 | 1 | — | 0 |
| `nelisp--category-standard` | Lisp | 767 | 767 | 1 | — | 0 |
| `syntax-propertize--in-process-p` | Lisp | 673 | 673 | 1 | 1 | 673 |
| `font-lock-flush` | Lisp | 599 | 599 | 1 | 1 | 599 |
| `nlre--quick-reject-plan` | Lisp | 590 | 590 | 1 | — | 590 |
| `remq` | Lisp | 586 | 586 | 1 | — | 0 |
| `font-lock-specified-p` | Lisp | 581 | 581 | 1 | 1 | 581 |
| `char-table-extra-slot` | primitive | 574 | 574 | 1 | — | 0 |
| `=` | primitive | 566 | 566 | 1 | — | 0 |
| `bytecomp--dodgy-eq-arg-p` | Lisp | 563 | 563 | 1 | — | 563 |
| `listp` | primitive | 544 | 544 | 2 | — | 0 |
| `char-table-subtype` | primitive | 491 | 491 | 1 | — | 0 |
| `font-lock-value-in-major-mode` | Lisp | 375 | 375 | 1 | 1 | 375 |
| `elisp-extend-region-to-whole-defuns` | Lisp | 367 | 367 | 1 | — | 367 |
| `elisp-fontify-symbols` | Lisp | 355 | 355 | 1 | — | 355 |
| `nelisp--closure-p` | runtime primitive | 341 | 341 | 1 | — | 0 |
| `nelisp--native-recordp` | runtime primitive | 302 | 302 | 1 | — | 0 |

</details>

## Comment

Recorded 101,152 activations and 169,702,843 self Ir. The profiler counted 2,517 unnamed activations, recovered 0 frames, and dropped 0 edges. The accounting windows used 101,003,254 Ir.

| Tier | Self Ir | Share of recorded self Ir |
| --- | ---: | ---: |
| tree | 127,239 | 0.07% |
| fx | 67,050,482 | 39.51% |
| bytecode | 19,369,463 | 11.41% |
| native | 40,716,683 | 23.99% |
| subr | 42,438,976 | 25.01% |

GNU-named primitives accounted for 62,810 recorded activations (62.09%) and 53,196,291 self Ir (31.35%).

### Ten primitives by inclusive Ir

| Primitive | Self Ir | Inclusive Ir | NeLisp calls | GNU Lisp entries | GNU C entries | Call share | Coverage |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| `funcall` | 17,846 | 169,720,428 | 7 | — | 4 | 0.01% | Call paths |
| `move-to-column` | 9,644,615 | 51,778,245 | 500 | 500 | 500 | 0.49% | Unclaimed column movement |
| `string-match` | 38,410 | 12,350,550 | 9 | 150 | 150 | 0.01% | Regexp entry and matching |
| `skip-chars-forward` | 354,159 | 9,048,598 | 500 | 10 | 10 | 0.49% | Motion |
| `current-indentation` | 2,121,553 | 8,410,329 | 500 | 500 | 500 | 0.49% | Unclaimed column width |
| `looking-at` | 5,738,853 | 6,359,356 | 2,001 | 2,018 | 2,018 | 1.98% | Regexp entry and matching |
| `aset` | 4,069,979 | 4,069,979 | 2,098 | — | — | 2.07% | Type and array access |
| `goto-char` | 3,093,269 | 3,093,269 | 3,505 | 47 | 100 | 3.47% | Position and motion |
| `point` | 2,631,493 | 2,631,493 | 3,512 | — | — | 3.47% | Position access |
| `char-after` | 2,394,000 | 2,394,000 | 2,000 | — | — | 1.98% | Line and syntax motion |

<details>
<summary>All recorded functions and primitives</summary>

| Function | Kind | Self Ir | Inclusive Ir | NeLisp calls | GNU calls | Bytecode self Ir |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `nelisp--bytecode-end-of-line` | Lisp | 32,550,411 | 44,867,214 | 2,500 | — | 0 |
| `comment-region-internal` | Lisp | 10,738,301 | 133,913,165 | 1 | 1 | 10,738,301 |
| `move-to-column` | primitive | 9,644,615 | 51,778,245 | 500 | 500 | 0 |
| `looking-at` | primitive | 5,738,853 | 6,359,356 | 2,001 | 2,018 | 0 |
| `aset` | primitive | 4,069,979 | 4,069,979 | 2,098 | — | 0 |
| `[unattributed]` | unnamed | 3,575,684 | 345,429,490 | 2,517 | — | 20,020 |
| `nelisp--fxc-comp` | Lisp | 3,439,537 | 61,473,297 | 141 | — | 0 |
| `nlre--nat-first-node` | Lisp | 3,268,997 | 19,320,623 | 48 | — | 3,268,997 |
| `nelisp--bytecode-insert` | Lisp | 3,195,142 | 4,435,682 | 501 | — | 0 |
| `nelisp--display-table-ascii-plain-p` | Lisp | 3,186,176 | 14,050,010 | 500 | — | 0 |
| `goto-char` | primitive | 3,093,269 | 3,093,269 | 3,505 | 47 | 0 |
| `nelisp--bytecode-current-column` | Lisp | 3,065,870 | 4,178,648 | 1,000 | — | 0 |
| `files--tab-width` | Lisp | 2,800,001 | 3,615,001 | 1,000 | — | 0 |
| `point` | primitive | 2,631,493 | 2,631,493 | 3,512 | — | 0 |
| `nelisp--motion-skip-forward` | Lisp | 2,454,387 | 8,694,439 | 500 | — | 0 |
| `char-after` | primitive | 2,394,000 | 2,394,000 | 2,000 | — | 0 |
| `current-indentation` | primitive | 2,121,553 | 8,410,329 | 500 | 500 | 0 |
| `nelisp--fxc-emit` | Lisp | 2,119,890 | 2,863,485 | 217 | — | 0 |
| `nelisp--gb-find-char` | runtime primitive | 2,103,215 | 2,103,215 | 2,499 | — | 0 |
| `null` | primitive | 2,055,021 | 2,055,021 | 6,587 | — | 0 |
| `files--native-buffer-p` | Lisp | 2,015,383 | 4,380,447 | 1,000 | — | 0 |
| `emacs-char-table--native-vector-bridge-p` | Lisp | 1,858,500 | 2,724,000 | 1,500 | — | 0 |
| `nelisp--restore-excursion` | Lisp | 1,821,500 | 5,690,000 | 500 | — | 0 |
| `fboundp` | primitive | 1,666,696 | 1,666,696 | 5,010 | — | 0 |
| `char-table-range` | primitive | 1,494,933 | 1,494,933 | 500 | — | 0 |
| `nelisp--fx-boxed-names` | Lisp | 1,398,226 | 2,022,520 | 1 | — | 0 |
| `emacs-char-table--raw-ref` | Lisp | 1,343,842 | 4,067,842 | 1,500 | — | 0 |
| `files--host-buffer-available-p` | Lisp | 1,329,064 | 2,033,064 | 1,000 | — | 0 |
| `length` | primitive | 1,328,396 | 1,328,396 | 3,536 | 503 | 0 |
| `nelisp--fx-setq-targets` | Lisp | 1,313,478 | 1,928,594 | 1 | — | 0 |
| `nelisp--active-display-table` | Lisp | 1,281,639 | 2,614,640 | 500 | — | 0 |
| `nelisp--fx-ll--declared` | Lisp | 1,238,704 | 11,063,447 | 249 | — | 0 |
| `nelisp-buffer-narrow-end` | Lisp | 1,191,020 | 1,191,020 | 3,503 | — | 0 |
| `nelisp--motion-skip-table` | Lisp | 1,191,001 | 1,765,392 | 501 | — | 0 |
| `emacs-char-table--owner-state-p` | Lisp | 1,181,500 | 1,961,500 | 500 | — | 0 |
| `nelisp--fx-ll--same` | Lisp | 1,177,767 | 1,654,016 | 86 | — | 0 |
| `nelisp-marker-delete` | Lisp | 1,143,769 | 2,722,056 | 507 | — | 0 |
| `nlre--nat-compile` | Lisp | 1,140,346 | 10,559,018 | 20 | — | 0 |
| `eq` | primitive | 1,134,706 | 1,156,058 | 3,330 | — | 0 |
| `nelisp--gb-column` | runtime primitive | 1,112,778 | 1,112,778 | 1,000 | — | 0 |
| `aref` | primitive | 1,097,896 | 1,097,896 | 1,652 | 35 | 0 |
| `consp` | primitive | 1,055,084 | 1,055,084 | 3,409 | — | 0 |
| `nelisp--fx-ll--walk-list` | Lisp | 1,031,742 | 25,825,505 | 86 | — | 0 |
| `boundp` | primitive | 1,013,323 | 1,013,323 | 2,012 | — | 0 |
| `emacs-buffer--native-insert` | runtime primitive | 999,575 | 999,575 | 500 | — | 0 |
| `pos-bol` | primitive | 996,640 | 996,640 | 1,000 | — | 0 |
| `emacs-char-table--owner-current-state` | Lisp | 969,500 | 2,715,000 | 500 | — | 0 |
| `memq` | primitive | 959,622 | 959,622 | 1,450 | 26,603 | 0 |
| `nelisp--point-marker` | Lisp | 912,536 | 2,722,570 | 500 | — | 0 |
| `nelisp--motion-skip-limit` | Lisp | 864,718 | 1,154,528 | 501 | — | 0 |
| `emacs-char-table--owned-p` | Lisp | 863,935 | 5,537,777 | 500 | — | 0 |
| `nelisp-goto-char` | Lisp | 766,002 | 1,279,742 | 503 | — | 0 |
| `nelisp--fx-ll--walk` | Lisp | 756,954 | 28,637,363 | 249 | — | 0 |
| `nlre--nat-cls-code` | Lisp | 736,770 | 1,139,886 | 128 | — | 736,770 |
| `nelisp--display-table-p` | Lisp | 709,501 | 872,001 | 500 | — | 0 |
| `car` | primitive | 630,168 | 630,168 | 3,388 | — | 0 |
| `puthash` | primitive | 615,908 | 615,908 | 538 | — | 0 |
| `nelisp--gb-substring` | runtime primitive | 590,089 | 590,089 | 503 | — | 0 |
| `macroexp--expand-all` | Lisp | 584,839 | 13,006,297 | 139 | — | 584,839 |
| `integerp` | primitive | 539,395 | 539,395 | 2,001 | — | 0 |
| `cdr` | primitive | 525,250 | 525,250 | 2,750 | — | 0 |
| `nelisp-buffer--chain-marker` | Lisp | 500,591 | 1,076,322 | 507 | — | 0 |
| `nelisp-buffer--unchain-marker` | Lisp | 490,265 | 961,775 | 507 | — | 0 |
| `remhash` | primitive | 482,860 | 482,860 | 508 | — | 0 |
| `gethash` | primitive | 478,248 | 478,248 | 622 | — | 0 |
| `car-safe` | primitive | 462,150 | 470,592 | 328 | — | 462,150 |
| `record` | primitive | 450,723 | 450,723 | 507 | — | 0 |
| `not` | primitive | 448,435 | 1,247,182 | 1,444 | — | 0 |
| `closurep` | primitive | 444,210 | 590,954 | 442 | — | 0 |
| `vconcat` | primitive | 431,639 | 1,405,378 | 5 | — | 0 |
| `nelisp-buffer-substring` | Lisp | 418,335 | 960,080 | 501 | — | 0 |
| `nelisp--fx-loopy-p` | Lisp | 408,275 | 677,598 | 1 | — | 0 |
| `nelisp--fx-macros-used` | Lisp | 394,458 | 749,068 | 1 | — | 394,458 |
| `current-buffer` | primitive | 376,254 | 376,254 | 1,009 | — | 0 |
| `files--native-goto-char-fn` | runtime primitive | 375,500 | 375,500 | 500 | — | 0 |
| `emacs-char-table--owner-cache` | Lisp | 374,060 | 3,089,060 | 500 | — | 0 |
| `nelisp--char-table-vector-bridge-p` | runtime primitive | 367,500 | 367,500 | 1,500 | — | 0 |
| `skip-chars-forward` | primitive | 354,159 | 9,048,598 | 500 | 10 | 0 |
| `macroexpand-1` | Lisp | 351,146 | 584,713 | 143 | — | 351,146 |
| `nlre--nat-emit` | Lisp | 349,814 | 349,814 | 91 | — | 349,814 |
| `macroexp-macroexpand` | Lisp | 347,699 | 932,412 | 139 | — | 347,699 |
| `+` | primitive | 345,000 | 345,000 | 500 | — | 0 |
| `nlre--nat-cache-entry` | Lisp | 339,191 | 11,012,923 | 24 | — | 0 |
| `<=` | primitive | 328,322 | 328,322 | 573 | — | 0 |
| `nelisp-point` | Lisp | 316,996 | 487,676 | 501 | — | 0 |
| `nelisp-point-max` | Lisp | 314,000 | 484,000 | 500 | — | 0 |
| `nelisp--check-seq-list` | Lisp | 312,507 | 382,785 | 221 | — | 0 |
| `point-max` | primitive | 312,500 | 312,500 | 500 | — | 0 |
| `nreverse` | primitive | 305,271 | 305,271 | 173 | — | 0 |
| `nlre--nat-first-atom` | Lisp | 282,226 | 647,973 | 7 | — | 0 |
| `-` | primitive | 278,949 | 278,949 | 237 | — | 0 |
| `multibyte-string-p` | primitive | 275,142 | 275,142 | 523 | — | 0 |
| `emacs-char-table--topology-node-p` | Lisp | 266,064 | 266,064 | 500 | — | 0 |
| `min` | primitive | 266,000 | 266,000 | 500 | — | 0 |
| `macroexp--all-forms` | Lisp | 260,645 | 10,912,721 | 68 | — | 260,645 |
| `nelisp--env-globals-op` | runtime primitive | 256,717 | 256,717 | 45 | — | 0 |
| `nlre--nat-words-string` | Lisp | 252,953 | 544,842 | 22 | — | 0 |
| `nconc` | primitive | 252,849 | 332,583 | 123 | — | 0 |
| `nelisp--fx-compile-1` | Lisp | 224,263 | 22,616,312 | 1 | — | 0 |
| `macrop` | Lisp | 224,005 | 554,388 | 116 | — | 224,005 |
| `nelisp-nc--orig-register-fn` | Lisp | 194,975 | 24,044,252 | 1 | — | 0 |
| `nlre--nat-cls-mask` | Lisp | 194,175 | 194,175 | 9 | — | 194,175 |
| `get` | primitive | 185,395 | 185,395 | 505 | — | 0 |
| `nlre--nat-node` | Lisp | 184,985 | 2,034,387 | 81 | — | 184,985 |
| `nelisp--fxc-emit-call` | Lisp | 181,380 | 815,046 | 35 | — | 0 |
| `nelisp--fxc-late-ir` | Lisp | 176,570 | 834,819 | 37 | — | 0 |
| `assq` | primitive | 174,365 | 174,365 | 138 | 446 | 0 |
| `keywordp` | primitive | 172,745 | 207,527 | 110 | — | 0 |
| `nelisp-buffer-blen` | Lisp | 171,360 | 171,360 | 504 | — | 0 |
| `nelisp-buffer-narrow-start` | Lisp | 171,360 | 171,360 | 504 | — | 0 |
| `emacs-stub--indirect-function` | Lisp | 171,026 | 180,154 | 116 | — | 0 |
| `nelisp-buffer-pend` | Lisp | 170,340 | 170,340 | 501 | — | 0 |
| `nelisp--check-string` | Lisp | 160,402 | 160,402 | 506 | — | 0 |
| `nlre--parse-tree` | Lisp | 158,985 | 686,491 | 19 | — | 158,985 |
| `nelisp--fxc-body` | Lisp | 158,771 | 41,372,857 | 18 | — | 0 |
| `nlre--nat-maps-fill-1` | Lisp | 151,388 | 1,331,345 | 1 | — | 0 |
| `atom` | primitive | 134,946 | 134,946 | 498 | — | 0 |
| `indirect-function` | primitive | 114,475 | 330,383 | 116 | — | 0 |
| `nelisp--live-loop-p` | Lisp | 112,387 | 120,153 | 1 | — | 0 |
| `symbolp` | primitive | 111,992 | 111,992 | 346 | — | 0 |
| `nelisp--fxc-pair-local` | Lisp | 108,562 | 148,390 | 37 | — | 0 |
| `nlre--sm-plain-p` | Lisp | 102,820 | 102,820 | 24 | — | 102,820 |
| `nelisp--fxc-jump` | Lisp | 102,597 | 503,217 | 30 | — | 0 |
| `vector` | primitive | 98,811 | 98,811 | 84 | — | 0 |
| `nlre--parse-atom` | Lisp | 91,869 | 289,419 | 28 | — | 0 |
| `nlre--parse-seq` | Lisp | 82,731 | 372,150 | 11 | — | 0 |
| `proper-list-p` | primitive | 82,109 | 82,109 | 18 | — | 82,109 |
| `nelisp--nconc-tail` | runtime primitive | 79,734 | 79,734 | 197 | — | 0 |
| `nelisp--fxc-place` | Lisp | 78,027 | 78,027 | 30 | — | 0 |
| `autoload-do-load` | primitive | 78,022 | 169,053 | 86 | — | 0 |
| `sequencep` | primitive | 70,278 | 70,278 | 221 | — | 0 |
| `logand` | primitive | 69,300 | 69,300 | 132 | — | 0 |
| `delq` | primitive | 67,059 | 141,799 | 4 | — | 0 |
| `nelisp--fx-ll--lambda-of` | Lisp | 64,789 | 150,057 | 10 | — | 0 |
| `nelisp--rx-exec` | runtime primitive | 59,279 | 59,279 | 12 | — | 0 |
| `nelisp--fx-ll--node` | Lisp | 56,778 | 229,467 | 4 | — | 0 |
| `let*` | special | 52,197 | 49,300,361 | 2 | — | 0 |
| `nlre--nat-nodes` | Lisp | 50,955 | 917,502 | 21 | — | 50,955 |
| `nelisp-buffer-local--redirect-vector` | Lisp | 50,151 | 200,189 | 10 | — | 50,151 |
| `nelisp--fxc-label` | Lisp | 50,071 | 50,071 | 30 | — | 0 |
| `nlre--nat-sm` | Lisp | 49,256 | 1,914,197 | 9 | — | 0 |
| `nlre--nat-star` | Lisp | 48,144 | 446,947 | 14 | — | 48,144 |
| `cdr-safe` | primitive | 47,180 | 47,180 | 34 | — | 47,180 |
| `nelisp--fxc-irk` | Lisp | 46,957 | 46,957 | 39 | — | 0 |
| `stringp` | primitive | 46,764 | 46,764 | 170 | — | 0 |
| `special-variable-p` | primitive | 46,131 | 104,906 | 23 | — | 0 |
| `make-local-variable` | primitive | 45,142 | 277,240 | 3 | 46 | 45,142 |
| `nlre--parse-alt` | Lisp | 43,688 | 415,838 | 11 | — | 43,688 |
| `nelisp--fx-special-p` | Lisp | 41,736 | 95,109 | 12 | — | 41,736 |
| `nlre--sm-plan` | Lisp | 41,318 | 75,550 | 4 | — | 41,318 |
| `nlre--parse` | Lisp | 39,492 | 432,496 | 9 | — | 39,492 |
| `nlre--nat-cls-fill` | Lisp | 38,567 | 1,454,224 | 6 | — | 0 |
| `string-match` | primitive | 38,410 | 12,350,550 | 9 | 150 | 0 |
| `combine-change-calls-1` | Lisp | 38,172 | 143,957,849 | 1 | — | 0 |
| `make-string` | primitive | 37,430 | 37,430 | 46 | 2 | 0 |
| `nth` | primitive | 37,097 | 37,097 | 101 | — | 0 |
| `nlre--boundary-properties-p` | Lisp | 36,932 | 36,932 | 12 | — | 36,932 |
| `nlre--nat-atom-words` | Lisp | 36,549 | 48,331 | 18 | — | 0 |
| `ignore` | Lisp | 36,138 | 36,138 | 117 | — | 0 |
| `symbol-name` | primitive | 34,782 | 34,782 | 117 | — | 0 |
| `equal` | primitive | 32,982 | 32,982 | 23 | — | 0 |
| `nlre--nat-sm-cls` | Lisp | 30,821 | 10,256,349 | 6 | — | 0 |
| `nlre--nat-literal-probe` | Lisp | 29,717 | 52,624 | 9 | — | 29,717 |
| `indirect-variable` | primitive | 27,660 | 131,844 | 24 | — | 27,660 |
| `nlre--public-string-match-lisp` | Lisp | 26,076 | 10,309,323 | 6 | — | 26,076 |
| `put` | primitive | 25,642 | 25,642 | 10 | — | 0 |
| `nlre--nat-literal-program` | Lisp | 24,814 | 45,774 | 1 | — | 24,814 |
| `nelisp-buffer-local--new-cell` | Lisp | 24,792 | 68,548 | 4 | — | 0 |
| `special-form-p` | runtime primitive | 24,232 | 24,232 | 37 | — | 0 |
| `intern` | primitive | 23,840 | 23,840 | 4 | — | 0 |
| `nelisp--fxc-late-bind-p` | Lisp | 23,721 | 23,721 | 9 | — | 0 |
| `point-marker` | primitive | 22,995 | 52,823 | 6 | — | 0 |
| `reverse` | primitive | 22,907 | 22,907 | 9 | — | 0 |
| `comment-region-default-1` | Lisp | 21,541 | 143,335,665 | 1 | 1 | 21,541 |
| `nlre--nat-first-seq` | Lisp | 21,479 | 7,413,533 | 11 | — | 21,479 |
| `let` | special | 20,547 | 25,143,220 | 1 | — | 0 |
| `nelisp--fx-arglist-shape` | Lisp | 20,424 | 26,049 | 1 | — | 20,424 |
| `nlre--nat-new-loop` | Lisp | 20,160 | 20,160 | 14 | — | 20,160 |
| `nlre--nat-publish` | Lisp | 19,338 | 20,793 | 6 | — | 0 |
| `nlre--parse-set` | Lisp | 18,573 | 174,716 | 2 | — | 0 |
| `comment-padright` | Lisp | 18,355 | 8,743,058 | 1 | 1 | 18,355 |
| `and` | special | 18,106 | 1,654,876 | 7 | — | 0 |
| `nelisp--motion-skip-backward` | Lisp | 17,956 | 55,449 | 1 | — | 0 |
| `funcall` | primitive | 17,846 | 169,720,428 | 7 | — | 0 |
| `emacs-syntax-table-current` | Lisp | 17,714 | 24,329 | 7 | — | 0 |
| `nlre--nat-decline` | Lisp | 17,650 | 17,650 | 10 | — | 0 |
| `nlre--nat-looking-at-program` | Lisp | 17,035 | 576,770 | 2 | — | 0 |
| `kill-local-variable` | primitive | 17,005 | 322,547 | 2 | 2 | 17,005 |
| `comment-normalize-vars` | Lisp | 15,955 | 506,213 | 1 | 1 | 15,955 |
| `nlre--la-note` | Lisp | 15,824 | 22,897 | 2 | — | 15,824 |
| `hash-table-count` | primitive | 15,783 | 15,783 | 26 | — | 0 |
| `emacs-buffer-builtins--indirect-edit` | Lisp | 15,573 | 47,041 | 1 | — | 0 |
| `nlre--nat-narrow-text` | Lisp | 15,566 | 70,334 | 3 | — | 15,566 |
| `cl-some` | Lisp | 15,395 | 46,029 | 2 | — | 0 |
| `nlre--current-translate-table` | Lisp | 15,114 | 95,436 | 9 | — | 0 |
| `emacs-cc-search-1--note-line-motion` | Lisp | 14,928 | 94,382 | 1 | — | 0 |
| `eval` | primitive | 14,632 | 19,916 | 4 | — | 0 |
| `symbol-function` | primitive | 13,898 | 13,898 | 2 | — | 0 |
| `nelisp--chartab-native-object-p` | Lisp | 13,629 | 18,660 | 3 | — | 0 |
| `macroexp--all-clauses` | Lisp | 13,114 | 151,311 | 4 | — | 13,114 |
| `nlre--nat-run` | Lisp | 13,030 | 32,516 | 8 | — | 0 |
| `copy-sequence` | primitive | 12,085 | 12,085 | 23 | — | 0 |
| `apply` | primitive | 11,988 | 119,213 | 15 | — | 0 |
| `concat` | primitive | 11,888 | 11,888 | 10 | 143 | 0 |
| `macroexpand-all` | Lisp | 11,553 | 1,855,240 | 1 | — | 0 |
| `nelisp-buffer-local-make` | Lisp | 11,394 | 79,091 | 1 | — | 11,394 |
| `fixnump` | Lisp | 11,237 | 16,457 | 15 | — | 0 |
| `nlre-string-match-lisp` | Lisp | 11,168 | 10,267,517 | 6 | — | 11,168 |
| `syntax-table` | primitive | 11,084 | 35,413 | 7 | — | 0 |
| `nlre--read-translate-table` | Lisp | 11,054 | 66,330 | 1 | — | 0 |
| `when` | Lisp | 10,934 | 24,253,979 | 8 | — | 0 |
| `nlre--nat-reuse-syntax-program` | Lisp | 10,919 | 17,733 | 7 | — | 0 |
| `nlre--nat-repeat` | Lisp | 10,840 | 68,172 | 6 | — | 10,840 |
| `nelisp-buffer-local--note` | Lisp | 10,660 | 14,752 | 4 | — | 0 |
| `nlre--seq-nodes` | Lisp | 10,398 | 10,398 | 19 | — | 0 |
| `nlre--nat-letter-p` | Lisp | 10,346 | 10,346 | 7 | — | 10,346 |
| `nelisp--fx-make-record` | Lisp | 10,163 | 14,455 | 1 | — | 0 |
| `nlre--sm-quick` | Lisp | 9,902 | 88,620 | 5 | — | 0 |
| `nelisp--fx-register` | Lisp | 9,718 | 24,155,782 | 1 | — | 0 |
| `match-string` | Lisp | 9,157 | 31,341 | 3 | — | 0 |
| `comment-region-default` | Lisp | 9,111 | 169,147,042 | 1 | 1 | 9,111 |
| `nlre--nat-bsearch-narrowed` | Lisp | 9,012 | 149,789 | 1 | — | 0 |
| `nelisp--char-table-epoch` | runtime primitive | 8,862 | 8,862 | 6 | — | 0 |
| `logior` | primitive | 8,789 | 8,789 | 17 | — | 0 |
| `nlre--search-translate-table` | Lisp | 8,759 | 104,195 | 9 | — | 0 |
| `nlre--nat-maps-fill` | Lisp | 8,740 | 1,347,144 | 1 | — | 0 |
| `make-hash-table` | primitive | 8,593 | 8,593 | 2 | — | 0 |
| `nelisp--motion-parse-skip-spec` | Lisp | 8,292 | 8,926 | 2 | — | 0 |
| `nelisp-buffer-local--free` | Lisp | 8,254 | 69,337 | 2 | — | 0 |
| `nelisp--fx-inline-local-lambdas` | Lisp | 8,121 | 5,949,368 | 1 | — | 0 |
| `nlre--nat-bsearch-narrow` | Lisp | 8,120 | 49,583 | 1 | — | 0 |
| `emacs-buffer-builtins--change-edit` | Lisp | 8,108 | 58,663 | 1 | — | 0 |
| `nelisp--check-symbol` | Lisp | 8,027 | 8,027 | 23 | — | 0 |
| `emacs-cc-search-1--beginning-of-line-scan` | Lisp | 7,958 | 125,864 | 2 | — | 0 |
| `search-forward` | primitive | 7,829 | 159,210 | 1 | 37 | 7,829 |
| `booleanp` | Lisp | 7,772 | 7,772 | 12 | — | 0 |
| `nelisp--fx-register-1` | Lisp | 7,727 | 24,146,064 | 1 | — | 0 |
| `nlre--nat-sm-assertions` | Lisp | 7,572 | 466,014 | 6 | — | 0 |
| `run-hook-with-args` | primitive | 7,486 | 9,733 | 2 | 9 | 0 |
| `nlre--setup-syntax-table` | Lisp | 7,372 | 24,866 | 1 | — | 0 |
| `bytecomp--check-eq-args` | Lisp | 7,308 | 10,663 | 3 | — | 7,308 |
| `line-beginning-position` | primitive | 7,198 | 104,301 | 2 | — | 0 |
| `emacs-buffer--native-property-text-commit` | Lisp | 7,125 | 20,635 | 1 | — | 7,125 |
| `nlre--nat-context-fill` | Lisp | 6,895 | 13,970 | 1 | — | 6,895 |
| `nelisp--fx-active-p` | Lisp | 6,641 | 8,669 | 2 | — | 0 |
| `nelisp-buffer-local--release` | Lisp | 6,608 | 212,478 | 2 | — | 0 |
| `comment-string-strip` | Lisp | 6,452 | 2,821,458 | 2 | 2 | 6,452 |
| `nelisp--bytecode-skip-chars-backward` | Lisp | 6,432 | 61,881 | 1 | — | 0 |
| `nelisp--closure-cons` | runtime primitive | 6,393 | 20,291 | 5 | — | 0 |
| `/=` | primitive | 6,384 | 6,384 | 14 | — | 0 |
| `beginning-of-line` | primitive | 6,371 | 132,235 | 2 | 4 | 0 |
| `local-variable-p` | primitive | 6,332 | 35,020 | 2 | 23 | 6,332 |
| `nelisp--fx-compile` | Lisp | 6,187 | 22,624,550 | 1 | — | 0 |
| `nlre--set-kind-ranges` | Lisp | 6,120 | 6,120 | 2 | — | 6,120 |
| `emacs-char-table-extra-slot` | Lisp | 6,051 | 21,498 | 1 | — | 0 |
| `nlre-match-beginning` | Lisp | 5,942 | 11,780 | 3 | — | 0 |
| `nlre--nat-bol-ascii-start-p` | Lisp | 5,912 | 5,912 | 4 | — | 5,912 |
| `delete-char` | primitive | 5,835 | 85,501 | 1 | 1 | 0 |
| `nlre--canon-builtin-equal-p` | Lisp | 5,718 | 22,725 | 1 | — | 5,718 |
| `comment-region` | Lisp | 5,555 | 169,690,005 | 1 | 1 | 5,555 |
| `nlre--ct-epoch-sync` | Lisp | 5,492 | 12,689 | 1 | — | 0 |
| `bytecomp--dodgy-eq-arg-p` | Lisp | 5,439 | 5,439 | 7 | — | 5,439 |
| `emacs-char-table--native-p` | Lisp | 5,342 | 9,196 | 2 | — | 0 |
| `nelisp--syntax-table-object-p` | Lisp | 5,301 | 12,012 | 1 | — | 0 |
| `defvar` | special | 5,284 | 5,284 | 4 | — | 0 |
| `regexp-quote` | primitive | 5,141 | 6,092 | 3 | 9 | 0 |
| `copy-marker` | primitive | 5,091 | 10,703 | 1 | 1 | 0 |
| `nelisp-delete-region` | Lisp | 4,934 | 63,597 | 1 | — | 0 |
| `nelisp-buffer-local--redirect` | Lisp | 4,832 | 35,344 | 4 | — | 4,832 |
| `nelisp--fx-trace-file` | Lisp | 4,751 | 5,455 | 1 | — | 0 |
| `nlre--refresh-translate-memo` | Lisp | 4,729 | 78,081 | 1 | — | 4,729 |
| `nthcdr` | primitive | 4,591 | 13,033 | 10 | — | 0 |
| `nlre-match-end` | Lisp | 4,566 | 10,404 | 3 | — | 0 |
| `nelisp--function-epoch` | runtime primitive | 4,482 | 4,482 | 18 | — | 0 |
| `condition-case` | special | 4,408 | 25,122,673 | 4 | — | 0 |
| `nlre--install-syntax-cache-hook` | Lisp | 4,359 | 17,048 | 1 | — | 0 |
| `nlre--nat-program-cls` | Lisp | 4,260 | 8,690,441 | 6 | — | 0 |
| `nelisp--fx-register-fn` | Lisp | 4,235 | 24,133,338 | 1 | — | 0 |
| `nlre--expand-search-spaces` | Lisp | 4,185 | 4,185 | 9 | — | 4,185 |
| `nelisp--looking-at-reference` | Lisp | 4,167 | 588,588 | 2 | — | 0 |
| `nelisp--fx-env-ok-p` | Lisp | 4,137 | 4,137 | 1 | — | 4,137 |
| `nelisp--fx-retry-errored` | Lisp | 4,106 | 4,106 | 1 | — | 0 |
| `nlre--native-case-table-p` | Lisp | 4,069 | 16,509 | 2 | — | 4,069 |
| `nlre--nat-looking-at` | Lisp | 4,054 | 580,824 | 2 | — | 0 |
| `nelisp--profiler-control` | runtime primitive | 3,977 | 3,977 | 1 | — | 0 |
| `eql` | primitive | 3,949 | 4,471 | 8 | — | 0 |
| `current-case-table` | primitive | 3,933 | 8,692 | 1 | — | 0 |
| `nlre--translate-owner-p` | Lisp | 3,902 | 7,022 | 1 | — | 3,902 |
| `emacs-buffer--increment-ext-modified-tick` | Lisp | 3,865 | 4,430 | 1 | — | 3,865 |
| `nlre--nat-set-map` | Lisp | 3,832 | 3,832 | 4 | — | 0 |
| `nlre--looking-at-1` | Lisp | 3,597 | 584,421 | 2 | — | 0 |
| `nlre--nat-anchored-program` | Lisp | 3,593 | 480,286 | 4 | — | 0 |
| `standard-category-table` | primitive | 3,530 | 4,297 | 1 | — | 0 |
| `marker-position` | primitive | 3,404 | 5,188 | 1 | 1 | 0 |
| `set-marker` | primitive | 3,301 | 9,943 | 1 | 1 | 0 |
| `emacs-buffer-builtins--delete-char-next` | runtime primitive | 3,275 | 74,430 | 1 | — | 0 |
| `nlre--ascii-set-plan` | Lisp | 3,254 | 146,961 | 2 | — | 0 |
| `buffer-live-p` | primitive | 3,054 | 4,900 | 2 | — | 0 |
| `comment-quote-nested` | Lisp | 3,010 | 2,824,468 | 1 | 1 | 3,010 |
| `make-closure` | primitive | 2,945 | 2,945 | 1 | 241 | 0 |
| `nlre--nat-cache-valid-p` | Lisp | 2,870 | 2,870 | 7 | — | 0 |
| `emacs-buffer-builtins--run-edit` | Lisp | 2,810 | 49,851 | 1 | — | 0 |
| `nlre--nat-maps-evict` | Lisp | 2,799 | 4,431 | 1 | — | 2,799 |
| `emacs-cc-search-1--line-beginning-position-scan` | runtime primitive | 2,721 | 2,721 | 2 | — | 0 |
| `nlre--nat-unicode-set-p` | Lisp | 2,685 | 2,685 | 3 | — | 0 |
| `makunbound` | primitive | 2,666 | 2,666 | 2 | — | 0 |
| `emacs-buffer--native-buffer-p` | Lisp | 2,653 | 3,308 | 1 | — | 2,653 |
| `if` | special | 2,425 | 25,066,369 | 1 | — | 0 |
| `standard-case-table` | primitive | 2,380 | 3,660 | 2 | — | 0 |
| `nlre--nat-looking-at-line` | Lisp | 2,288 | 2,288 | 2 | — | 0 |
| `nlre--ct-epoch` | Lisp | 2,237 | 6,068 | 1 | — | 0 |
| `bytecomp--check-memq-args` | Lisp | 2,218 | 4,302 | 1 | — | 2,218 |
| `undo-auto-amalgamate` | Lisp | 2,208 | 2,730 | 1 | 1 | 2,208 |
| `nlre--nat-run-region` | Lisp | 2,188 | 35,408 | 1 | — | 0 |
| `emacs-buffer--ensure-text-property-ext` | Lisp | 2,184 | 2,184 | 2 | — | 2,184 |
| `emacs-char-table-p` | Lisp | 2,142 | 7,411 | 1 | — | 0 |
| `append` | primitive | 2,135 | 2,135 | 2 | — | 0 |
| `emacs-buffer--ext-base-buffer` | Lisp | 2,134 | 2,134 | 1 | — | 2,134 |
| `emacs-buffer-builtins--indirect-family` | Lisp | 2,113 | 5,203 | 1 | — | 0 |
| `emacs-buffer--native-property-owner` | Lisp | 2,095 | 2,095 | 1 | — | 2,095 |
| `nelisp-buffer-local--bound-in-frame-p` | Lisp | 2,034 | 55,981 | 2 | — | 0 |
| `nlre--nat-narrow-fold-ok` | Lisp | 2,000 | 2,249 | 1 | — | 0 |
| `or` | special | 1,995 | 4,002 | 2 | — | 0 |
| `nlre--nat-set-bytes` | Lisp | 1,944 | 1,944 | 2 | — | 0 |
| `emacs-char-table--check-table` | Lisp | 1,941 | 9,352 | 1 | — | 0 |
| `emacs-char-table--standalone-p` | Lisp | 1,644 | 2,308 | 2 | — | 0 |
| `nlre--nat-program` | Lisp | 1,632 | 90,557 | 1 | — | 0 |
| `nlre--nat-bsearch` | Lisp | 1,592 | 1,592 | 1 | — | 0 |
| `recordp` | primitive | 1,488 | 1,488 | 5 | — | 0 |
| `emacs-buffer-builtins--native-nelisp-delete-region` | Lisp | 1,477 | 1,477 | 1 | — | 0 |
| `char-table-p` | primitive | 1,455 | 1,455 | 3 | — | 0 |
| `nelisp-buffer-len` | Lisp | 1,360 | 1,360 | 4 | — | 0 |
| `nelisp--run-hook-value` | Lisp | 1,334 | 1,334 | 2 | — | 0 |
| `nelisp-casetab--ensure-standard-initialized` | Lisp | 1,280 | 1,280 | 2 | — | 0 |
| `prefix-numeric-value` | primitive | 1,198 | 1,508 | 1 | 1 | 0 |
| `nelisp-copy-marker` | Lisp | 1,092 | 4,019 | 1 | — | 0 |
| `comment-padleft` | Lisp | 1,033 | 1,033 | 1 | 1 | 1,033 |
| `unless` | Lisp | 1,033 | 8,045 | 2 | — | 0 |
| `emacs-buffer--native-property-state` | Lisp | 998 | 4,185 | 1 | — | 998 |
| `unwind-protect` | special | 983 | 169,702,843 | 1 | — | 0 |
| `setplist` | primitive | 908 | 908 | 2 | — | 0 |
| `set-match-data` | primitive | 863 | 863 | 1 | — | 0 |
| `vectorp` | primitive | 816 | 816 | 3 | — | 0 |
| `nelisp--fx-hopeless-p` | Lisp | 778 | 778 | 1 | — | 0 |
| `nelisp--category-standard` | Lisp | 767 | 767 | 1 | — | 0 |
| `nelisp-buffer-p` | Lisp | 655 | 655 | 1 | — | 0 |
| `markerp` | primitive | 646 | 646 | 2 | 4 | 0 |
| `nlre--nat-layout-ok` | Lisp | 637 | 637 | 1 | — | 0 |
| `nelisp--native-recordp` | runtime primitive | 604 | 604 | 2 | — | 0 |
| `remq` | Lisp | 586 | 586 | 1 | — | 0 |
| `<` | primitive | 580 | 580 | 1 | — | 0 |
| `nelisp-point-min` | Lisp | 575 | 915 | 1 | — | 0 |
| `char-table-extra-slot` | primitive | 574 | 574 | 1 | — | 0 |
| `=` | primitive | 566 | 566 | 1 | — | 0 |
| `nelisp--record-set` | Lisp | 565 | 565 | 1 | — | 0 |
| `nelisp-buffer-size` | Lisp | 564 | 904 | 1 | — | 0 |
| `listp` | primitive | 544 | 544 | 2 | — | 0 |
| `emacs-char-table-ascii-values` | Lisp | 527 | 527 | 1 | — | 0 |
| `match-data` | primitive | 524 | 524 | 1 | — | 0 |
| `floatp` | primitive | 522 | 522 | 2 | — | 0 |
| `undo-auto--last-boundary-amalgamating-number` | Lisp | 522 | 522 | 1 | 1 | 522 |
| `nelisp-buffer-text-properties` | Lisp | 495 | 495 | 1 | — | 0 |
| `char-table-subtype` | primitive | 491 | 491 | 1 | — | 0 |
| `nelisp--closure-p` | runtime primitive | 341 | 341 | 1 | — | 0 |
| `nelisp-buffer--ambient` | Lisp | 305 | 305 | 1 | — | 0 |
| `quote` | special | 172 | 172 | 1 | — | 0 |

</details>

## Indent

Recorded 352,315 activations and 726,240,556 self Ir. The profiler counted 3,892 unnamed activations, recovered 0 frames, and dropped 0 edges. The accounting windows used 365,141,950 Ir.

| Tier | Self Ir | Share of recorded self Ir |
| --- | ---: | ---: |
| tree | 1,610,098 | 0.22% |
| fx | 141,779,397 | 19.52% |
| bytecode | 125,184,475 | 17.24% |
| native | 282,287,292 | 38.87% |
| subr | 175,379,294 | 24.15% |

GNU-named primitives accounted for 200,936 recorded activations (57.03%) and 181,140,353 self Ir (24.94%).

### Ten primitives by inclusive Ir

| Primitive | Self Ir | Inclusive Ir | NeLisp calls | GNU Lisp entries | GNU C entries | Call share | Coverage |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| `funcall` | 389,778 | 726,863,431 | 165 | — | 4 | 0.05% | Call paths |
| `parse-partial-sexp` | 3,665,862 | 303,990,561 | 1,801 | 1,801 | 1,801 | 0.51% | Syntax motion |
| `scan-sexps` | 12,636,391 | 142,524,516 | 900 | 900 | 900 | 0.26% | Syntax motion |
| `run-hook-with-args` | 196,802 | 81,253,150 | 98 | 12 | 312 | 0.03% | Call paths and timed progress |
| `message` | 357,713 | 79,416,080 | 98 | 5 | 5 | 0.03% | Timed progress and formatting |
| `insert-char` | 253,927 | 66,238,265 | 300 | — | 300 | 0.09% | Edits |
| `format-message` | 460,439 | 33,993,737 | 98 | — | — | 0.03% | Formatting |
| `format` | 3,164,946 | 33,278,869 | 96 | — | — | 0.03% | Formatting |
| `looking-at` | 7,878,006 | 33,029,159 | 1,705 | 1,519 | 1,519 | 0.48% | Regexp entry and matching |
| `re-search-forward` | 390,057 | 31,554,423 | 302 | 342 | 342 | 0.09% | Regexp entry and matching |

<details>
<summary>All recorded functions and primitives</summary>

| Function | Kind | Self Ir | Inclusive Ir | NeLisp calls | GNU calls | Bytecode self Ir |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `emacs-syntax-table-parse-partial-sexp` | Lisp | 64,147,244 | 300,324,699 | 1,801 | — | 0 |
| `nelisp--cc03-scan` | Lisp | 51,954,258 | 98,406,597 | 900 | — | 0 |
| `nelisp--rx-exec` | runtime primitive | 27,512,550 | 27,512,550 | 509 | — | 0 |
| `syntax-propertize` | Lisp | 22,510,701 | 129,839,308 | 302 | 301 | 22,510,701 |
| `[unattributed]` | unnamed | 17,857,541 | 888,473,878 | 3,892 | — | 6,888,806 |
| `nelisp--env-globals-op` | runtime primitive | 15,809,058 | 15,809,058 | 3,063 | — | 0 |
| `emacs-syntax-table--parse-interval` | Lisp | 14,630,088 | 18,642,388 | 2,400 | — | 0 |
| `nelisp--syntax-pending-propertize` | Lisp | 14,438,569 | 21,683,744 | 4,225 | — | 0 |
| `scan-sexps` | primitive | 12,636,391 | 142,524,516 | 900 | 900 | 0 |
| `emacs-syntax-table-current` | Lisp | 12,207,815 | 16,870,445 | 4,934 | — | 0 |
| `nelisp--format-full` | Lisp | 11,169,740 | 27,604,276 | 96 | — | 0 |
| `boundp` | primitive | 10,924,380 | 10,924,552 | 20,999 | 49 | 0 |
| `fboundp` | primitive | 10,152,189 | 10,152,189 | 30,569 | — | 0 |
| `emacs-buffer-builtins--public-change` | Lisp | 9,836,403 | 61,561,081 | 300 | — | 0 |
| `nelisp-ov--native-properties-empty-p` | Lisp | 9,092,541 | 20,859,417 | 3,201 | — | 0 |
| `looking-at` | primitive | 7,878,006 | 33,029,159 | 1,705 | 1,519 | 0 |
| `vector` | primitive | 6,960,555 | 6,960,555 | 9,335 | 4 | 0 |
| `emacs-buffer--ext-text-props` | Lisp | 6,830,934 | 6,830,934 | 3,201 | — | 6,830,934 |
| `nelisp--char-table-epoch` | runtime primitive | 6,672,724 | 6,672,724 | 4,066 | — | 0 |
| `nelisp--bytecode-end-of-line` | Lisp | 6,511,738 | 9,303,784 | 500 | — | 0 |
| `calculate-lisp-indent` | Lisp | 6,365,198 | 308,249,410 | 202 | 202 | 6,365,198 |
| `nelisp-syntax-table-properties-p` | Lisp | 6,096,599 | 33,667,687 | 3,001 | — | 0 |
| `lisp-indent-calc-next` | Lisp | 5,793,907 | 524,949,905 | 500 | 500 | 5,793,907 |
| `nelisp--scan-skip-fwd` | Lisp | 5,722,314 | 9,373,254 | 2,200 | — | 0 |
| `nelisp--gb-char` | runtime primitive | 5,640,300 | 5,640,300 | 10,445 | — | 0 |
| `emacs-syntax-table--parse-subject` | Lisp | 5,561,896 | 6,899,253 | 2,401 | — | 0 |
| `point-max` | primitive | 5,281,920 | 5,281,920 | 8,384 | — | 0 |
| `emacs-syntax-table-set-current` | Lisp | 5,137,960 | 7,403,040 | 606 | — | 5,137,960 |
| `nelisp--syntax-scan-ascii` | Lisp | 5,088,990 | 7,047,772 | 901 | — | 0 |
| `ash` | primitive | 4,962,740 | 4,962,740 | 2,545 | — | 0 |
| `buffer-base-buffer` | primitive | 4,855,018 | 7,018,739 | 3,001 | — | 0 |
| `emacs-syntax-table--parse-ascii-codes` | Lisp | 4,829,484 | 10,377,022 | 2,101 | — | 0 |
| `emacs-cc-search-1--forward-line-scan` | runtime primitive | 4,631,310 | 4,631,310 | 94 | — | 0 |
| `buffer-chars-modified-tick` | primitive | 4,597,649 | 6,541,515 | 602 | — | 4,597,649 |
| `gethash` | primitive | 4,558,942 | 4,558,942 | 8,234 | — | 0 |
| `nelisp-buffer-local--redirect-vector` | Lisp | 4,522,711 | 20,598,365 | 915 | — | 4,522,711 |
| `not` | primitive | 4,402,938 | 4,933,364 | 14,174 | — | 0 |
| `syntax-table` | primitive | 4,215,554 | 15,096,481 | 3,133 | 604 | 0 |
| `buffer-modified-tick` | primitive | 4,197,605 | 9,866,831 | 1,192 | — | 0 |
| `nelisp--syntax-comment-style` | Lisp | 3,928,402 | 5,376,002 | 1,400 | — | 0 |
| `nelisp--scan-raw-at` | Lisp | 3,707,533 | 4,890,133 | 2,200 | — | 0 |
| `elisp-mode-syntax-propertize` | Lisp | 3,700,898 | 35,255,321 | 302 | — | 3,700,898 |
| `parse-partial-sexp` | primitive | 3,665,862 | 303,990,561 | 1,801 | 1,801 | 3,665,862 |
| `nelisp--syntax-propertize-at` | Lisp | 3,537,737 | 148,644,778 | 301 | — | 0 |
| `aset` | primitive | 3,302,757 | 3,302,757 | 1,829 | — | 0 |
| `current-buffer` | primitive | 3,293,018 | 3,293,018 | 7,899 | 643 | 0 |
| `lisp-indent-function` | Lisp | 3,262,157 | 185,204,998 | 200 | 200 | 3,262,157 |
| `goto-char` | primitive | 3,251,776 | 3,251,776 | 4,189 | 2,941 | 0 |
| `make-closure` | primitive | 3,234,993 | 3,234,993 | 1,208 | 1,446 | 0 |
| `emacs-buffer-builtins--run-before-change` | Lisp | 3,189,385 | 9,146,743 | 300 | — | 0 |
| `syntax-ppss-flush-cache` | Lisp | 3,180,567 | 3,585,713 | 602 | 601 | 3,180,567 |
| `format` | primitive | 3,164,946 | 33,278,869 | 96 | — | 0 |
| `emacs-buffer--native-property-owner` | Lisp | 3,140,405 | 3,140,405 | 1,499 | — | 3,140,405 |
| `progress-reporter-do-update` | Lisp | 3,116,594 | 93,672,434 | 120 | — | 3,116,594 |
| `line-beginning-position` | primitive | 3,085,852 | 9,895,013 | 1,243 | 248 | 0 |
| `nelisp--bytecode-current-column` | Lisp | 3,073,222 | 4,017,410 | 1,002 | — | 0 |
| `make-list` | primitive | 3,008,088 | 3,433,437 | 501 | 201 | 0 |
| `emacs-special-buffers--ensure-core-buffer` | Lisp | 2,831,219 | 23,384,992 | 196 | — | 0 |
| `point-min` | primitive | 2,772,350 | 2,772,350 | 4,450 | — | 0 |
| `nelisp--cc03-scan-args` | Lisp | 2,766,557 | 3,894,257 | 900 | — | 0 |
| `point` | primitive | 2,720,254 | 2,720,254 | 4,216 | — | 0 |
| `nelisp-buffer-p` | Lisp | 2,663,933 | 2,663,933 | 4,978 | — | 0 |
| `lisp-indent-region` | Lisp | 2,629,964 | 726,223,522 | 1 | 1 | 2,629,964 |
| `reverse` | primitive | 2,580,683 | 2,580,683 | 3,609 | — | 0 |
| `elt` | primitive | 2,517,992 | 2,517,992 | 1,404 | — | 0 |
| `emacs-buffer-builtins--public-insert-char` | Lisp | 2,506,940 | 65,984,338 | 300 | — | 0 |
| `nelisp--scan-run-end` | Lisp | 2,489,678 | 4,122,232 | 2,200 | — | 0 |
| `aref` | primitive | 2,430,722 | 2,430,722 | 3,164 | — | 0 |
| `nelisp--syntax-scan-vec` | Lisp | 2,423,478 | 2,423,478 | 2,200 | — | 0 |
| `nlre--nat-first-node` | Lisp | 2,421,987 | 9,577,086 | 15 | — | 2,421,987 |
| `nelisp--bytecode-indent-to` | Lisp | 2,324,112 | 73,988,670 | 300 | — | 2,324,112 |
| `lisp-indent-specform` | Lisp | 2,305,633 | 130,995,175 | 200 | 200 | 2,305,633 |
| `nelisp--restore-current-buffer` | Lisp | 2,200,298 | 2,876,498 | 392 | — | 0 |
| `indent-line-to` | Lisp | 2,175,060 | 81,874,445 | 400 | 400 | 2,175,060 |
| `internal--syntax-propertize` | Lisp | 2,138,510 | 133,133,257 | 301 | 300 | 2,138,510 |
| `backward-prefix-chars` | primitive | 2,071,243 | 8,652,837 | 200 | 200 | 0 |
| `nelisp-buffer--shift-markers-on-insert` | Lisp | 2,052,707 | 3,202,924 | 301 | — | 0 |
| `keywordp` | primitive | 2,008,361 | 2,331,872 | 1,244 | — | 0 |
| `beginning-of-line` | primitive | 1,968,444 | 10,518,182 | 1,003 | 1,005 | 0 |
| `buffer-string` | primitive | 1,921,035 | 8,999,915 | 196 | — | 0 |
| `emacs-cc-search-1--line-beginning-position-scan` | runtime primitive | 1,907,801 | 6,716,206 | 1,243 | — | 0 |
| `lisp-indent-line` | Lisp | 1,878,986 | 98,216,607 | 400 | 400 | 1,878,986 |
| `files--buffer-modified-value` | Lisp | 1,876,026 | 7,112,757 | 302 | — | 0 |
| `forward-sexp-default-function` | Lisp | 1,842,541 | 145,607,257 | 900 | — | 0 |
| `point-marker` | primitive | 1,829,163 | 4,354,838 | 705 | — | 0 |
| `nelisp-marker-delete` | Lisp | 1,801,223 | 4,291,118 | 800 | — | 0 |
| `emacs-buffer--native-property-state` | Lisp | 1,798,146 | 4,006,053 | 897 | — | 1,798,146 |
| `nelisp-goto-char` | Lisp | 1,794,417 | 3,158,497 | 1,003 | — | 0 |
| `emacs-special-buffers-append-to-buffer` | Lisp | 1,793,258 | 19,362,927 | 98 | — | 0 |
| `nelisp--tf-float-spec` | Lisp | 1,761,085 | 3,655,593 | 120 | — | 1,761,085 |
| `emacs-buffer--native-property-text-commit` | Lisp | 1,742,025 | 4,972,215 | 301 | — | 1,742,025 |
| `emacs-special-buffers--trim-message-log` | Lisp | 1,722,961 | 24,042,669 | 98 | — | 0 |
| `emacs-buffer-builtins--indirect-edit` | Lisp | 1,664,995 | 17,107,177 | 301 | — | 0 |
| `nelisp--scan-window` | Lisp | 1,632,554 | 1,632,554 | 900 | — | 0 |
| `<` | primitive | 1,629,466 | 1,629,466 | 500 | — | 0 |
| `nelisp--syntax-scan-aliased-p` | Lisp | 1,621,883 | 2,282,483 | 900 | — | 0 |
| `logior` | primitive | 1,562,562 | 1,562,562 | 3,022 | — | 0 |
| `nelisp--motion-eol` | Lisp | 1,549,323 | 3,460,527 | 240 | — | 0 |
| `make-local-variable` | primitive | 1,543,203 | 22,692,273 | 908 | 948 | 1,543,203 |
| `nelisp--bytecode-buffer-substring` | Lisp | 1,539,744 | 1,896,735 | 200 | — | 0 |
| `nelisp--syntax-scan-boring` | Lisp | 1,522,731 | 3,013,809 | 900 | — | 0 |
| `bufferp` | primitive | 1,497,136 | 1,497,136 | 4,264 | — | 0 |
| `nelisp-buffer-text-properties` | Lisp | 1,476,495 | 1,476,495 | 3,998 | — | 0 |
| `concat` | primitive | 1,398,366 | 1,398,366 | 1,070 | — | 0 |
| `nlre--nat-searchable-text` | Lisp | 1,392,249 | 2,017,171 | 507 | — | 0 |
| `emacs-cc-search-1--beginning-of-line-scan` | Lisp | 1,390,296 | 8,549,738 | 1,003 | — | 0 |
| `nelisp--tp-validate` | Lisp | 1,379,825 | 1,892,214 | 480 | — | 0 |
| `*` | primitive | 1,377,420 | 1,377,420 | 816 | 123 | 0 |
| `buffer-size` | primitive | 1,357,842 | 2,339,310 | 398 | — | 0 |
| `emacs-buffer-builtins--mutate-current-text-properties` | Lisp | 1,343,036 | 3,080,928 | 302 | — | 0 |
| `run-hook-wrapped` | primitive | 1,317,273 | 14,458,331 | 302 | 301 | 0 |
| `hash-table-count` | primitive | 1,316,055 | 1,316,055 | 3,622 | — | 0 |
| `nlre--syntax-looking-at` | Lisp | 1,273,422 | 12,399,845 | 164 | — | 0 |
| `nelisp--tf-cmp` | Lisp | 1,270,471 | 6,846,446 | 120 | — | 1,270,471 |
| `syntax-propertize-wholelines` | Lisp | 1,264,914 | 8,353,181 | 302 | 301 | 1,264,914 |
| `set-syntax-table` | primitive | 1,245,718 | 9,023,302 | 606 | 607 | 0 |
| `emacs-special-buffers--backend-call` | Lisp | 1,220,556 | 1,678,902 | 294 | — | 0 |
| `emacs-char-table--storage` | Lisp | 1,197,912 | 2,265,080 | 606 | — | 0 |
| `emacs-buffer-builtins--insert-char-next` | runtime primitive | 1,192,210 | 35,509,935 | 300 | — | 0 |
| `emacs-buffer-builtins--text-properties-at-around` | Lisp | 1,191,179 | 7,256,774 | 288 | — | 0 |
| `files--set-buffer-modified-value` | Lisp | 1,185,295 | 5,750,197 | 294 | — | 0 |
| `nelisp--tp-mutate` | Lisp | 1,177,353 | 5,573,080 | 494 | — | 0 |
| `nlre--nat-bsearch` | Lisp | 1,167,900 | 31,164,366 | 302 | — | 0 |
| `markerp` | primitive | 1,163,446 | 1,163,446 | 3,602 | 204 | 0 |
| `nelisp--format-plain` | Lisp | 1,143,239 | 2,229,191 | 96 | — | 0 |
| `emacs-buffer-builtins--native-nelisp-insert` | Lisp | 1,124,635 | 7,652,453 | 301 | — | 0 |
| `puthash` | primitive | 1,101,065 | 1,113,640 | 827 | — | 0 |
| `emacs-buffer--native-buffer-substring-around` | Lisp | 1,098,188 | 1,956,884 | 196 | — | 1,098,188 |
| `nlre--nat-pending-run` | Lisp | 1,092,912 | 6,060,951 | 164 | — | 0 |
| `default-value` | primitive | 1,092,600 | 4,036,500 | 300 | — | 1,092,600 |
| `eq` | primitive | 1,082,562 | 1,103,918 | 3,109 | 20 | 0 |
| `indirect-variable` | primitive | 1,077,414 | 5,130,810 | 934 | — | 1,077,414 |
| `buffer-live-p` | primitive | 1,010,868 | 1,553,693 | 787 | — | 0 |
| `get-buffer` | primitive | 1,009,246 | 2,710,488 | 392 | — | 0 |
| `files--column-at` | Lisp | 995,076 | 4,076,293 | 300 | — | 995,076 |
| `forward-sexp` | Lisp | 994,258 | 146,601,515 | 900 | — | 994,258 |
| `nlre--posix-class-p` | Lisp | 994,034 | 1,578,943 | 180 | — | 0 |
| `nelisp--tp-apply-mutation` | Lisp | 987,029 | 1,440,331 | 398 | — | 0 |
| `nlre--nat-cls-fill` | Lisp | 967,281 | 3,797,254 | 164 | — | 0 |
| `nelisp--format-field-properties` | Lisp | 944,830 | 12,118,393 | 288 | — | 0 |
| `nelisp--gb-column` | runtime primitive | 944,188 | 944,188 | 1,002 | — | 0 |
| `nlre--nat-looking-at-program` | Lisp | 944,179 | 12,253,890 | 205 | — | 0 |
| `syntax-after` | Lisp | 943,220 | 4,364,820 | 200 | — | 0 |
| `emacs-special-buffers-message` | Lisp | 934,717 | 79,025,831 | 98 | — | 0 |
| `char-to-string` | primitive | 922,308 | 922,308 | 483 | — | 0 |
| `files--buffer-point-value` | Lisp | 907,500 | 1,350,000 | 300 | — | 0 |
| `lsh` | Lisp | 863,370 | 2,488,750 | 905 | — | 0 |
| `nelisp--fxc-comp` | Lisp | 860,273 | 10,228,067 | 35 | — | 0 |
| `emacs-buffer--native-buffer-substring` | runtime primitive | 858,696 | 858,696 | 196 | — | 0 |
| `nelisp-buffer--chain-marker` | Lisp | 854,224 | 2,419,379 | 800 | — | 0 |
| `files--tab-width` | Lisp | 840,000 | 1,084,500 | 300 | — | 0 |
| `nelisp-buffer-len` | Lisp | 830,620 | 830,620 | 2,443 | — | 0 |
| `apply` | primitive | 823,597 | 4,279,978 | 227 | — | 0 |
| `nelisp--tf-spec` | Lisp | 820,582 | 4,798,615 | 240 | — | 820,582 |
| `emacs-special-buffers--find-buffer` | Lisp | 815,095 | 3,591,326 | 196 | — | 0 |
| `emacs-buffer--property-current-buffer` | Lisp | 801,640 | 1,305,556 | 196 | — | 801,640 |
| `nlre--nat-syntax-key` | Lisp | 801,629 | 2,540,927 | 361 | — | 0 |
| `nelisp-insert` | Lisp | 793,123 | 19,470,602 | 301 | — | 0 |
| `nlre--nat-cache-entry` | Lisp | 775,898 | 13,952,749 | 377 | — | 0 |
| `emacs-buffer--native-buffer-string-around` | Lisp | 775,830 | 6,990,056 | 196 | — | 775,830 |
| `nelisp-buffer--unchain-marker` | Lisp | 773,095 | 1,517,095 | 800 | — | 0 |
| `remhash` | primitive | 766,704 | 766,704 | 802 | — | 0 |
| `emacs-syntax-table--parse-ascii-run` | Lisp | 757,500 | 757,500 | 300 | — | 0 |
| `emacs-buffer-builtins--text-properties-at-arguments` | Lisp | 741,129 | 3,033,084 | 288 | — | 0 |
| `emacs-buffer--increment-ext-modified-tick` | Lisp | 738,187 | 905,860 | 301 | — | 738,187 |
| `nlre--nat-cls-code` | Lisp | 736,703 | 1,139,819 | 128 | — | 736,703 |
| `nelisp--motion-forward-line` | Lisp | 722,165 | 4,182,692 | 240 | — | 0 |
| `progress-reporter-echo-area` | Lisp | 715,859 | 80,388,795 | 98 | — | 715,859 |
| `nlre--nat-run-buffer` | Lisp | 715,442 | 27,913,417 | 343 | — | 0 |
| `record` | primitive | 714,393 | 714,393 | 801 | 11 | 0 |
| `emacs-buffer-builtins--insert-char-properties` | Lisp | 709,500 | 903,600 | 300 | — | 709,500 |
| `emacs-buffer-builtins--insert-char-inherit-p` | Lisp | 706,500 | 852,600 | 300 | — | 706,500 |
| `emacs-char-table--native-syntax-p` | Lisp | 697,508 | 879,308 | 606 | — | 0 |
| `files--buffer-key` | Lisp | 694,713 | 1,114,297 | 596 | — | 0 |
| `nlre--nat-prepare-syntax-subject` | Lisp | 686,878 | 802,990 | 164 | — | 0 |
| `pos-bol` | primitive | 679,184 | 679,184 | 300 | — | 0 |
| `emacs-buffer-builtins--change-edit` | Lisp | 657,958 | 17,948,011 | 301 | — | 0 |
| `emacs-buffer--ensure-text-property-ext` | Lisp | 657,384 | 657,384 | 602 | — | 657,384 |
| `-` | primitive | 654,351 | 654,351 | 183 | 120 | 0 |
| `emacs-buffer--native-buffer-p` | Lisp | 651,567 | 973,126 | 497 | — | 651,567 |
| `nelisp--gb-find-char` | runtime primitive | 650,498 | 650,498 | 740 | — | 0 |
| `stringp` | primitive | 645,251 | 645,251 | 2,319 | — | 0 |
| `emacs-buffer--ext-base-buffer` | Lisp | 642,334 | 642,334 | 301 | — | 642,334 |
| `emacs-buffer-builtins--indirect-family` | Lisp | 636,013 | 1,566,103 | 301 | — | 0 |
| `nelisp--buffer-multibyte-p` | Lisp | 630,738 | 1,019,538 | 300 | — | 0 |
| `emacs-buffer-builtins--insert-char-recording` | Lisp | 628,130 | 36,138,065 | 300 | — | 0 |
| `emacs-buffer-builtins--native-text-properties-at` | Lisp | 616,558 | 2,050,431 | 288 | — | 0 |
| `files--native-buffer-p` | Lisp | 607,951 | 1,317,533 | 300 | — | 0 |
| `match-data` | primitive | 606,900 | 606,900 | 242 | 308 | 0 |
| `integerp` | primitive | 604,287 | 604,287 | 2,099 | — | 0 |
| `eql` | primitive | 601,911 | 696,393 | 890 | 740 | 0 |
| `/` | primitive | 593,730 | 593,730 | 337 | 244 | 0 |
| `nelisp-buffer-narrow-end` | Lisp | 592,620 | 592,620 | 1,743 | — | 0 |
| `nelisp-buffer-tick` | Lisp | 583,838 | 583,838 | 1,199 | — | 0 |
| `nelisp--live-buffer-arg` | Lisp | 578,220 | 945,524 | 392 | — | 0 |
| `let*` | special | 577,378 | 16,672,827 | 34 | — | 0 |
| `emacs-cc-census-other-w302--arity` | Lisp | 551,454 | 640,242 | 302 | — | 0 |
| `set-buffer` | primitive | 550,424 | 1,495,948 | 392 | 331 | 0 |
| `nlre--nat-buffer-text` | Lisp | 548,187 | 573,877 | 302 | — | 0 |
| `nelisp--fxc-emit` | Lisp | 542,342 | 731,780 | 56 | — | 0 |
| `set-match-data` | primitive | 538,622 | 538,622 | 242 | 308 | 0 |
| `emacs-buffer-builtins--text-property-object` | Lisp | 536,544 | 1,035,072 | 288 | — | 0 |
| `nelisp--tp-list` | Lisp | 529,540 | 726,644 | 388 | — | 0 |
| `insert` | primitive | 523,160 | 812,255 | 98 | — | 0 |
| `member` | primitive | 515,028 | 515,028 | 496 | 112 | 0 |
| `make-hash-table` | primitive | 512,245 | 512,245 | 96 | — | 0 |
| `emacs-special-buffers--core-buffer-substrate-p` | Lisp | 507,681 | 944,959 | 196 | — | 0 |
| `emacs-buffer--copy-buffer-properties-to-string` | Lisp | 497,312 | 1,358,160 | 196 | — | 497,312 |
| `emacs-buffer-builtins--barf-if-buffer-read-only` | Lisp | 491,617 | 949,417 | 300 | — | 0 |
| `string=` | primitive | 490,558 | 668,830 | 96 | — | 0 |
| `let` | special | 478,357 | 14,205,047 | 64 | — | 0 |
| `multibyte-string-p` | primitive | 474,776 | 474,776 | 969 | — | 0 |
| `truncate` | primitive | 474,112 | 756,184 | 336 | 120 | 0 |
| `nlre--nat-pending-looking-at` | Lisp | 467,102 | 8,764,362 | 164 | — | 0 |
| `format-message` | primitive | 460,439 | 33,993,737 | 98 | — | 0 |
| `nlre--nat-cache-valid-p` | Lisp | 455,169 | 2,981,811 | 360 | — | 0 |
| `nelisp--format-integer` | Lisp | 449,442 | 1,471,971 | 96 | — | 0 |
| `syntax--lbp` | Lisp | 447,964 | 6,603,651 | 240 | 239 | 447,964 |
| `nlre--nat-program-syn` | Lisp | 447,955 | 455,751 | 302 | — | 0 |
| `emacs-special-buffers-ensure-buffer` | Lisp | 444,905 | 24,943,043 | 196 | — | 0 |
| `nelisp--w202-position` | Lisp | 443,520 | 443,520 | 1,344 | — | 0 |
| `emacs-special-buffers-special-buffer-p` | Lisp | 441,064 | 643,336 | 196 | — | 0 |
| `nelisp-buffer--marker-table` | Lisp | 439,636 | 1,064,717 | 301 | — | 0 |
| `emacs-buffer-builtins--native-property-read-target` | Lisp | 438,912 | 750,240 | 288 | — | 0 |
| `buffer-substring` | primitive | 433,079 | 2,389,963 | 396 | 214 | 0 |
| `set-buffer-modified-p` | primitive | 429,437 | 6,179,634 | 294 | — | 0 |
| `car` | primitive | 416,640 | 416,640 | 2,240 | — | 0 |
| `nlre--ascii-set-plan-build` | Lisp | 410,824 | 777,494 | 2 | — | 410,824 |
| `syntax-propertize--in-process-p` | Lisp | 405,146 | 405,146 | 602 | 601 | 405,146 |
| `files--host-buffer-available-p` | Lisp | 398,782 | 609,982 | 300 | — | 0 |
| `nelisp-buffer-size` | Lisp | 395,618 | 633,278 | 699 | — | 0 |
| `memq` | primitive | 395,126 | 395,126 | 824 | 29,205 | 0 |
| `nlre--nat-compile` | Lisp | 394,066 | 10,139,573 | 7 | — | 0 |
| `re-search-forward` | primitive | 390,057 | 31,554,423 | 302 | 342 | 0 |
| `funcall` | primitive | 389,778 | 726,863,431 | 165 | — | 0 |
| `emacs-buffer-builtins--property-bounds` | Lisp | 376,416 | 376,416 | 288 | — | 0 |
| `emacs-syntax-table--check-table` | Lisp | 374,544 | 374,544 | 606 | — | 0 |
| `nelisp-buffer-narrow-start` | Lisp | 374,340 | 374,340 | 1,101 | — | 0 |
| `nelisp--digit-char-p` | Lisp | 373,906 | 373,906 | 768 | — | 0 |
| `nelisp--case-modiff-ticks` | Lisp | 371,960 | 2,310,710 | 301 | — | 0 |
| `=` | primitive | 369,725 | 369,725 | 121 | — | 0 |
| `emacs-char-table--native-ref` | Lisp | 365,312 | 647,340 | 128 | — | 0 |
| `emacs-buffer-builtins--report-interval-modification` | Lisp | 364,734 | 364,734 | 300 | — | 0 |
| `emacs-special-buffers--standalone-p` | Lisp | 363,092 | 460,700 | 294 | — | 0 |
| `nelisp-buffer--ambient` | Lisp | 361,262 | 361,262 | 897 | — | 0 |
| `message` | primitive | 357,713 | 79,416,080 | 98 | 5 | 0 |
| `get-char-property` | primitive | 354,600 | 1,658,000 | 200 | — | 0 |
| `emacs-special-buffers-read-only-p` | Lisp | 347,118 | 492,550 | 196 | — | 0 |
| `min` | primitive | 347,076 | 347,076 | 120 | 120 | 0 |
| `nelisp--synmemo-clip` | Lisp | 343,676 | 453,302 | 302 | — | 0 |
| `nlre--syntax-pending` | Lisp | 342,679 | 1,608,798 | 164 | — | 0 |
| `nelisp--restore-excursion` | Lisp | 342,442 | 1,070,096 | 94 | — | 0 |
| `nelisp--run-hook-call` | Lisp | 341,111 | 80,729,906 | 98 | — | 0 |
| `nelisp-buffer-blen` | Lisp | 341,020 | 341,020 | 1,003 | — | 0 |
| `nlre--set-match` | Lisp | 335,644 | 2,344,004 | 128 | — | 0 |
| `null` | primitive | 330,013 | 330,013 | 1,032 | — | 0 |
| `nelisp--fx-ll--declared` | Lisp | 329,770 | 2,175,577 | 65 | — | 0 |
| `nlre--set-node-match` | Lisp | 326,711 | 2,670,715 | 256 | — | 0 |
| `symbol-name` | primitive | 323,511 | 323,511 | 1,246 | — | 0 |
| `copy-sequence` | primitive | 322,728 | 1,239,724 | 302 | — | 0 |
| `nelisp--char-arg-to-string` | Lisp | 322,495 | 895,456 | 300 | — | 0 |
| `nelisp--fx-setq-targets` | Lisp | 322,083 | 468,785 | 1 | — | 0 |
| `nelisp-buffer--settle` | Lisp | 321,300 | 569,311 | 300 | — | 0 |
| `nelisp--fx-loopy-p` | Lisp | 316,989 | 529,769 | 1 | — | 0 |
| `nlre--syntax-p` | Lisp | 313,975 | 584,909 | 180 | — | 0 |
| `length` | primitive | 313,363 | 313,363 | 997 | — | 0 |
| `nelisp--format-check-arg` | Lisp | 312,656 | 341,552 | 288 | — | 0 |
| `nelisp--fx-ll--same` | Lisp | 309,047 | 433,738 | 25 | — | 0 |
| `nlre--nat-anchored-program` | Lisp | 307,728 | 12,626,842 | 375 | — | 0 |
| `fixnump` | Lisp | 306,228 | 481,388 | 302 | — | 0 |
| `recordp` | primitive | 301,378 | 301,378 | 1,002 | — | 0 |
| `emacs-buffer--copy-sequence` | Lisp | 301,030 | 621,398 | 96 | — | 301,030 |
| `+` | primitive | 300,160 | 300,160 | 217 | 124 | 0 |
| `nelisp--gb-insert` | runtime primitive | 298,552 | 298,552 | 301 | — | 0 |
| `emacs-buffer-builtins--property-read-position` | Lisp | 289,858 | 760,738 | 288 | — | 0 |
| `string-search` | primitive | 287,892 | 630,772 | 207 | — | 0 |
| `nreverse` | primitive | 287,406 | 287,406 | 453 | — | 0 |
| `buffer-modified-p` | primitive | 285,126 | 7,397,883 | 302 | 306 | 0 |
| `nelisp--fx-ll--walk-list` | Lisp | 275,863 | 5,101,448 | 25 | — | 0 |
| `nelisp--string-search-chars` | runtime primitive | 274,156 | 274,156 | 207 | — | 0 |
| `emacs-special-buffers--standalone-batch-p` | Lisp | 265,778 | 487,846 | 98 | — | 0 |
| `nelisp--hash-capacity` | Lisp | 263,977 | 349,762 | 301 | — | 0 |
| `emacs-buffer-builtins--apply-property-change` | Lisp | 263,031 | 1,610,146 | 302 | — | 0 |
| `emacs-char-table--native-p` | Lisp | 259,806 | 509,804 | 130 | — | 0 |
| `<=` | primitive | 259,139 | 259,139 | 447 | — | 0 |
| `nelisp-get-buffer` | Lisp | 258,134 | 393,766 | 196 | — | 0 |
| `nlre--nat-forward-text` | Lisp | 257,175 | 1,784,246 | 302 | — | 0 |
| `emacs-buffer-builtins--verify-read-only-text` | Lisp | 257,100 | 257,100 | 300 | — | 0 |
| `float` | primitive | 254,400 | 254,400 | 120 | — | 0 |
| `insert-char` | primitive | 253,927 | 66,238,265 | 300 | — | 0 |
| `consp` | primitive | 252,859 | 252,859 | 817 | — | 0 |
| `files--buffer-initial-tick-value` | Lisp | 250,360 | 250,360 | 302 | — | 0 |
| `assq` | primitive | 249,435 | 249,435 | 338 | 1,431 | 0 |
| `numberp` | primitive | 248,040 | 248,040 | 840 | — | 0 |
| `nelisp--gb-move` | runtime primitive | 248,011 | 248,011 | 300 | — | 0 |
| `abs` | primitive | 240,739 | 347,251 | 336 | 239 | 0 |
| `text-properties-at` | primitive | 239,198 | 7,495,972 | 288 | — | 0 |
| `nelisp--native-recordp` | runtime primitive | 237,674 | 237,674 | 787 | — | 0 |
| `char-after` | primitive | 237,600 | 237,600 | 200 | — | 0 |
| `forward-line` | primitive | 232,328 | 4,957,751 | 94 | 720 | 0 |
| `nlre--looking-at-1` | Lisp | 229,388 | 25,045,055 | 205 | — | 0 |
| `remove-text-properties` | primitive | 229,129 | 4,008,292 | 302 | 301 | 0 |
| `functionp` | primitive | 221,516 | 221,516 | 402 | 67 | 0 |
| `nelisp--fx-ll--walk` | Lisp | 218,635 | 5,914,427 | 65 | — | 0 |
| `emacs-buffer--native-copy-sequence` | Lisp | 218,608 | 320,368 | 96 | — | 0 |
| `nelisp--syntax-ready-before` | Lisp | 215,069 | 1,318,370 | 159 | — | 0 |
| `emacs-buffer-builtins--property-target` | Lisp | 215,057 | 1,250,129 | 288 | — | 0 |
| `lisp--local-defform-body-p` | Lisp | 212,000 | 212,000 | 200 | 200 | 212,000 |
| `equal` | primitive | 206,172 | 206,172 | 499 | — | 0 |
| `logb` | primitive | 205,504 | 205,504 | 120 | — | 0 |
| `emacs-buffer-builtins--mirror-string-mutation` | Lisp | 204,770 | 287,042 | 96 | — | 0 |
| `nl-unix-time-usec` | runtime primitive | 198,960 | 198,960 | 120 | — | 0 |
| `run-hook-with-args` | primitive | 196,802 | 81,253,150 | 98 | 12 | 0 |
| `nelisp--primitive-car` | runtime primitive | 196,416 | 196,416 | 1,056 | — | 0 |
| `nlre--nat-cls-mask` | Lisp | 193,869 | 193,869 | 9 | — | 193,869 |
| `emacs-syntax-table--parse-comment-style` | Lisp | 193,500 | 846,900 | 100 | — | 0 |
| `intern-soft` | primitive | 192,200 | 192,200 | 200 | 203 | 0 |
| `files--native-point-fn` | runtime primitive | 187,200 | 187,200 | 300 | — | 0 |
| `nelisp--primitive-cdr` | runtime primitive | 183,360 | 183,360 | 960 | — | 0 |
| `emacs-buffer-builtins--run-edit` | Lisp | 182,172 | 17,289,349 | 301 | — | 0 |
| `nelisp--native-truncate` | runtime primitive | 180,936 | 180,936 | 336 | — | 0 |
| `nelisp--point-marker` | Lisp | 171,622 | 1,272,644 | 94 | — | 0 |
| `nelisp--hash-meta` | runtime primitive | 171,285 | 171,285 | 601 | — | 0 |
| `ceiling` | primitive | 169,870 | 263,446 | 120 | 121 | 0 |
| `emacs-buffer--native-insert` | runtime primitive | 169,571 | 241,502 | 98 | — | 0 |
| `nelisp--record-set` | Lisp | 167,673 | 167,673 | 301 | — | 0 |
| `hash-table-size` | primitive | 166,056 | 515,818 | 301 | — | 0 |
| `nlre--nat-looking-at` | Lisp | 161,932 | 12,415,822 | 205 | — | 0 |
| `plist-get` | primitive | 156,178 | 156,178 | 458 | — | 0 |
| `nelisp--format-princ` | Lisp | 154,256 | 154,256 | 192 | — | 0 |
| `nelisp--run-hook-value` | Lisp | 151,610 | 81,019,892 | 98 | — | 0 |
| `nlre--nat-maps-fill-1` | Lisp | 149,393 | 1,327,974 | 1 | — | 0 |
| `nlre--posix-match-p` | Lisp | 145,052 | 1,723,995 | 128 | — | 0 |
| `macroexp--expand-all` | Lisp | 138,774 | 1,880,986 | 35 | — | 138,774 |
| `assoc` | primitive | 137,697 | 137,697 | 394 | 76 | 0 |
| `cdr` | primitive | 134,846 | 134,846 | 706 | — | 0 |
| `emacs-char-table-ref-slow` | Lisp | 134,353 | 1,283,643 | 128 | — | 0 |
| `nelisp--record-type` | Lisp | 133,280 | 133,280 | 392 | — | 0 |
| `car-safe` | primitive | 128,112 | 136,555 | 90 | — | 128,112 |
| `emacs-buffer-builtins--note-hook-key` | Lisp | 127,746 | 127,746 | 302 | — | 0 |
| `vconcat` | primitive | 121,090 | 375,495 | 3 | — | 0 |
| `emacs-syntax-table--parse-comment-action` | Lisp | 120,700 | 120,700 | 200 | — | 0 |
| `nlre--fold-char` | Lisp | 120,495 | 176,126 | 128 | — | 0 |
| `floatp` | primitive | 120,210 | 120,210 | 458 | 5 | 0 |
| `nelisp--fx-macros-used` | Lisp | 117,089 | 215,280 | 1 | — | 117,089 |
| `closurep` | primitive | 116,580 | 155,092 | 116 | — | 0 |
| `set-text-properties` | primitive | 116,160 | 1,910,077 | 192 | — | 0 |
| `characterp` | primitive | 114,300 | 114,300 | 300 | — | 0 |
| `nelisp--fx-compile-1` | Lisp | 111,755 | 5,367,103 | 1 | — | 0 |
| `nelisp--message-quoting-style` | Lisp | 110,173 | 201,313 | 98 | — | 0 |
| `nlre--nat-words-string` | Lisp | 108,881 | 218,779 | 16 | — | 0 |
| `nelisp--check-number` | Lisp | 106,512 | 106,512 | 336 | — | 0 |
| `emacs-char-table--standalone-p` | Lisp | 106,348 | 149,508 | 130 | — | 0 |
| `nlre--nat-set-map` | Lisp | 105,034 | 2,775,749 | 4 | — | 0 |
| `nlre--nat-layout-ok` | Lisp | 104,468 | 104,468 | 164 | — | 0 |
| `emacs-char-table-ref` | Lisp | 102,831 | 1,386,474 | 128 | — | 0 |
| `emacs-buffer-builtins--save-restriction-state` | Lisp | 99,850 | 200,996 | 98 | — | 0 |
| `emacs-buffer-builtins--restore-restriction-state` | Lisp | 97,929 | 154,867 | 98 | — | 0 |
| `nlre--nat-first-atom` | Lisp | 95,564 | 186,816 | 2 | — | 0 |
| `emacs-buffer-builtins--checked-position` | Lisp | 94,464 | 94,464 | 288 | — | 0 |
| `emacs-buffer-builtins--position` | Lisp | 94,464 | 94,464 | 288 | — | 0 |
| `nelisp--native-equal` | runtime primitive | 93,120 | 93,120 | 96 | — | 0 |
| `bolp` | primitive | 91,834 | 91,834 | 94 | 1,102 | 0 |
| `nelisp-nc--orig-register-fn` | Lisp | 91,622 | 5,879,499 | 1 | — | 0 |
| `:documentation` | Lisp | 88,824 | 88,824 | 196 | — | 0 |
| `time-less-p` | primitive | 86,617 | 6,933,063 | 120 | 120 | 86,617 |
| `macroexp-macroexpand` | Lisp | 85,902 | 197,290 | 35 | — | 85,902 |
| `nelisp--hook-list-p` | Lisp | 83,888 | 138,376 | 98 | — | 0 |
| `nlre--nat-emit` | Lisp | 83,365 | 83,365 | 21 | — | 83,365 |
| `nelisp-buffer-pend` | Lisp | 81,600 | 81,600 | 240 | — | 0 |
| `nelisp--check-seq-list` | Lisp | 80,869 | 99,313 | 58 | — | 0 |
| `macroexpand-1` | Lisp | 75,950 | 111,388 | 35 | — | 75,950 |
| `nlre--parse-tree` | Lisp | 74,421 | 1,227,115 | 7 | — | 74,421 |
| `logand` | primitive | 72,975 | 72,975 | 139 | — | 0 |
| `widen` | primitive | 70,658 | 70,658 | 98 | 1 | 0 |
| `nelisp--tp-validate-plist` | Lisp | 68,736 | 68,736 | 192 | — | 0 |
| `macroexp--all-forms` | Lisp | 68,129 | 1,538,391 | 21 | — | 68,129 |
| `nelisp--save-restriction` | Lisp | 67,826 | 101,146 | 98 | — | 0 |
| `nlre--set-in-ranges` | Lisp | 65,487 | 65,487 | 180 | — | 0 |
| `nconc` | primitive | 61,676 | 80,261 | 32 | 583 | 0 |
| `progress-reporter-context` | Lisp | 60,172 | 60,172 | 98 | — | 60,172 |
| `progress-reporter-text` | Lisp | 60,172 | 60,172 | 98 | — | 60,172 |
| `text-quoting-style` | primitive | 58,604 | 58,604 | 98 | — | 0 |
| `and` | special | 57,989 | 1,269,370 | 42 | — | 0 |
| `nelisp--native-ceiling` | runtime primitive | 57,456 | 57,456 | 120 | — | 0 |
| `nelisp--restore-restriction` | Lisp | 56,938 | 56,938 | 98 | — | 0 |
| `macrop` | Lisp | 55,780 | 136,847 | 29 | — | 55,780 |
| `nlre--translate-char` | Lisp | 55,631 | 55,631 | 128 | — | 0 |
| `nlre--nat-node` | Lisp | 54,311 | 6,559,896 | 19 | — | 54,311 |
| `nelisp--message-quote-template` | Lisp | 53,116 | 53,116 | 98 | — | 0 |
| `nlre--nat-posix-set` | Lisp | 51,998 | 2,959,458 | 2 | — | 0 |
| `nelisp--function-epoch` | runtime primitive | 51,543 | 51,543 | 207 | — | 0 |
| `natnump` | primitive | 47,513 | 47,513 | 98 | — | 0 |
| `nelisp--fxc-emit-call` | Lisp | 47,411 | 196,527 | 8 | — | 0 |
| `nlre--la-note` | Lisp | 46,139 | 75,237 | 6 | — | 46,139 |
| `nelisp--fxc-body` | Lisp | 45,257 | 6,076,116 | 6 | — | 0 |
| `when` | Lisp | 44,607 | 10,138,909 | 41 | — | 0 |
| `nelisp--check-string` | Lisp | 44,580 | 44,580 | 96 | — | 0 |
| `nelisp-buffer-local--new-cell` | Lisp | 43,352 | 120,206 | 7 | — | 0 |
| `nlre--character-byte` | Lisp | 42,752 | 42,752 | 128 | — | 0 |
| `intern` | primitive | 42,001 | 42,001 | 7 | — | 0 |
| `put` | primitive | 41,886 | 41,886 | 14 | 1,449 | 0 |
| `nlre--parse-atom` | Lisp | 40,957 | 1,010,108 | 12 | — | 0 |
| `nlre--nat-entry-ready` | Lisp | 39,157 | 61,835 | 41 | — | 0 |
| `emacs-stub--indirect-function` | Lisp | 38,126 | 40,082 | 29 | — | 0 |
| `atom` | primitive | 35,170 | 35,170 | 130 | — | 0 |
| `nlre--parse-seq` | Lisp | 34,457 | 1,044,565 | 8 | — | 0 |
| `nelisp--fxc-jump` | Lisp | 34,197 | 167,737 | 10 | — | 0 |
| `nelisp-buffer-local-make` | Lisp | 34,182 | 233,083 | 3 | — | 34,182 |
| `nelisp--fxc-late-ir` | Lisp | 33,400 | 155,090 | 7 | — | 0 |
| `nelisp--fx-ll--node` | Lisp | 32,958 | 111,493 | 3 | — | 0 |
| `indirect-function` | primitive | 32,111 | 81,067 | 29 | — | 0 |
| `nlre--parse` | Lisp | 30,716 | 1,103,344 | 7 | — | 30,716 |
| `add-hook` | Lisp | 30,421 | 312,702 | 2 | — | 0 |
| `emacs-cc-search-1--note-line-motion` | Lisp | 30,123 | 187,068 | 2 | — | 0 |
| `nlre--sm-plain-p` | Lisp | 29,734 | 29,734 | 7 | — | 29,734 |
| `nelisp--fx-ll--lambda-of` | Lisp | 28,229 | 65,385 | 4 | — | 0 |
| `nlre--parse-alt` | Lisp | 28,063 | 1,072,628 | 7 | — | 28,063 |
| `symbolp` | primitive | 27,467 | 27,467 | 84 | — | 0 |
| `>` | primitive | 26,009 | 26,009 | 31 | — | 0 |
| `eval` | primitive | 25,606 | 34,853 | 7 | — | 0 |
| `nelisp--fx-arglist-shape` | Lisp | 25,063 | 32,118 | 1 | — | 25,063 |
| `nelisp--fxc-place` | Lisp | 23,406 | 23,406 | 9 | — | 0 |
| `or` | special | 23,132 | 25,139 | 35 | — | 0 |
| `nlre--nat-cls-ensure` | Lisp | 22,678 | 22,678 | 41 | — | 0 |
| `nelisp--fx-special-p` | Lisp | 22,210 | 50,279 | 6 | — | 22,210 |
| `nlre--parse-set` | Lisp | 22,071 | 969,151 | 2 | — | 0 |
| `nelisp--syntax-propertize-step` | Lisp | 21,392 | 546,983 | 1 | — | 0 |
| `nlre--nat-literal-probe` | Lisp | 21,213 | 33,576 | 7 | — | 21,213 |
| `make-string` | primitive | 20,568 | 20,568 | 25 | — | 0 |
| `special-variable-p` | primitive | 20,339 | 45,796 | 10 | — | 0 |
| `unless` | Lisp | 19,950 | 71,529 | 34 | — | 0 |
| `nelisp--fxc-pair-local` | Lisp | 19,641 | 26,641 | 8 | — | 0 |
| `syntax-ppss` | Lisp | 19,625 | 2,595,166 | 1 | 1 | 19,625 |
| `nelisp--gb-substring` | runtime primitive | 18,692 | 18,692 | 1 | — | 0 |
| `nelisp-buffer-local--note` | Lisp | 18,621 | 25,782 | 7 | — | 0 |
| `nelisp--nconc-tail` | runtime primitive | 18,585 | 18,585 | 46 | — | 0 |
| `sequencep` | primitive | 18,444 | 18,444 | 58 | — | 0 |
| `autoload-do-load` | primitive | 16,441 | 35,438 | 18 | — | 0 |
| `function` | special | 15,562 | 15,562 | 31 | — | 0 |
| `cl-some` | Lisp | 15,395 | 48,771 | 2 | — | 0 |
| `syntax-ppss--data` | Lisp | 15,081 | 91,945 | 1 | 1 | 15,081 |
| `nelisp--fxc-label` | Lisp | 15,022 | 15,022 | 9 | — | 0 |
| `proper-list-p` | primitive | 14,684 | 14,684 | 7 | — | 14,684 |
| `setq` | special | 14,556 | 14,556 | 2 | — | 0 |
| `nlre--nat-nodes` | Lisp | 14,256 | 3,270,862 | 8 | — | 14,256 |
| `symbol-function` | primitive | 13,898 | 13,898 | 2 | — | 0 |
| `nelisp--chartab-native-object-p` | Lisp | 13,629 | 18,660 | 3 | — | 0 |
| `nelisp--fxc-irk` | Lisp | 13,245 | 13,245 | 11 | — | 0 |
| `minibufferp` | primitive | 13,055 | 114,663 | 1 | 1 | 13,055 |
| `macroexpand-all` | Lisp | 11,553 | 422,277 | 1 | — | 0 |
| `nlre--read-translate-table` | Lisp | 11,054 | 62,216 | 1 | — | 0 |
| `nlre--setup-syntax-table` | Lisp | 11,028 | 32,363 | 2 | — | 0 |
| `nlre--nat-sm` | Lisp | 10,562 | 1,723,249 | 2 | — | 0 |
| `nlre--nat-bol-ascii-start-p` | Lisp | 10,346 | 10,346 | 7 | — | 10,346 |
| `nelisp--fx-make-record` | Lisp | 10,163 | 14,374 | 1 | — | 0 |
| `nelisp--fx-register` | Lisp | 9,719 | 5,991,040 | 1 | — | 0 |
| `if` | special | 9,501 | 6,730,127 | 4 | — | 0 |
| `defvar` | special | 9,247 | 9,247 | 7 | — | 0 |
| `ignore` | Lisp | 8,874 | 8,874 | 29 | — | 0 |
| `condition-case` | special | 8,824 | 6,912,824 | 8 | — | 0 |
| `nlre--nat-first-seq` | Lisp | 8,802 | 4,780,251 | 8 | — | 8,802 |
| `nlre--nat-maps-fill` | Lisp | 8,740 | 1,343,773 | 1 | — | 0 |
| `nth` | primitive | 8,471 | 8,471 | 23 | — | 0 |
| `nlre--nat-high-class` | Lisp | 8,228 | 11,890 | 2 | — | 8,228 |
| `append` | primitive | 8,160 | 8,160 | 7 | 65 | 0 |
| `nelisp--fx-inline-local-lambdas` | Lisp | 8,121 | 1,664,668 | 1 | — | 0 |
| `nelisp--looking-at-reference` | Lisp | 8,119 | 11,109,023 | 6 | — | 0 |
| `nelisp--fxc-late-bind-p` | Lisp | 7,905 | 7,905 | 3 | — | 0 |
| `nelisp--fx-register-1` | Lisp | 7,731 | 5,981,321 | 1 | — | 0 |
| `local-variable-p` | primitive | 7,645 | 36,816 | 2 | — | 7,645 |
| `make-progress-reporter` | Lisp | 7,383 | 2,249,852 | 1 | — | 7,383 |
| `nlre--nat-unicode-set` | Lisp | 7,342 | 2,968,076 | 2 | — | 7,342 |
| `string-match` | primitive | 7,297 | 1,732,944 | 2 | 142 | 0 |
| `nelisp-buffer-local--redirect` | Lisp | 6,948 | 37,456 | 4 | — | 6,948 |
| `nelisp--bytecode-set-marker` | Lisp | 6,947 | 13,593 | 1 | — | 0 |
| `nlre--nat-context-fill` | Lisp | 6,895 | 13,970 | 1 | — | 6,895 |
| `nlre--nat-reuse-syntax-program` | Lisp | 6,708 | 16,517 | 6 | — | 0 |
| `nlre--ascii-set-plan` | Lisp | 6,696 | 931,789 | 2 | — | 0 |
| `nelisp--fx-active-p` | Lisp | 6,649 | 8,677 | 2 | — | 0 |
| `macroexp--all-clauses` | Lisp | 6,531 | 121,316 | 3 | — | 6,531 |
| `nelisp--closure-cons` | runtime primitive | 6,395 | 20,293 | 5 | — | 0 |
| `nelisp--fx-compile` | Lisp | 6,187 | 5,375,766 | 1 | — | 0 |
| `emacs-char-table-extra-slot` | Lisp | 6,051 | 18,774 | 1 | — | 0 |
| `/=` | primitive | 5,905 | 5,905 | 13 | — | 0 |
| `special-form-p` | runtime primitive | 5,573 | 5,573 | 9 | — | 0 |
| `cdr-safe` | primitive | 5,568 | 5,568 | 4 | — | 5,568 |
| `nelisp-buffer-local-default` | Lisp | 5,374 | 22,118 | 2 | — | 5,374 |
| `sort` | primitive | 5,181 | 10,083 | 1 | 5 | 0 |
| `nelisp--fx-trace-file` | Lisp | 5,168 | 5,872 | 1 | — | 0 |
| `nelisp-buffer-string` | Lisp | 5,110 | 25,690 | 1 | — | 0 |
| `copy-marker` | primitive | 5,080 | 10,693 | 1 | 1 | 0 |
| `nlre--refresh-translate-memo` | Lisp | 4,766 | 74,004 | 1 | — | 4,766 |
| `nlre--nat-set-bytes` | Lisp | 4,646 | 99,162 | 2 | — | 0 |
| `nlre--seq-nodes` | Lisp | 4,609 | 4,609 | 7 | — | 0 |
| `nlre--install-syntax-cache-hook` | Lisp | 4,375 | 15,686 | 1 | — | 0 |
| `nlre--canon-builtin-equal-p` | Lisp | 4,336 | 21,335 | 1 | — | 4,336 |
| `nelisp--fx-register-fn` | Lisp | 4,237 | 5,968,587 | 1 | — | 0 |
| `nelisp--fx-env-ok-p` | Lisp | 4,137 | 4,137 | 1 | — | 4,137 |
| `nlre--ct-epoch-sync` | Lisp | 4,114 | 11,311 | 1 | — | 0 |
| `nelisp--fx-retry-errored` | Lisp | 4,106 | 4,106 | 1 | — | 0 |
| `nlre--native-case-table-p` | Lisp | 4,069 | 16,509 | 2 | — | 4,069 |
| `indent-region` | Lisp | 4,052 | 726,227,574 | 1 | 1 | 4,052 |
| `lisp-indent-initial-state` | Lisp | 4,019 | 2,609,301 | 1 | 1 | 4,019 |
| `nelisp--syntax-table-object-p` | Lisp | 3,992 | 10,703 | 1 | — | 0 |
| `nelisp--profiler-control` | runtime primitive | 3,977 | 3,977 | 1 | — | 0 |
| `local-variable-if-set-p` | primitive | 3,970 | 60,572 | 2 | 17 | 0 |
| `current-case-table` | primitive | 3,933 | 8,692 | 1 | — | 0 |
| `nlre--translate-owner-p` | Lisp | 3,902 | 7,022 | 1 | — | 3,902 |
| `standard-category-table` | primitive | 3,530 | 4,297 | 1 | — | 0 |
| `nelisp--check-symbol` | Lisp | 3,490 | 3,490 | 10 | — | 0 |
| `default-boundp` | primitive | 3,354 | 25,472 | 2 | 20 | 3,354 |
| `nlre--expand-search-spaces` | Lisp | 3,255 | 3,255 | 7 | — | 3,255 |
| `standard-case-table` | primitive | 3,090 | 5,010 | 3 | — | 0 |
| `nlre--nat-unicode-set-p` | Lisp | 2,942 | 5,535 | 2 | — | 0 |
| `nlre--set-kind-ranges` | Lisp | 2,912 | 2,912 | 2 | — | 2,912 |
| `nlre--nat-maps-evict` | Lisp | 2,799 | 4,431 | 1 | — | 2,799 |
| `nlre--posix-ranges` | Lisp | 2,366 | 2,366 | 2 | — | 2,366 |
| `nlre--ct-epoch` | Lisp | 2,237 | 6,068 | 1 | — | 0 |
| `progn` | special | 2,080 | 51,698 | 2 | — | 0 |
| `nlre--search-translate-table` | Lisp | 2,017 | 78,160 | 1 | — | 0 |
| `emacs-char-table--check-table` | Lisp | 1,941 | 6,628 | 1 | — | 0 |
| `nelisp-casetab--ensure-standard-initialized` | Lisp | 1,920 | 1,920 | 3 | — | 0 |
| `nlre--current-translate-table` | Lisp | 1,890 | 76,143 | 1 | — | 0 |
| `emacs-char-table-ascii-values` | Lisp | 1,774 | 1,774 | 3 | — | 0 |
| `float-time` | primitive | 1,649 | 1,649 | 1 | 1 | 0 |
| `nlre--sm-quick` | Lisp | 1,630 | 2,398 | 1 | — | 0 |
| `lisp-ppss` | Lisp | 1,620 | 2,596,786 | 1 | 1 | 1,620 |
| `nlre--nat-wide-range` | Lisp | 1,504 | 1,504 | 2 | — | 1,504 |
| `char-table-p` | primitive | 1,455 | 1,455 | 3 | — | 0 |
| `nthcdr` | primitive | 1,440 | 9,883 | 2 | 118 | 0 |
| `buffer-name` | primitive | 1,339 | 4,147 | 1 | — | 0 |
| `nelisp--hook-alist-set` | Lisp | 1,322 | 1,322 | 1 | — | 0 |
| `string-as-unibyte` | primitive | 1,322 | 1,322 | 2 | — | 0 |
| `nlre--nat-ascii-ranges-p` | Lisp | 1,276 | 1,276 | 2 | — | 0 |
| `nlre--nat-wide-set-p` | Lisp | 1,250 | 1,250 | 2 | — | 1,250 |
| `nelisp-buffer-tcache` | Lisp | 1,208 | 1,208 | 1 | — | 0 |
| `get` | primitive | 1,179 | 1,179 | 3 | 18,894 | 0 |
| `syntax-ppss--update-stats` | Lisp | 1,142 | 1,142 | 1 | 1 | 1,142 |
| `nelisp-copy-marker` | Lisp | 1,091 | 4,019 | 1 | — | 0 |
| `vectorp` | primitive | 1,077 | 1,077 | 4 | — | 0 |
| `unwind-protect` | special | 987 | 726,240,556 | 1 | — | 0 |
| `progress-reporter-done` | Lisp | 903 | 515,688 | 1 | — | 903 |
| `nelisp--fx-hopeless-p` | Lisp | 778 | 778 | 1 | — | 0 |
| `nelisp--category-standard` | Lisp | 767 | 767 | 1 | — | 0 |
| `emacs-char-table-p` | Lisp | 760 | 4,687 | 1 | — | 0 |
| `nelisp-ec-current-buffer` | Lisp | 653 | 653 | 1 | — | 0 |
| `remq` | Lisp | 586 | 586 | 1 | — | 0 |
| `char-table-extra-slot` | primitive | 574 | 574 | 1 | — | 0 |
| `listp` | primitive | 544 | 544 | 2 | — | 0 |
| `char-table-subtype` | primitive | 491 | 491 | 1 | — | 0 |
| `quote` | special | 344 | 344 | 2 | — | 0 |
| `nelisp--closure-p` | runtime primitive | 341 | 341 | 1 | — | 0 |

</details>

## Org

Recorded 1,021,806 activations and 1,555,808,344 self Ir. The profiler counted 4,074 unnamed activations, recovered 113 frames, and dropped 0 edges. The accounting windows used 961,024,929 Ir.

| Tier | Self Ir | Share of recorded self Ir |
| --- | ---: | ---: |
| tree | 156,459,601 | 10.06% |
| fx | 687,185,322 | 44.17% |
| bytecode | 203,032,244 | 13.05% |
| native | 192,019,556 | 12.34% |
| subr | 317,111,621 | 20.38% |

GNU-named primitives accounted for 775,696 recorded activations (75.91%) and 400,023,867 self Ir (25.71%).

### Ten primitives by inclusive Ir

| Primitive | Self Ir | Inclusive Ir | NeLisp calls | GNU Lisp entries | GNU C entries | Call share | Coverage |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| `funcall` | 24,042 | 1,568,737,975 | 6 | — | 4 | 0.00% | Call paths |
| `make-overlay` | 4,648,684 | 60,291,759 | 300 | 303 | 303 | 0.03% | Unclaimed overlay allocation |
| `not` | 11,793,915 | 51,602,115 | 22,383 | — | — | 2.19% | Call and bytecode paths |
| `consp` | 42,003,275 | 42,003,275 | 135,524 | — | — | 13.26% | Type predicates |
| `cdr` | 22,911,184 | 40,332,268 | 115,864 | — | 4,539 | 11.34% | Call and bytecode paths |
| `mapcar` | 7,518,855 | 39,197,757 | 1,653 | 2,586 | 2,586 | 0.16% | Unclaimed list traversal |
| `overlay-put` | 7,862,851 | 35,433,980 | 1,500 | 1,503 | 1,503 | 0.15% | Unclaimed overlay writes |
| `eq` | 32,607,683 | 33,717,234 | 74,429 | — | — | 7.28% | Call and bytecode paths |
| `vconcat` | 10,148,822 | 33,267,089 | 65 | — | — | 0.01% | Unclaimed sequence conversion |
| `memq` | 27,260,872 | 27,356,979 | 53,764 | 49,633 | 50,333 | 5.26% | Call and bytecode paths |

<details>
<summary>All recorded functions and primitives</summary>

| Function | Kind | Self Ir | Inclusive Ir | NeLisp calls | GNU calls | Bytecode self Ir |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `nelisp--fxc-comp` | Lisp | 105,132,774 | 5,123,844,221 | 4,344 | — | 0 |
| `nelisp--fxc-emit` | Lisp | 63,532,161 | 85,667,900 | 6,422 | — | 0 |
| `nelisp--fx-boxed-names` | Lisp | 53,508,862 | 81,327,628 | 18 | — | 0 |
| `org-fold-core-get-regions` | Lisp | 50,008,800 | 482,042,197 | 602 | 602 | 0 |
| `macroexp--expand-all` | Lisp | 49,956,654 | 2,067,319,826 | 11,256 | — | 49,956,654 |
| `nelisp--fx-ll--declared` | Lisp | 49,871,246 | 915,129,885 | 9,654 | — | 0 |
| `nelisp--fx-setq-targets` | Lisp | 49,110,380 | 71,701,601 | 28 | — | 0 |
| `nelisp--fx-ll--same` | Lisp | 46,607,658 | 65,274,688 | 3,622 | — | 0 |
| `let` | special | 44,964,451 | 9,867,178,141 | 4,139 | — | 0 |
| `consp` | primitive | 42,003,275 | 42,003,275 | 135,524 | — | 0 |
| `nelisp--fx-ll--walk-list` | Lisp | 41,171,320 | 2,317,365,940 | 3,622 | — | 0 |
| `eq` | primitive | 32,607,683 | 33,717,234 | 74,429 | — | 0 |
| `nelisp--fx-ll--walk` | Lisp | 31,758,531 | 2,430,149,595 | 9,654 | — | 0 |
| `macroexp-macroexpand` | Lisp | 28,913,684 | 79,244,795 | 11,255 | — | 28,913,684 |
| `memq` | primitive | 27,260,872 | 27,356,979 | 53,764 | 49,633 | 0 |
| `car` | primitive | 26,666,889 | 26,741,954 | 139,733 | — | 0 |
| `macroexpand-1` | Lisp | 25,881,676 | 50,337,347 | 11,329 | — | 25,881,676 |
| `org-fold-core-get-folding-spec-property` | Lisp | 23,317,441 | 53,804,457 | 1,202 | — | 0 |
| `nelisp--fx-loopy-p` | Lisp | 23,274,898 | 38,919,559 | 72 | — | 0 |
| `cdr` | primitive | 22,911,184 | 40,332,268 | 115,864 | — | 0 |
| `macroexp--all-forms` | Lisp | 22,880,231 | 1,843,849,231 | 6,483 | — | 22,880,231 |
| `car-safe` | primitive | 21,886,798 | 22,098,167 | 15,469 | — | 21,886,798 |
| `org-fold-core--property-symbol-get-create` | Lisp | 20,401,647 | 33,006,589 | 1,805 | 1,805 | 0 |
| `alist-get` | runtime primitive | 18,966,978 | 18,967,150 | 5,716 | — | 0 |
| `org-fold-core-get-folding-spec` | Lisp | 16,098,416 | 70,387,898 | 602 | 602 | 0 |
| `[unattributed]` | unnamed | 15,453,152 | 2,614,718,444 | 4,074 | — | 2,784,070 |
| `remove-overlays` | Lisp | 13,768,328 | 43,935,925 | 602 | — | 0 |
| `let*` | special | 13,147,268 | 3,931,449,307 | 500 | — | 0 |
| `nelisp--fx-macros-used` | Lisp | 12,979,079 | 24,558,346 | 28 | — | 12,979,079 |
| `org-fold-core-get-folding-spec-from-alias` | Lisp | 12,222,789 | 31,224,308 | 5,715 | 5,715 | 0 |
| `not` | primitive | 11,793,915 | 51,602,115 | 22,383 | — | 0 |
| `closurep` | primitive | 10,755,728 | 14,077,056 | 10,004 | — | 0 |
| `nelisp--restore-excursion` | Lisp | 10,580,972 | 33,172,989 | 3,329 | — | 0 |
| `vconcat` | primitive | 10,148,822 | 33,267,089 | 65 | — | 0 |
| `nconc` | primitive | 9,443,968 | 12,176,554 | 4,656 | 2,954 | 0 |
| `lambda` | Lisp | 9,169,489 | 9,169,489 | 1,210 | — | 0 |
| `when` | Lisp | 9,105,455 | 2,336,262,796 | 5,202 | — | 0 |
| `nreverse` | primitive | 8,918,231 | 8,918,231 | 6,063 | — | 0 |
| `org-fold-core-next-folding-state-change` | Lisp | 8,229,856 | 89,855,721 | 602 | 602 | 0 |
| `-` | primitive | 7,929,846 | 7,929,846 | 6,738 | — | 0 |
| `overlay-put` | primitive | 7,862,851 | 35,433,980 | 1,500 | 1,503 | 0 |
| `nelisp--fx-mentions-p` | Lisp | 7,763,355 | 11,323,581 | 28 | — | 0 |
| `mapcar` | primitive | 7,518,855 | 39,197,757 | 1,653 | 2,586 | 0 |
| `macrop` | Lisp | 7,486,492 | 18,270,931 | 3,745 | — | 7,486,492 |
| `assq` | primitive | 7,474,851 | 7,801,837 | 6,511 | 24,117 | 0 |
| `nelisp--check-seq-list` | Lisp | 7,450,575 | 9,041,211 | 5,002 | — | 0 |
| `nelisp--fx-compile-1` | Lisp | 7,375,546 | 890,374,446 | 28 | — | 0 |
| `gethash` | primitive | 7,360,411 | 9,810,423 | 4,430 | 3,667 | 0 |
| `if` | special | 7,152,544 | 2,784,193,038 | 3,955 | — | 0 |
| `nelisp-marker-delete` | Lisp | 7,067,039 | 17,051,982 | 3,331 | — | 0 |
| `point` | primitive | 6,949,944 | 6,949,944 | 10,282 | — | 0 |
| `font-lock-flush` | Lisp | 6,734,221 | 12,640,352 | 900 | 900 | 6,734,221 |
| `setq` | special | 6,715,175 | 801,463,545 | 3,389 | — | 0 |
| `nelisp-ov--char-property-lookup` | Lisp | 6,703,367 | 7,562,326 | 902 | — | 0 |
| `autoload-do-load` | primitive | 6,461,994 | 12,856,489 | 6,469 | — | 0 |
| `nelisp--point-marker` | Lisp | 6,362,584 | 18,294,769 | 3,329 | — | 0 |
| `nelisp--fxc-body` | Lisp | 6,070,930 | 3,003,217,029 | 880 | — | 0 |
| `nelisp--fxc-emit-call` | Lisp | 5,951,638 | 27,877,378 | 1,221 | — | 0 |
| `nelisp-nc--orig-register-fn` | Lisp | 5,843,216 | 927,949,873 | 28 | — | 0 |
| `aref` | primitive | 5,485,033 | 5,485,033 | 9,819 | 5 | 0 |
| `length` | primitive | 5,440,635 | 17,582,367 | 15,642 | 14,921 | 0 |
| `char-after` | primitive | 5,422,017 | 6,330,639 | 904 | 905 | 0 |
| `org-fold-core-get-region-at-point` | Lisp | 5,369,266 | 28,267,489 | 301 | 301 | 0 |
| `nelisp-ov--put` | Lisp | 5,341,776 | 7,007,797 | 1,500 | — | 0 |
| `emacs-stub--indirect-function` | Lisp | 5,300,007 | 5,580,693 | 3,745 | — | 0 |
| `atom` | primitive | 5,219,240 | 5,219,240 | 19,308 | — | 0 |
| `nelisp--fxc-late-ir` | Lisp | 5,012,681 | 22,999,286 | 1,032 | — | 0 |
| `nelisp--fxc-jump` | Lisp | 5,009,008 | 24,126,797 | 1,421 | — | 0 |
| `nelisp--tp-buffer-char-change` | Lisp | 4,845,036 | 5,282,933 | 602 | — | 0 |
| `org-fold-region` | Lisp | 4,697,598 | 831,471,839 | 301 | 301 | 0 |
| `org-element-type` | Lisp | 4,683,085 | 11,554,641 | 2,492 | 2,492 | 0 |
| `make-overlay` | primitive | 4,648,684 | 60,291,759 | 300 | 303 | 0 |
| `nelisp--fxc-pair-local` | Lisp | 4,553,744 | 6,192,165 | 1,247 | — | 0 |
| `puthash` | primitive | 4,541,146 | 5,175,522 | 3,817 | — | 0 |
| `nelisp--plist-member-eq` | runtime primitive | 4,517,520 | 4,517,520 | 4,510 | — | 0 |
| `memql` | primitive | 4,442,774 | 5,895,919 | 2,405 | — | 0 |
| `symbolp` | primitive | 4,438,259 | 4,462,199 | 11,201 | — | 0 |
| `org-fold-core--check-spec` | Lisp | 4,345,688 | 25,140,270 | 2,707 | 602 | 0 |
| `keywordp` | primitive | 4,327,476 | 5,293,559 | 2,765 | 3,644 | 0 |
| `fboundp` | primitive | 4,297,363 | 4,298,395 | 12,674 | 1,746 | 0 |
| `plist-member` | primitive | 4,212,466 | 8,729,986 | 4,510 | 3,020 | 0 |
| `1+` | primitive | 4,104,419 | 5,008,644 | 903 | — | 0 |
| `indirect-function` | primitive | 3,812,407 | 10,784,439 | 3,745 | — | 0 |
| `org-fold-core-folding-spec-p` | Lisp | 3,753,633 | 18,364,220 | 2,707 | — | 0 |
| `aset` | primitive | 3,501,351 | 3,840,065 | 4,414 | — | 0 |
| `remhash` | primitive | 3,479,999 | 3,479,999 | 3,365 | — | 0 |
| `record` | primitive | 3,333,259 | 3,333,259 | 3,631 | — | 0 |
| `save-excursion` | special | 3,313,063 | 3,005,671,732 | 313 | — | 0 |
| `nelisp-itree--insert-node` | Lisp | 3,293,312 | 7,671,130 | 300 | — | 0 |
| `nelisp--fxc-place` | Lisp | 3,289,522 | 3,289,522 | 1,216 | — | 0 |
| `nelisp-buffer--chain-marker` | Lisp | 3,284,896 | 6,899,774 | 3,331 | — | 0 |
| `nelisp-ov--make-overlay` | Lisp | 3,264,881 | 25,551,980 | 300 | — | 0 |
| `nelisp-buffer--unchain-marker` | Lisp | 3,221,607 | 6,315,055 | 3,331 | — | 0 |
| `save-restriction` | special | 3,096,690 | 1,686,590,740 | 303 | — | 0 |
| `or` | special | 3,015,205 | 1,352,979,167 | 3,990 | — | 0 |
| `nelisp--fx-ll--node` | Lisp | 2,901,722 | 8,655,278 | 314 | — | 0 |
| `null` | primitive | 2,891,706 | 2,891,706 | 7,987 | — | 0 |
| `nelisp--nconc-tail` | runtime primitive | 2,732,586 | 2,732,586 | 6,720 | — | 0 |
| `cadr` | Lisp | 2,719,626 | 2,719,626 | 906 | — | 2,719,626 |
| `org-cycle-overview` | Lisp | 2,439,512 | 872,542,296 | 1 | 1 | 0 |
| `org-with-wide-buffer` | Lisp | 2,420,832 | 1,357,375,177 | 302 | — | 0 |
| `with-silent-modifications` | Lisp | 2,412,816 | 762,835,387 | 301 | — | 0 |
| `emacs-buffer-builtins--save-labeled-restriction` | Lisp | 2,358,252 | 2,697,154 | 311 | — | 0 |
| `member` | primitive | 2,282,598 | 12,222,030 | 353 | 5,097 | 0 |
| `and` | special | 2,266,538 | 1,449,080,713 | 1,236 | — | 0 |
| `cons` | primitive | 2,241,195 | 6,756,330 | 1,863 | 24,562 | 0 |
| `nelisp--fxc-label` | Lisp | 2,205,178 | 2,205,178 | 1,244 | — | 0 |
| `nelisp-ov--make` | Lisp | 2,171,038 | 5,482,210 | 300 | — | 0 |
| `buffer-modified-tick` | primitive | 2,164,556 | 5,047,945 | 602 | — | 0 |
| `emacs-buffer-builtins--restore-restriction-state` | Lisp | 2,089,351 | 3,144,575 | 1,811 | — | 0 |
| `goto-char` | primitive | 2,060,268 | 2,387,564 | 2,726 | 2,183 | 0 |
| `emacs-buffer-builtins--save-restriction-state` | Lisp | 2,048,430 | 3,901,702 | 1,811 | — | 0 |
| `progn` | special | 2,003,809 | 5,781,534,427 | 1,915 | — | 0 |
| `nelisp--fx-ll--lambda-of` | Lisp | 1,970,072 | 4,522,200 | 280 | — | 0 |
| `nelisp--motion-eol` | Lisp | 1,938,073 | 4,333,159 | 299 | — | 0 |
| `nelisp-ov--add` | Lisp | 1,914,120 | 12,606,875 | 300 | — | 0 |
| `equal` | primitive | 1,912,345 | 8,245,324 | 1,496 | 2,054 | 0 |
| `backquote-process` | Lisp | 1,896,065 | 7,966,764 | 404 | — | 1,896,065 |
| `files--buffer-modified-value` | Lisp | 1,885,205 | 7,142,903 | 301 | — | 0 |
| `apply` | primitive | 1,867,471 | 24,265,124 | 903 | 1,276 | 0 |
| `next-single-char-property-change` | primitive | 1,839,119 | 7,122,052 | 602 | 602 | 0 |
| `mapc` | primitive | 1,835,351 | 7,106,749 | 602 | 1,339 | 0 |
| `macroexp--all-clauses` | Lisp | 1,768,035 | 189,577,298 | 784 | — | 1,768,035 |
| `proper-list-p` | primitive | 1,666,228 | 1,666,228 | 830 | 2 | 1,666,228 |
| `nlre--nat-compile` | Lisp | 1,631,891 | 9,485,528 | 12 | — | 0 |
| `sequencep` | primitive | 1,590,636 | 1,590,636 | 5,002 | — | 0 |
| `nelisp--fxc-irk` | Lisp | 1,583,140 | 1,583,140 | 1,211 | — | 0 |
| `ignore` | Lisp | 1,572,967 | 1,572,967 | 4,113 | — | 0 |
| `widen` | primitive | 1,568,036 | 1,568,036 | 1,810 | 1,817 | 0 |
| `nelisp--env-globals-op` | runtime primitive | 1,538,970 | 1,538,970 | 314 | — | 0 |
| `nlre--nat-bsearch` | Lisp | 1,509,791 | 5,693,361 | 305 | — | 0 |
| `nelisp-ov--build` | Lisp | 1,502,581 | 7,784,291 | 300 | — | 0 |
| `nelisp-itree-insert` | Lisp | 1,494,725 | 9,165,855 | 300 | — | 0 |
| `line-end-position` | primitive | 1,451,801 | 10,528,416 | 599 | 604 | 0 |
| `vector` | primitive | 1,448,385 | 1,448,385 | 1,631 | 266 | 0 |
| `pcase-compile-patterns` | Lisp | 1,444,431 | 10,759,530 | 30 | — | 1,444,431 |
| `catch` | special | 1,432,925 | 394,479,651 | 611 | — | 0 |
| `<=` | primitive | 1,339,102 | 1,339,102 | 2,451 | — | 0 |
| `nelisp-itree--update-limit` | Lisp | 1,336,975 | 1,994,283 | 572 | — | 0 |
| `nelisp-ov--lookup-plist` | Lisp | 1,293,339 | 1,293,706 | 906 | — | 0 |
| `while` | special | 1,262,430 | 116,998,984 | 1,205 | — | 0 |
| `nelisp-itree--insert-fix` | Lisp | 1,249,152 | 4,377,818 | 299 | — | 0 |
| `nelisp--save-restriction` | Lisp | 1,237,532 | 1,853,272 | 1,811 | — | 0 |
| `make-closure` | primitive | 1,207,864 | 1,207,864 | 447 | 5,970 | 0 |
| `quote` | special | 1,161,000 | 1,161,000 | 6,750 | — | 0 |
| `nelisp--fx-special-p` | Lisp | 1,148,878 | 2,483,408 | 295 | — | 1,148,878 |
| `org-fold-core-folding-spec-list` | Lisp | 1,141,121 | 9,964,984 | 301 | — | 0 |
| `nelisp-itree--rotate-left` | Lisp | 1,134,383 | 3,128,666 | 286 | — | 0 |
| `emacs-cc-search-1--line-end-position-scan` | runtime primitive | 1,119,844 | 9,076,615 | 599 | — | 0 |
| `pcase--u1` | Lisp | 1,109,946 | 9,954,754 | 237 | — | 494,760 |
| `special-variable-p` | primitive | 1,098,041 | 2,463,455 | 546 | — | 0 |
| `unwind-protect` | special | 1,089,531 | 7,313,267,671 | 928 | — | 0 |
| `nelisp--live-loop-p` | Lisp | 1,067,272 | 1,075,121 | 19 | — | 0 |
| `nelisp--restore-restriction` | Lisp | 1,052,774 | 1,055,224 | 1,811 | — | 0 |
| `fixnump` | Lisp | 998,958 | 1,439,758 | 1,358 | — | 0 |
| `get-char-property` | primitive | 998,706 | 5,408,879 | 602 | 602 | 0 |
| `symbol-name` | primitive | 977,204 | 977,720 | 3,121 | — | 0 |
| `nelisp-ov--prop-flags` | Lisp | 967,500 | 967,500 | 1,500 | — | 0 |
| `nelisp--rx-exec` | runtime primitive | 934,894 | 934,894 | 337 | — | 0 |
| `=` | primitive | 923,201 | 936,204 | 630 | — | 0 |
| `nth` | primitive | 903,382 | 903,382 | 2,347 | — | 0 |
| `numberp` | primitive | 901,632 | 901,632 | 3,309 | — | 0 |
| `nelisp--motion-forward-line` | Lisp | 900,036 | 2,389,654 | 299 | — | 0 |
| `overlay-recenter` | primitive | 868,277 | 1,082,791 | 602 | 602 | 0 |
| `stringp` | primitive | 847,947 | 847,947 | 2,933 | — | 0 |
| `buffer-local-value` | primitive | 844,136 | 4,125,419 | 302 | 304 | 0 |
| `nelisp-buffer-local--redirect-vector` | Lisp | 827,500 | 2,346,023 | 304 | — | 827,500 |
| `nelisp-buffer-narrow-start` | Lisp | 823,332 | 823,332 | 2,420 | — | 0 |
| `nelisp--gb-find-char` | runtime primitive | 805,506 | 805,506 | 897 | — | 0 |
| `special-form-p` | runtime primitive | 799,392 | 799,392 | 1,295 | — | 0 |
| `list` | primitive | 773,514 | 1,638,187 | 715 | 5,626 | 0 |
| `match-data` | primitive | 764,591 | 764,591 | 328 | 2,810 | 0 |
| `bytecomp--check-eq-args` | Lisp | 760,494 | 1,433,031 | 283 | — | 760,494 |
| `cdr-safe` | primitive | 759,218 | 759,218 | 546 | — | 759,218 |
| `emacs-buffer--native-property-state` | Lisp | 756,413 | 1,387,008 | 301 | — | 756,413 |
| `nelisp--motion-bol` | Lisp | 748,696 | 1,489,618 | 598 | — | 0 |
| `dolist` | Lisp | 746,651 | 546,795,239 | 1,204 | — | 0 |
| `bytecomp--dodgy-eq-arg-p` | Lisp | 710,677 | 710,677 | 607 | — | 710,677 |
| `set-match-data` | primitive | 701,567 | 701,567 | 328 | 2,810 | 0 |
| `make-symbol` | primitive | 694,239 | 705,834 | 1,012 | — | 0 |
| `nelisp-buffer-local--redirect` | Lisp | 684,332 | 2,984,320 | 302 | — | 684,332 |
| `nelisp-ov--in` | Lisp | 671,182 | 671,182 | 602 | — | 0 |
| `nlre--nat-searchable-text` | Lisp | 660,299 | 736,991 | 309 | — | 0 |
| `nelisp-itree--newlimit` | Lisp | 657,308 | 657,308 | 572 | — | 0 |
| `nlre--nat-run-buffer` | Lisp | 645,915 | 1,518,692 | 309 | — | 0 |
| `emacs-buffer--native-property-owner` | Lisp | 643,165 | 643,165 | 307 | — | 643,165 |
| `match-beginning` | primitive | 642,549 | 1,640,945 | 379 | 2,999 | 0 |
| `org-element-create` | Lisp | 636,093 | 32,280,675 | 2 | 2 | 0 |
| `nelisp--fxc-late-bind-p` | Lisp | 634,276 | 634,276 | 240 | — | 0 |
| `overlays-in` | primitive | 593,447 | 1,264,629 | 602 | 602 | 0 |
| `macroexpand-all` | Lisp | 591,033 | 161,309,411 | 51 | — | 0 |
| `nlre--nat-words-string` | Lisp | 585,187 | 1,245,008 | 53 | — | 0 |
| `buffer-modified-p` | primitive | 575,197 | 7,718,100 | 301 | 307 | 0 |
| `nlre--nat-node` | Lisp | 568,192 | 18,416,408 | 157 | — | 568,192 |
| `logior` | primitive | 552,371 | 552,371 | 967 | — | 0 |
| `delq` | primitive | 532,608 | 1,211,891 | 206 | 620 | 0 |
| `nelisp--fx-arglist-shape` | Lisp | 527,840 | 641,549 | 30 | — | 527,840 |
| `buffer-live-p` | primitive | 517,627 | 801,592 | 309 | 52 | 0 |
| `append` | primitive | 513,301 | 538,038 | 362 | 1,410 | 0 |
| `match-end` | primitive | 510,172 | 1,095,214 | 300 | 5,184 | 0 |
| `unless` | Lisp | 496,226 | 1,578,875,292 | 749 | — | 0 |
| `pcase--split-rest` | Lisp | 472,337 | 1,898,074 | 89 | — | 472,337 |
| `get-char-property-and-overlay` | primitive | 468,991 | 4,009,143 | 301 | 301 | 0 |
| `pcase--split-equal` | Lisp | 454,110 | 617,528 | 160 | — | 454,110 |
| `function` | special | 453,306 | 453,306 | 903 | — | 0 |
| `nlre--posix-class-p` | Lisp | 450,910 | 1,325,759 | 126 | — | 0 |
| `nlre--nat-emit` | Lisp | 428,975 | 428,975 | 83 | — | 428,975 |
| `pcase--split-match` | Lisp | 422,940 | 1,573,889 | 206 | — | 422,940 |
| `integerp` | primitive | 417,920 | 417,920 | 1,262 | — | 0 |
| `re-search-forward` | primitive | 409,878 | 11,104,453 | 305 | 366 | 0 |
| `nlre--nat-program-syn` | Lisp | 398,847 | 2,003,923 | 305 | — | 0 |
| `nelisp-ov--plist-flags` | Lisp | 392,580 | 485,280 | 300 | — | 0 |
| `point-max` | primitive | 383,284 | 383,284 | 607 | — | 0 |
| `get-text-property` | primitive | 380,100 | 380,100 | 300 | — | 0 |
| `point-min` | primitive | 379,667 | 379,667 | 608 | — | 0 |
| `files--buffer-key` | Lisp | 372,764 | 584,668 | 301 | — | 0 |
| `condition-case` | special | 371,954 | 1,571,031,202 | 333 | — | 0 |
| `macroexp-if` | Lisp | 362,334 | 564,116 | 89 | — | 362,334 |
| `symbol-function` | primitive | 347,450 | 347,450 | 50 | — | 0 |
| `internal--compiler-macro-cXXr` | Lisp | 335,729 | 1,170,645 | 26 | — | 0 |
| `cl-some` | Lisp | 333,079 | 921,498 | 56 | — | 0 |
| `nlre--set-match` | Lisp | 329,429 | 2,061,804 | 128 | — | 0 |
| `max` | primitive | 325,414 | 329,985 | 603 | — | 0 |
| `min` | primitive | 324,370 | 324,370 | 602 | — | 0 |
| `plist-get` | primitive | 323,713 | 324,832 | 758 | 3,709 | 0 |
| `current-buffer` | primitive | 322,461 | 322,461 | 633 | 1,377 | 0 |
| `nlre--set-node-match` | Lisp | 318,911 | 2,380,715 | 256 | — | 0 |
| `nelisp-marker-p` | Lisp | 318,093 | 318,093 | 602 | — | 0 |
| `markerp` | primitive | 294,715 | 294,715 | 905 | 907 | 0 |
| `overlay-start` | primitive | 293,085 | 293,085 | 303 | 303 | 0 |
| `overlay-end` | primitive | 292,123 | 292,123 | 302 | 302 | 0 |
| `pcase--macroexpand` | Lisp | 285,447 | 879,899 | 157 | — | 265,441 |
| `nelisp--fx-env-ok-p` | Lisp | 274,205 | 274,205 | 30 | — | 274,205 |
| `org-element-property` | Lisp | 273,314 | 8,885,633 | 18 | — | 0 |
| `nelisp-ov--start` | Lisp | 271,711 | 271,711 | 300 | — | 0 |
| `nelisp-ov--stop` | Lisp | 271,710 | 271,710 | 300 | — | 0 |
| `nelisp--fx-rebinds-p` | Lisp | 271,348 | 397,499 | 2 | — | 0 |
| `nlre--nat-forward-text` | Lisp | 268,759 | 994,844 | 304 | — | 0 |
| `put` | primitive | 262,361 | 262,361 | 101 | — | 0 |
| `org-element--plist-property--inliner` | Lisp | 254,102 | 318,364 | 10 | — | 0 |
| `files--buffer-initial-tick-value` | Lisp | 249,536 | 249,536 | 301 | — | 0 |
| `nelisp--fx-make-record` | Lisp | 248,848 | 352,801 | 24 | — | 0 |
| `listp` | primitive | 248,394 | 248,394 | 717 | — | 0 |
| `nelisp--check-symbol` | Lisp | 248,182 | 248,182 | 546 | — | 0 |
| `nlre--word-p` | Lisp | 247,078 | 874,849 | 126 | — | 0 |
| `org-element-property-raw` | Lisp | 241,504 | 8,108,333 | 18 | — | 0 |
| `eval` | primitive | 230,506 | 235,556 | 122 | — | 0 |
| `nlre--nat-cache-entry` | Lisp | 229,781 | 9,805,191 | 18 | — | 0 |
| `nlre--parse-seq` | Lisp | 221,915 | 977,771 | 17 | — | 0 |
| `nelisp--fx-active-p` | Lisp | 216,373 | 279,241 | 62 | — | 0 |
| `emacs-char-table-ascii-values` | Lisp | 212,900 | 1,063,823 | 5 | — | 0 |
| `pcase--expand-`` | Lisp | 206,877 | 206,877 | 60 | — | 206,877 |
| `cond` | special | 199,402 | 3,576,910,372 | 80 | — | 0 |
| `nelisp--fx-register` | Lisp | 194,417 | 927,527,665 | 25 | — | 0 |
| `booleanp` | Lisp | 186,902 | 186,902 | 252 | — | 0 |
| ``` | Lisp | 185,221 | 3,203,924 | 23 | — | 0 |
| `boundp` | primitive | 183,316 | 192,260 | 382 | 364 | 0 |
| `org-element--property-idx` | Lisp | 178,581 | 243,312 | 93 | 38 | 0 |
| `bytecomp--check-memq-args` | Lisp | 177,493 | 253,549 | 41 | — | 177,493 |
| `nelisp--fx-lambda` | Lisp | 170,903 | 210,878 | 13 | — | 0 |
| `pcase--self-quoting-p` | Lisp | 170,245 | 327,688 | 91 | — | 170,245 |
| `org-element-property-raw--inliner` | Lisp | 165,630 | 265,066 | 8 | — | 0 |
| `nelisp--fx-inline-local-lambdas` | Lisp | 164,313 | 239,338,292 | 28 | — | 0 |
| `nlre--nat-atom-words` | Lisp | 162,560 | 3,205,709 | 40 | — | 0 |
| `nlre--nat-first-atom` | Lisp | 161,958 | 213,043 | 16 | — | 0 |
| `macroexp-copyable-p` | Lisp | 160,528 | 194,062 | 116 | — | 160,528 |
| `nelisp-buffer-p` | Lisp | 157,913 | 157,913 | 311 | — | 0 |
| `backquote-list*` | Lisp | 152,794 | 770,088 | 19 | — | 0 |
| `ash` | primitive | 151,203 | 155,981 | 83 | 6,345 | 0 |
| `nelisp-buffer-tick` | Lisp | 149,747 | 149,747 | 307 | — | 0 |
| `macroexp-const-p` | Lisp | 147,083 | 287,960 | 90 | — | 147,083 |
| `pcase--split-pred` | Lisp | 146,685 | 233,747 | 35 | — | 146,685 |
| `pcase--expand` | Lisp | 146,575 | 11,859,299 | 30 | — | 146,575 |
| `nlre--nat-set-map` | Lisp | 145,610 | 2,526,325 | 43 | — | 0 |
| `nlre--parse-atom` | Lisp | 142,902 | 734,829 | 49 | — | 0 |
| `nlre--nat-nodes` | Lisp | 141,921 | 9,451,637 | 27 | — | 141,921 |
| `nelisp--fx-compile` | Lisp | 140,668 | 890,584,013 | 28 | — | 0 |
| `org-element--parray--inliner` | Lisp | 136,555 | 156,610 | 9 | — | 0 |
| `nelisp-buffer--ambient` | Lisp | 136,178 | 136,178 | 301 | — | 0 |
| `concat` | primitive | 132,745 | 144,027 | 19 | 412 | 0 |
| `nlre--parse-set` | Lisp | 131,242 | 292,561 | 14 | — | 0 |
| `nlre--nat-high-class` | Lisp | 129,543 | 182,323 | 32 | — | 129,543 |
| `nelisp--fx-register-1` | Lisp | 127,823 | 927,333,248 | 25 | — | 0 |
| `nlre--nat-maps-fill-1` | Lisp | 126,363 | 551,917 | 1 | — | 0 |
| `nelisp-itree--propagate-limit` | Lisp | 124,463 | 129,114 | 1 | — | 0 |
| `make-hash-table` | primitive | 123,538 | 123,538 | 36 | — | 0 |
| `nlre--fold-char` | Lisp | 119,822 | 175,453 | 128 | — | 0 |
| `pcase--if` | Lisp | 119,331 | 683,447 | 89 | — | 119,331 |
| `nlre--nat-sm` | Lisp | 118,064 | 734,582 | 27 | — | 0 |
| `nlre--parse-tree` | Lisp | 110,848 | 975,061 | 12 | — | 110,848 |
| `bufferp` | primitive | 110,418 | 110,418 | 309 | — | 0 |
| `nlre--posix-match-p` | Lisp | 110,280 | 1,436,039 | 126 | — | 0 |
| `nthcdr` | primitive | 110,066 | 321,435 | 238 | 528 | 0 |
| `nelisp-buffer-len` | Lisp | 109,242 | 109,242 | 314 | — | 0 |
| `nelisp--fxc-emit-pair-local` | Lisp | 106,591 | 375,934 | 20 | — | 0 |
| `nelisp-buffer-narrow-end` | Lisp | 106,538 | 106,538 | 311 | — | 0 |
| `nelisp-buffer-pend` | Lisp | 105,252 | 105,252 | 308 | — | 0 |
| `nelisp--fx-trace-file` | Lisp | 100,391 | 117,991 | 25 | — | 0 |
| ``--pcase-macroexpander` | Lisp | 99,618 | 306,495 | 60 | — | 99,618 |
| `internal--build-binding` | Lisp | 99,065 | 128,068 | 13 | — | 0 |
| `nlre--nat-first-node` | Lisp | 97,344 | 840,342 | 48 | — | 97,344 |
| `macroexp-unprogn` | Lisp | 96,158 | 96,158 | 137 | — | 96,158 |
| `nelisp--native-recordp` | runtime primitive | 93,318 | 93,318 | 309 | — | 0 |
| `save-current-buffer` | special | 91,898 | 348,130,874 | 9 | — | 0 |
| `nelisp--fx-register-fn` | Lisp | 91,450 | 930,202,843 | 28 | — | 0 |
| `pcase--match` | Lisp | 90,622 | 132,170 | 97 | — | 90,622 |
| `nlre--nat-unicode-set-p` | Lisp | 87,086 | 156,449 | 70 | — | 0 |
| `nelisp--function-epoch` | runtime primitive | 83,913 | 83,913 | 337 | — | 0 |
| `org-element--cache-active-p` | Lisp | 83,723 | 1,154,822 | 6 | — | 0 |
| `macroexp-let*` | Lisp | 82,800 | 91,894 | 69 | — | 82,800 |
| `nelisp--closure-cons` | runtime primitive | 82,463 | 429,913 | 75 | — | 0 |
| `nlre--set-in-ranges` | Lisp | 78,131 | 78,131 | 128 | — | 0 |
| `avl-tree--do-enter` | Lisp | 78,093 | 17,411,592 | 4 | — | 0 |
| `nelisp--fx-retry-errored` | Lisp | 78,059 | 78,059 | 25 | — | 0 |
| `org-element-property--inliner` | Lisp | 75,626 | 226,176 | 7 | — | 0 |
| `org-element--cache-put` | Lisp | 72,754 | 101,818,228 | 2 | — | 0 |
| `nlre--nat-set-hf` | Lisp | 72,082 | 72,082 | 15 | — | 72,082 |
| `org-element-begin` | Lisp | 71,968 | 2,979,197 | 5 | — | 0 |
| `org-element--property-idx--inliner` | Lisp | 70,391 | 154,694 | 9 | — | 0 |
| `cl--parse-loop-clause` | Lisp | 69,660 | 77,200 | 8 | — | 69,660 |
| `nlre--rx-cache-key-form` | Lisp | 68,649 | 445,581 | 7 | — | 0 |
| `nlre--parse-alt` | Lisp | 68,407 | 1,046,178 | 16 | — | 68,407 |
| `org-element-put-property` | Lisp | 66,958 | 50,852,608 | 3 | — | 0 |
| `org-element-type-p--inliner` | Lisp | 63,362 | 107,720 | 5 | — | 0 |
| `org-element--cache-key` | Lisp | 60,931 | 2,440,926 | 4 | — | 0 |
| `nlre--nat-letter-p` | Lisp | 58,049 | 58,049 | 82 | — | 58,049 |
| `string-match` | primitive | 57,378 | 236,697 | 26 | 26,892 | 0 |
| `avl-tree--node-create` | Lisp | 57,094 | 338,714 | 3 | — | 0 |
| `copy-sequence` | primitive | 57,012 | 78,723 | 52 | — | 0 |
| `reverse` | primitive | 56,909 | 56,909 | 11 | — | 0 |
| `buffer-chars-modified-tick` | primitive | 56,770 | 76,396 | 6 | 7 | 56,770 |
| `gv--defsetter` | Lisp | 56,465 | 1,774,812 | 12 | — | 56,465 |
| `org-with-base-buffer` | Lisp | 56,112 | 617,638 | 7 | — | 0 |
| `with-current-buffer` | Lisp | 56,112 | 524,424 | 7 | — | 0 |
| `nlre--translate-char` | Lisp | 55,631 | 55,631 | 128 | — | 0 |
| `cl--safe-expr-p` | Lisp | 55,284 | 96,240 | 28 | — | 55,284 |
| `nlre--sm-plain-p` | Lisp | 53,642 | 53,642 | 12 | — | 53,642 |
| `cl-copy-list` | Lisp | 53,368 | 94,000 | 4 | — | 0 |
| `nelisp--motion-skip-table` | Lisp | 52,694 | 115,329 | 7 | — | 0 |
| `nlre--nat-literal-probe` | Lisp | 51,348 | 108,257 | 11 | — | 51,348 |
| `pcase--small-branch-p` | Lisp | 51,088 | 51,088 | 31 | — | 51,088 |
| `org-element--put-parray--inliner` | Lisp | 50,945 | 59,505 | 2 | — | 0 |
| `format` | primitive | 50,297 | 51,259 | 6 | 989 | 0 |
| `org-element-org-data-parser` | Lisp | 49,399 | 95,516,951 | 1 | — | 0 |
| `make-string` | primitive | 48,722 | 48,722 | 70 | — | 0 |
| `avl-tree--dummyroot` | Lisp | 47,758 | 445,779 | 4 | — | 0 |
| `looking-at` | primitive | 46,836 | 5,602,195 | 7 | 32 | 0 |
| `rx-to-string` | Lisp | 45,796 | 1,088,142 | 1 | — | 45,796 |
| `nelisp--run-hook-call` | Lisp | 45,019 | 30,252,150 | 6 | — | 0 |
| `nlre--parse` | Lisp | 44,849 | 791,661 | 10 | — | 44,849 |
| `org-element-contents-begin` | Lisp | 44,411 | 5,135,979 | 3 | — | 0 |
| `org-element-contents-end` | Lisp | 44,378 | 585,865 | 3 | — | 0 |
| `nelisp--restore-current-buffer` | Lisp | 44,240 | 55,772 | 12 | — | 0 |
| `org-element-end` | Lisp | 44,024 | 603,015 | 3 | — | 0 |
| `nlre--nat-cls-mask` | Lisp | 43,150 | 43,150 | 2 | — | 43,150 |
| `org-at-comment-p` | Lisp | 43,049 | 604,657 | 1 | 1 | 0 |
| `org-point-at-end-of-empty-headline` | Lisp | 43,049 | 601,301 | 1 | 1 | 0 |
| `nlre--character-byte` | Lisp | 42,752 | 42,752 | 128 | — | 0 |
| `nlre--nat-wide-range` | Lisp | 40,267 | 40,267 | 32 | — | 40,267 |
| `cl--block-wrapper--cmacro` | Lisp | 40,218 | 807,174 | 4 | — | 40,218 |
| `nlre--la-note` | Lisp | 39,684 | 58,285 | 5 | — | 39,684 |
| `nlre--nat-posix-set` | Lisp | 39,345 | 2,396,094 | 2 | — | 0 |
| `internal--build-bindings` | Lisp | 39,074 | 485,859 | 13 | — | 0 |
| `emacs-char-table--native-vector-bridge-p` | Lisp | 38,416 | 54,572 | 28 | — | 0 |
| `nlre--set-kind-ranges` | Lisp | 37,554 | 37,554 | 14 | — | 37,554 |
| `nlre--nat-repeat` | Lisp | 36,247 | 243,546 | 20 | — | 36,247 |
| `avl-tree--cmpfun` | Lisp | 36,122 | 425,087 | 3 | — | 0 |
| `nlre--nat-wide-set-p` | Lisp | 35,895 | 35,895 | 32 | — | 35,895 |
| `org-element-type-p` | Lisp | 35,615 | 622,879,464 | 3 | 1 | 0 |
| `nlre--nat-set-bytes` | Lisp | 35,099 | 129,919 | 32 | — | 0 |
| `nelisp--motion-skip-forward` | Lisp | 34,939 | 165,191 | 5 | — | 0 |
| `multibyte-string-p` | primitive | 33,753 | 33,753 | 39 | — | 0 |
| `nlre--nat-looking-at-program` | Lisp | 33,631 | 5,453,401 | 5 | — | 0 |
| `cl--loop-build-ands` | Lisp | 33,052 | 75,969 | 4 | — | 33,052 |
| `org-element--cache-interrupt-p` | Lisp | 32,838 | 266,726 | 2 | — | 0 |
| `type-of` | primitive | 32,781 | 32,781 | 7 | 20,979 | 0 |
| `if-let*` | Lisp | 32,456 | 757,552 | 4 | — | 0 |
| `when-let*` | Lisp | 32,456 | 804,136 | 4 | — | 0 |
| `cl-block` | Lisp | 32,260 | 151,604 | 4 | — | 0 |
| `setf` | Lisp | 32,260 | 2,356,851 | 4 | — | 0 |
| `set-buffer` | primitive | 32,206 | 123,851 | 12 | 1,030 | 0 |
| `org-element--cache-find` | Lisp | 31,238 | 74,489,191 | 1 | — | 0 |
| `nelisp--motion-skip-backward` | Lisp | 30,791 | 102,633 | 2 | — | 0 |
| `emacs-char-table--raw-ref` | Lisp | 30,316 | 84,888 | 28 | — | 0 |
| `avl-tree-enter` | Lisp | 30,306 | 17,205,063 | 3 | — | 0 |
| `org-skip-whitespace` | Lisp | 30,047 | 134,273 | 3 | — | 0 |
| `buffer-base-buffer` | primitive | 29,372 | 38,444 | 12 | 24 | 0 |
| `nlre--nat-bol-ascii-start-p` | Lisp | 29,135 | 57,310 | 10 | — | 29,135 |
| `remq` | Lisp | 28,490 | 28,490 | 28 | — | 0 |
| `forward-line` | primitive | 28,008 | 133,540 | 7 | 34 | 0 |
| `nelisp--fxc-box-call` | Lisp | 26,845 | 157,533 | 6 | — | 0 |
| `gv-get` | Lisp | 26,218 | 1,979,549 | 6 | — | 26,218 |
| `nlre--nat-first-seq` | Lisp | 26,159 | 327,227 | 13 | — | 26,159 |
| `org-element--cache-compare` | Lisp | 25,866 | 10,090,127 | 2 | — | 0 |
| `nlre--ascii-set-plan` | Lisp | 25,563 | 96,738 | 14 | — | 0 |
| `avl-tree--node-balance` | Lisp | 25,515 | 226,210 | 2 | — | 0 |
| `nelisp-buffer-local-make` | Lisp | 25,136 | 159,041 | 2 | — | 25,136 |
| `avl-tree--node-data` | Lisp | 24,899 | 224,898 | 2 | — | 0 |
| `org-element--cache-sync` | Lisp | 24,850 | 25,745,369 | 1 | — | 0 |
| `intern` | primitive | 24,805 | 24,805 | 7 | — | 0 |
| `1-` | primitive | 24,568 | 78,356 | 6 | — | 0 |
| `org-element--current-element` | Lisp | 24,437 | 60,325,042 | 1 | — | 0 |
| `pcase--get-macroexpander` | Lisp | 24,240 | 24,240 | 60 | — | 24,240 |
| `safe-length` | primitive | 24,199 | 32,090 | 18 | — | 0 |
| `org-with-gensyms` | Lisp | 24,048 | 2,060,250 | 3 | — | 0 |
| `funcall` | primitive | 24,042 | 1,568,737,975 | 6 | — | 0 |
| `declare-function` | Lisp | 23,675 | 32,026 | 3 | — | 0 |
| `org-element-headline-parser` | Lisp | 23,293 | 4,546,772 | 1 | — | 0 |
| `setcdr` | primitive | 22,727 | 22,727 | 40 | — | 0 |
| `nelisp--fx-hopeless-p` | Lisp | 22,678 | 22,678 | 28 | — | 0 |
| `org-element--next-mode` | Lisp | 22,455 | 5,351,551 | 1 | — | 0 |
| `nlre--nat-ascii-start-atom-p` | Lisp | 22,422 | 28,175 | 13 | — | 22,422 |
| `nelisp--motion-parse-skip-spec` | Lisp | 22,090 | 23,941 | 5 | — | 0 |
| `rx--translate` | Lisp | 21,016 | 1,420,254 | 5 | — | 0 |
| `org-element--parse-to` | Lisp | 20,638 | 589,475,207 | 1 | — | 0 |
| `last` | Lisp | 20,521 | 52,611 | 18 | — | 0 |
| `nelisp--live-buffer-arg` | Lisp | 20,513 | 32,311 | 12 | — | 0 |
| `count-lines` | Lisp | 20,509 | 90,878 | 2 | 2 | 20,509 |
| `rx--translate-counted-repetition` | Lisp | 20,197 | 79,227 | 1 | — | 0 |
| `org-cycle-show-empty-lines` | Lisp | 19,846 | 4,413,641 | 1 | 1 | 0 |
| `nelisp-goto-char` | Lisp | 19,612 | 30,728 | 7 | — | 0 |
| `org-match-line` | Lisp | 19,141 | 2,349,638 | 1 | 1 | 0 |
| `require` | primitive | 18,761 | 64,374 | 3 | — | 0 |
| `org-element-at-point` | Lisp | 18,508 | 622,523,436 | 1 | — | 0 |
| `macroexp-compiling-p` | Lisp | 18,205 | 18,205 | 4 | — | 18,205 |
| `rx--check-repeat-arg` | Lisp | 17,564 | 27,103 | 1 | — | 0 |
| `featurep` | primitive | 17,468 | 17,640 | 1 | 45 | 0 |
| `org-element--cache-verify-element` | Lisp | 17,460 | 2,640,995 | 1 | — | 0 |
| `avl-tree--node-left--inliner` | Lisp | 17,384 | 89,244 | 2 | — | 0 |
| `avl-tree--node-right--inliner` | Lisp | 17,210 | 89,070 | 2 | — | 0 |
| `org-headline-re` | Lisp | 16,872 | 1,760,887 | 1 | — | 0 |
| `org-cycle-item-indentation` | Lisp | 16,828 | 625,439,329 | 1 | 1 | 0 |
| `org-unlogged-message` | Lisp | 16,456 | 311,075 | 1 | 1 | 0 |
| `avl-tree--enter-balance` | Lisp | 16,448 | 3,108,735 | 1 | — | 0 |
| `org-cycle` | Lisp | 16,351 | 1,555,309,537 | 1 | 1 | 0 |
| `org-at-item-p` | Lisp | 16,272 | 623,210,255 | 1 | 1 | 0 |
| `skip-chars-forward` | primitive | 16,050 | 181,241 | 5 | 19 | 0 |
| `emacs-cc-search-1--note-line-motion` | Lisp | 15,930 | 95,517 | 1 | — | 0 |
| `setcar` | primitive | 15,099 | 15,099 | 23 | — | 0 |
| `nelisp--tp-validate` | Lisp | 14,966 | 20,594 | 4 | — | 0 |
| `rx--translate-bounded-repetition` | Lisp | 14,937 | 132,714 | 1 | — | 0 |
| `avl-tree--node-left` | Lisp | 14,824 | 594,556 | 1 | — | 0 |
| `org-element--cache-key-less-p` | Lisp | 13,940 | 10,064,261 | 2 | — | 0 |
| `org-knuth-hash` | Lisp | 13,882 | 107,333 | 1 | 1 | 0 |
| `nelisp-itree-set-region` | Lisp | 13,715 | 149,635 | 1 | — | 0 |
| `nelisp--fx-retry-ready-p` | Lisp | 13,622 | 27,861 | 3 | — | 0 |
| `emacs-buffer-builtins--text-properties-at-around` | Lisp | 13,257 | 74,929 | 2 | — | 0 |
| `nlre--nat-anchored-program` | Lisp | 13,248 | 4,786,856 | 10 | — | 0 |
| `org-cycle-internal-global` | Lisp | 13,173 | 902,081,783 | 1 | 1 | 0 |
| `org-fold-hide-drawer-all` | Lisp | 13,028 | 10,505,205 | 1 | 1 | 0 |
| `run-hook-with-args` | primitive | 12,910 | 27,295,543 | 2 | 188 | 0 |
| `emacs-syntax-table-current` | Lisp | 12,904 | 17,629 | 5 | — | 0 |
| `nelisp--gb-substring` | runtime primitive | 12,872 | 12,872 | 8 | — | 0 |
| `hash-table-count` | primitive | 12,702 | 12,702 | 28 | — | 0 |
| `org-element-put-property--inliner` | Lisp | 12,698 | 142,278 | 1 | — | 0 |
| `org-cycle-level` | Lisp | 12,681 | 20,972,420 | 1 | 1 | 0 |
| `nelisp-buffer-local--new-cell` | Lisp | 12,506 | 34,536 | 2 | — | 0 |
| `emacs-char-table--owner-state-p` | Lisp | 12,480 | 20,280 | 5 | — | 0 |
| `nelisp-ov--move-overlay` | Lisp | 12,346 | 305,703 | 1 | — | 0 |
| `cl--pcase-mutually-exclusive-p` | Lisp | 11,936 | 13,015 | 1 | — | 11,936 |
| `nlre--setup-syntax-table` | Lisp | 11,870 | 54,407 | 2 | — | 0 |
| `avl-tree--node-balance--inliner` | Lisp | 11,791 | 612,188 | 1 | — | 0 |
| `rx--atomic-regexp` | Lisp | 11,677 | 21,094 | 2 | — | 0 |
| `nbutlast` | Lisp | 11,593 | 15,713 | 2 | — | 0 |
| `emacs-special-buffers-message` | Lisp | 11,542 | 31,647 | 1 | — | 0 |
| `nelisp--lh-attach-once` | Lisp | 10,903 | 24,807 | 3 | — | 0 |
| `macroexp--fgrep` | Lisp | 10,806 | 33,048 | 6 | — | 10,806 |
| `avl-tree--node-branch` | runtime primitive | 10,713 | 10,713 | 5 | — | 0 |
| `org-babel-hide-result-toggle-maybe` | Lisp | 10,696 | 2,371,023 | 1 | — | 0 |
| `org-cycle-global` | Lisp | 10,679 | 1,555,326,264 | 1 | 1 | 0 |
| `line-number-at-pos` | primitive | 10,613 | 20,391 | 2 | 2 | 0 |
| `org-element--cache-root` | Lisp | 10,569 | 605,125 | 1 | — | 0 |
| `cl--loop-let` | Lisp | 10,516 | 14,792 | 4 | — | 10,516 |
| `nelisp-point` | Lisp | 10,470 | 14,402 | 9 | — | 0 |
| `emacs-char-table--owner-current-state` | Lisp | 10,360 | 29,145 | 5 | — | 0 |
| `/=` | primitive | 10,335 | 11,840 | 19 | — | 0 |
| `emacs-char-table--topology-node-p` | Lisp | 10,295 | 14,522 | 5 | — | 0 |
| `syntax-table` | primitive | 10,288 | 27,917 | 5 | — | 0 |
| `nelisp--run-hook-value` | Lisp | 10,072 | 30,265,046 | 3 | — | 0 |
| `nlre--parse-brace` | Lisp | 10,047 | 19,775 | 2 | — | 10,047 |
| `nlre--nat-bsearch-narrow` | Lisp | 10,042 | 31,108 | 1 | — | 0 |
| `emacs-cc-search-1--forward-line-scan` | runtime primitive | 10,015 | 10,015 | 7 | — | 0 |
| `<` | primitive | 9,938 | 225,466 | 7 | — | 0 |
| `nelisp--fx-simple-arg-p` | Lisp | 9,849 | 13,915 | 2 | — | 0 |
| `emacs-char-table--owned-p` | Lisp | 9,787 | 59,837 | 5 | — | 0 |
| `nlre--parse-interval-count` | Lisp | 9,728 | 9,728 | 3 | — | 9,728 |
| `org-babel-header-arg-expand` | Lisp | 9,695 | 13,771 | 1 | — | 0 |
| `org-fold--hide-drawers` | Lisp | 9,688 | 10,468,150 | 1 | 1 | 0 |
| `nlre--nat-star` | Lisp | 9,625 | 266,691 | 2 | — | 9,625 |
| `nelisp--closure-p` | runtime primitive | 9,533 | 9,533 | 28 | — | 0 |
| `emacs-buffer-builtins--text-properties-at-arguments` | Lisp | 9,527 | 33,276 | 2 | — | 0 |
| `plistp` | Lisp | 9,399 | 42,019 | 2 | — | 0 |
| `nelisp--lh-req` | Lisp | 9,364 | 34,171 | 3 | — | 0 |
| `nelisp--motion-skip-limit` | Lisp | 9,260 | 11,699 | 7 | — | 0 |
| `rx--translate-form` | Lisp | 9,256 | 1,379,089 | 2 | — | 0 |
| `indirect-variable` | primitive | 9,224 | 43,968 | 8 | — | 9,224 |
| `org-cycle-display-link-previews` | Lisp | 8,989 | 9,825 | 1 | 1 | 0 |
| `org-cycle-hide-archived-subtrees` | Lisp | 8,989 | 13,973 | 1 | 1 | 0 |
| `org-cycle-optimize-window-after-visibility-change` | Lisp | 8,989 | 29,130 | 1 | 1 | 0 |
| `regexp-quote` | primitive | 8,933 | 12,879 | 2 | 896 | 0 |
| `nelisp--looking-at-reference` | Lisp | 8,656 | 5,476,559 | 5 | — | 0 |
| `rx--translate-**` | Lisp | 8,643 | 664,405 | 1 | — | 0 |
| `avl-tree--node-data--inliner` | Lisp | 8,532 | 44,462 | 1 | — | 0 |
| `get-buffer-window` | primitive | 8,427 | 19,546 | 1 | 1 | 8,427 |
| `rx--translate-seq` | Lisp | 8,361 | 727,303 | 2 | — | 0 |
| `line-beginning-position` | primitive | 8,296 | 10,958 | 2 | 15 | 0 |
| `nlre--nat-maps-fill` | Lisp | 8,248 | 566,320 | 1 | — | 0 |
| `nlre--nat-cls-fill` | Lisp | 8,214 | 595,988 | 1 | — | 0 |
| `take` | primitive | 8,214 | 13,055 | 5 | — | 0 |
| `nlre--nat-bsearch-narrowed` | Lisp | 8,165 | 3,236,670 | 1 | — | 0 |
| `point-marker` | primitive | 8,130 | 15,547 | 2 | — | 0 |
| `avl-tree--dir-to-sign` | Lisp | 8,114 | 305,658 | 1 | — | 0 |
| `avl-tree--switch-dir` | Lisp | 8,114 | 289,062 | 1 | — | 0 |
| `macroexpand` | primitive | 8,081 | 12,773 | 1 | — | 8,081 |
| `cl-assert` | Lisp | 8,016 | 18,129 | 1 | — | 0 |
| `condition-case-unless-debug` | Lisp | 8,016 | 589,505,050 | 1 | — | 0 |
| `nelisp-ov--check` | Lisp | 8,016 | 22,461 | 1 | — | 0 |
| `org-with-point-at` | Lisp | 8,016 | 619,783,983 | 1 | — | 0 |
| `pcase` | Lisp | 8,016 | 3,961,280 | 1 | — | 0 |
| `save-match-data` | Lisp | 8,016 | 498,248 | 1 | — | 0 |
| `nelisp--fx-retry-delay` | Lisp | 7,973 | 11,859 | 2 | — | 0 |
| `pcase--mutually-exclusive-p` | Lisp | 7,866 | 21,466 | 1 | — | 0 |
| `>` | primitive | 7,731 | 7,731 | 8 | — | 0 |
| `nelisp-ov--buffer` | Lisp | 7,664 | 7,664 | 2 | — | 0 |
| `butlast` | Lisp | 7,639 | 20,694 | 5 | — | 0 |
| `nelisp-point-max` | Lisp | 7,535 | 11,733 | 5 | — | 0 |
| `nlre--nat-looking-at` | Lisp | 7,497 | 5,460,898 | 5 | — | 0 |
| `format-message` | primitive | 7,469 | 11,383 | 1 | — | 0 |
| `nlre--rx-to-string-original` | Lisp | 7,315 | 738,002 | 1 | — | 0 |
| `pcase--funcall` | Lisp | 7,305 | 24,885 | 2 | — | 7,305 |
| `nlre--nat-reuse-syntax-program` | Lisp | 7,104 | 12,635 | 6 | — | 0 |
| `nelisp--closure-make` | runtime primitive | 7,042 | 7,042 | 14 | — | 0 |
| `nlre--seq-nodes` | Lisp | 7,026 | 7,026 | 12 | — | 0 |
| `nlre--looking-at-1` | Lisp | 7,005 | 5,467,903 | 5 | — | 0 |
| `nelisp--syntax-table-object-p` | Lisp | 6,908 | 29,993 | 1 | — | 0 |
| `skip-chars-backward` | primitive | 6,897 | 109,530 | 2 | 3 | 0 |
| `nelisp--char-table-vector-bridge-p` | runtime primitive | 6,860 | 6,860 | 28 | — | 0 |
| `get-buffer` | primitive | 6,806 | 9,617 | 2 | — | 0 |
| `natnump` | primitive | 6,735 | 7,569 | 3 | 10 | 0 |
| `nelisp--w202-property-change` | Lisp | 6,640 | 19,126 | 2 | — | 0 |
| `nlre--nat-opt` | Lisp | 6,593 | 1,617,920 | 3 | — | 6,593 |
| `string-match-p` | Lisp | 6,482 | 567,454 | 1 | — | 0 |
| `nlre--nat-context-fill` | Lisp | 6,341 | 13,091 | 1 | — | 6,341 |
| `message` | primitive | 6,250 | 38,229 | 1 | 1 | 0 |
| `nlre--nat-entry-ready` | Lisp | 6,124 | 613,997 | 2 | — | 0 |
| `nelisp-buffer-substring` | Lisp | 6,111 | 16,090 | 7 | — | 0 |
| `emacs-buffer-builtins--native-property-read-target` | Lisp | 6,098 | 8,792 | 2 | — | 0 |
| `emacs-buffer-builtins--native-text-properties-at` | Lisp | 6,044 | 17,994 | 2 | — | 0 |
| `run-hook-with-args-until-success` | primitive | 6,029 | 2,990,413 | 1 | 6 | 0 |
| `emacs-buffer--copy-sequence` | Lisp | 6,020 | 17,450 | 1 | — | 6,020 |
| `nlre--nat-cls-ensure` | Lisp | 5,939 | 607,873 | 2 | — | 0 |
| `*` | primitive | 5,892 | 219,099 | 3 | — | 0 |
| `move-overlay` | primitive | 5,841 | 2,146,149 | 1 | 1 | 0 |
| `derived-mode-p` | Lisp | 5,759 | 6,584 | 1 | — | 0 |
| `emacs-char-table-p` | Lisp | 5,708 | 13,600 | 3 | — | 0 |
| `nelisp--tp-value-at` | Lisp | 5,703 | 7,245 | 1 | — | 0 |
| `interactive` | special | 5,675 | 5,675 | 4 | — | 0 |
| `emacs-buffer-builtins--property-read-position` | Lisp | 5,513 | 9,315 | 2 | — | 0 |
| `org-load-modules-maybe` | Lisp | 5,485 | 5,796 | 1 | 1 | 0 |
| `emacs-buffer-builtins--text-property-object` | Lisp | 5,386 | 9,106 | 2 | — | 0 |
| `nelisp-buffer-local--note` | Lisp | 5,326 | 7,372 | 2 | — | 0 |
| `logand` | primitive | 5,250 | 5,250 | 10 | — | 0 |
| `nelisp--check-string` | Lisp | 5,236 | 5,236 | 14 | — | 0 |
| `nlre--nat-narrow-text` | Lisp | 5,235 | 11,340 | 1 | — | 5,235 |
| `plist-put` | primitive | 5,214 | 5,214 | 1 | 20 | 0 |
| `pcase--eval` | Lisp | 5,135 | 32,675 | 5 | — | 5,135 |
| `emacs-special-buffers--standalone-batch-p` | Lisp | 5,129 | 7,396 | 1 | — | 0 |
| `emacs-char-table--owner-cache` | Lisp | 5,032 | 34,177 | 5 | — | 0 |
| `emacs-char-table-subtype` | Lisp | 5,001 | 13,645 | 1 | — | 0 |
| `next-property-change` | primitive | 4,986 | 24,112 | 2 | — | 0 |
| `buffer-file-name` | primitive | 4,798 | 20,638 | 1 | 5 | 4,798 |
| `nelisp-ov--node` | Lisp | 4,687 | 4,687 | 1 | — | 0 |
| `nlre--expand-search-spaces` | Lisp | 4,650 | 4,650 | 10 | — | 4,650 |
| `nlre--nat-syntax-key` | Lisp | 4,649 | 14,285 | 2 | — | 0 |
| `nelisp--w202-position` | Lisp | 4,630 | 4,630 | 10 | — | 0 |
| `nlre--ascii-set-plan-build` | Lisp | 4,488 | 6,474 | 1 | — | 4,488 |
| `nlre--nat-class-properties-safe-p` | Lisp | 4,433 | 5,946 | 1 | — | 0 |
| `rx--translate-symbol` | Lisp | 4,403 | 5,845 | 1 | — | 0 |
| `nelisp--record-type` | Lisp | 4,346 | 4,346 | 12 | — | 0 |
| `looking-at-p` | Lisp | 4,336 | 321,019 | 1 | — | 4,336 |
| `rx--bracket` | Lisp | 4,331 | 7,979 | 1 | — | 0 |
| `cl--unused-var-p` | Lisp | 4,276 | 4,276 | 4 | — | 4,276 |
| `nelisp-ov--native-properties-empty-p` | Lisp | 4,223 | 7,899 | 1 | — | 0 |
| `nelisp--lh-select` | Lisp | 4,184 | 4,952 | 3 | — | 0 |
| `rx--sequence` | Lisp | 4,140 | 5,746 | 2 | — | 0 |
| `vectorp` | primitive | 4,083 | 4,083 | 15 | — | 0 |
| `nelisp--profiler-control` | runtime primitive | 3,977 | 3,977 | 1 | — | 0 |
| `eql` | primitive | 3,970 | 4,492 | 6 | — | 0 |
| `nelisp-buffer-overlays` | Lisp | 3,916 | 3,916 | 1 | — | 0 |
| `macroexp-progn` | Lisp | 3,758 | 3,758 | 9 | — | 3,758 |
| `nlre--ct-epoch-sync` | Lisp | 3,650 | 11,113 | 1 | — | 0 |
| `nlre--install-syntax-cache-hook` | Lisp | 3,608 | 14,721 | 1 | — | 0 |
| `nelisp--fxc-unsupported` | Lisp | 3,440 | 3,440 | 4 | — | 0 |
| `text-properties-at` | primitive | 3,374 | 78,303 | 2 | — | 0 |
| `buffer-name` | primitive | 3,259 | 5,709 | 1 | 20 | 0 |
| `cl--block-wrapper` | primitive | 3,206 | 43,591 | 1 | — | 3,206 |
| `bolp` | primitive | 3,204 | 3,204 | 4 | 2 | 0 |
| `nelisp-buffer-blen` | Lisp | 3,119 | 3,119 | 8 | — | 0 |
| `emacs-buffer-builtins--property-target` | Lisp | 3,110 | 12,216 | 2 | — | 0 |
| `standard-category-table` | primitive | 3,091 | 3,972 | 1 | — | 0 |
| `nlre--nat-ascii-ranges-p` | Lisp | 2,974 | 2,974 | 4 | — | 0 |
| `emacs-buffer-builtins--property-bounds` | Lisp | 2,880 | 2,880 | 2 | — | 0 |
| `nlre--nat-new-loop` | Lisp | 2,880 | 2,880 | 2 | — | 2,880 |
| `number-to-string` | primitive | 2,818 | 2,818 | 1 | 50 | 0 |
| `nlre--nat-maps-evict` | Lisp | 2,799 | 4,431 | 1 | — | 2,799 |
| `org-element-adopt` | Lisp | 2,728 | 3,348 | 2 | 2 | 0 |
| `emacs-cc-search-1--line-beginning-position-scan` | runtime primitive | 2,662 | 2,662 | 2 | — | 0 |
| `defvar` | special | 2,642 | 2,642 | 2 | — | 0 |
| `nelisp--count-buffer-newlines` | Lisp | 2,614 | 3,402 | 1 | — | 0 |
| `get` | primitive | 2,569 | 2,569 | 7 | 33,827 | 0 |
| `nelisp--fx-marker-lambda` | Lisp | 2,523 | 3,450 | 1 | — | 0 |
| `nlre--nat-bsearch-late` | Lisp | 2,520 | 3,239,190 | 1 | — | 0 |
| `overlay-get` | primitive | 2,485 | 6,580 | 2 | 2 | 0 |
| `nelisp--message-quoting-style` | Lisp | 2,442 | 3,372 | 1 | — | 0 |
| `nelisp-point-min` | Lisp | 2,437 | 3,930 | 4 | — | 0 |
| `nlre--ct-epoch` | Lisp | 2,370 | 6,201 | 1 | — | 0 |
| `>=` | primitive | 2,340 | 6,864 | 2 | — | 0 |
| `assoc` | primitive | 2,316 | 2,316 | 2 | — | 0 |
| `recordp` | primitive | 2,291 | 2,291 | 4 | — | 0 |
| `nlre--nat-run-region` | Lisp | 2,188 | 4,062 | 1 | — | 0 |
| `mod` | primitive | 2,181 | 2,703 | 1 | 1 | 0 |
| `abs` | primitive | 2,179 | 2,496 | 1 | 1 | 0 |
| `rx--enclose` | Lisp | 2,173 | 3,648 | 1 | — | 0 |
| `emacs-buffer--ext-text-props` | Lisp | 2,134 | 2,134 | 1 | — | 2,134 |
| `nlre--nat-finite-wide-set` | Lisp | 2,114 | 2,114 | 2 | — | 2,114 |
| `+` | primitive | 2,082 | 2,082 | 2 | — | 0 |
| `standard-case-table` | primitive | 2,070 | 2,710 | 1 | — | 0 |
| `nlre--nat-narrow-fold-ok` | Lisp | 2,000 | 2,249 | 1 | — | 0 |
| `nlre--nat-decline` | Lisp | 1,878 | 1,878 | 1 | — | 0 |
| `nelisp--chartab-native-object-p` | Lisp | 1,760 | 2,344 | 1 | — | 0 |
| `nelisp--hook-list-p` | Lisp | 1,712 | 2,824 | 2 | — | 0 |
| `nlre--current-translate-table` | Lisp | 1,653 | 1,902 | 1 | — | 0 |
| `char-before` | primitive | 1,652 | 1,652 | 1 | — | 0 |
| `bobp` | primitive | 1,572 | 1,572 | 1 | 1 | 0 |
| `eobp` | primitive | 1,571 | 1,571 | 1 | 27 | 0 |
| `emacs-window--leaves-of` | Lisp | 1,514 | 1,514 | 1 | — | 1,514 |
| `plusp` | Lisp | 1,480 | 1,480 | 2 | — | 0 |
| `nelisp--char-table-epoch` | runtime primitive | 1,477 | 1,477 | 1 | — | 0 |
| `zerop` | Lisp | 1,476 | 1,476 | 2 | — | 0 |
| `characterp` | primitive | 1,425 | 1,425 | 3 | 1,130 | 0 |
| `throw` | primitive | 1,418 | 3,343 | 1 | 704 | 0 |
| `nlre--nat-layout-ok` | Lisp | 1,407 | 1,407 | 2 | — | 0 |
| `string-as-unibyte` | primitive | 1,322 | 1,322 | 2 | — | 0 |
| `emacs-char-table--native-p` | Lisp | 1,271 | 1,271 | 2 | — | 0 |
| `nelisp-buffer-size` | Lisp | 1,261 | 2,074 | 2 | — | 0 |
| `emacs-special-buffers--standalone-p` | Lisp | 1,236 | 1,568 | 1 | — | 0 |
| `emacs-buffer--native-copy-sequence` | Lisp | 1,206 | 8,558 | 1 | — | 0 |
| `nelisp-itree--make` | Lisp | 1,191 | 1,820 | 1 | — | 0 |
| `nlre--posix-ranges` | Lisp | 1,183 | 1,183 | 1 | — | 1,183 |
| `nlre--nat-bsearch-cls` | Lisp | 1,137 | 1,137 | 1 | — | 0 |
| `functionp` | primitive | 1,112 | 1,112 | 2 | — | 0 |
| `string-bytes` | primitive | 1,064 | 1,064 | 2 | — | 0 |
| `symbol-value` | primitive | 1,062 | 1,062 | 3 | 20,543 | 0 |
| `floatp` | primitive | 1,044 | 1,044 | 4 | — | 0 |
| `nelisp--tp-check-object` | Lisp | 992 | 992 | 2 | — | 0 |
| `emacs-buffer-builtins--checked-position` | Lisp | 922 | 922 | 2 | — | 0 |
| `emacs-buffer-builtins--position` | Lisp | 922 | 922 | 2 | — | 0 |
| `nelisp--category-standard` | Lisp | 881 | 881 | 1 | — | 0 |
| `emacs-char-table--check-table` | Lisp | 838 | 4,802 | 1 | — | 0 |
| `narrow-to-region` | primitive | 806 | 806 | 1 | 3 | 0 |
| `nelisp--tp-textget` | Lisp | 789 | 789 | 1 | — | 0 |
| `nelisp--gb-count-nl` | runtime primitive | 788 | 788 | 1 | — | 0 |
| `emacs-window--all-leaves` | Lisp | 786 | 2,300 | 1 | — | 786 |
| `nelisp--tp-plist-at` | Lisp | 753 | 753 | 1 | — | 0 |
| `nlre--nat-program-cls` | Lisp | 710 | 2,884,444 | 1 | — | 0 |
| `nelisp-itree--validate` | Lisp | 668 | 668 | 1 | — | 0 |
| `nelisp-casetab--ensure-standard-initialized` | Lisp | 640 | 640 | 1 | — | 0 |
| `text-quoting-style` | primitive | 598 | 598 | 1 | — | 0 |
| `:documentation` | Lisp | 585 | 585 | 1 | — | 0 |
| `nelisp--message-quote-template` | Lisp | 542 | 542 | 1 | — | 0 |
| `nlre--nat-cache-valid-p` | Lisp | 410 | 410 | 1 | — | 0 |
| `nelisp-buffer-text-properties` | Lisp | 340 | 340 | 1 | — | 0 |
| `nelisp--check-number` | Lisp | 317 | 317 | 1 | — | 0 |

</details>
