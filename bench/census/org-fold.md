# Org folding on r122

The shared fixture has 300 top-level sections, 142,820 ASCII characters
and a file-local STARTUP overview directive. The visit row warms Org
dependencies, kills the buffer and measures a fresh find-file. The cycle
row starts in that file and runs overview, contents and show-all.

GNU Emacs 31.1 under -Q and NeLisp 203a1d2e6 both select overlays.
The table shows calls / characters from temporary function wrappers on
the measured operations. Characters are the sum of absolute range lengths
or search distances, including the remaining bound for unsuccessful
forward regexp searches. These distances can overlap. They measure
logical spans, not how many characters the engine examined internally.

| Function | Visit GNU | Visit NeLisp | Cycle GNU | Cycle NeLisp |
|---|---:|---:|---:|---:|
| org-fold-core-region | 301 / 138602 | 301 / 138602 | 606 / 705665 | 606 / 705665 |
| next-single-char-property-change | 602 / 277204 | 602 / 277204 | 2413 / 1411330 | 2413 / 1411330 |
| get-char-property | 602 / 602 | 602 / 602 | 2413 / 2413 | 2413 / 2413 |
| make-overlay | 300 / 138601 | 300 / 138601 | 600 / 277202 | 600 / 277202 |
| remove-overlays | 602 / 277204 | 602 / 277204 | 1212 / 1411330 | 1212 / 1411330 |
| line-end-position | 601 / 4235 | 601 / 4235 | 1199 / 8397 | 1199 / 8397 |
| re-search-forward | 331 / 3571740 | 317 / 1856726 | 309 / 714188 | 309 / 714188 |
| re-search-backward | 0 / 0 | 1 / 3000 | 301 / 142800 | 301 / 142800 |

Neither default run called put-text-property or remove-text-properties
inside folds. No calls were observed to text-property-search-forward or
-backward, outline-next-heading, outline-previous-heading,
outline-back-to-heading, outline-next-visible-heading, outline-end-of-subtree,
outline-up-heading or outline-forward/backward-same-level.

Setting org-fold-core-style to text-properties before loading Org kept the
same fold and next-single-char-property-change counts and spans. Both
runtimes then produced these counts.

| Function | Visit | Cycle |
|---|---:|---:|
| put-text-property in folds | 900 / 415803 | 1800 / 831606 |
| remove-text-properties in folds | 1 / 1 | 6 / 428463 |
| next-single-property-change | 301 / 138602 | 1502 / 693004 |
| get-text-property | 1505 / 1505 | 6919 / 6919 |

The default cycle profile showed repeated point lookups and boundary
searches through the same overlay tree. For text without intervals the
forward scan can decide a gap or a lone covering overlay in one ordered
walk. Competing values still use the priority-aware lookup.

The red control inserted 20,000 get-char-property calls immediately after
starting each Callgrind window in temporary fixture copies. Against
1,275,146,604 Ir for ogc and 584,182,663 for ofv, the controls measured
1,669,760,222 and 767,845,680 respectively. Both fail the strict drop test.
