# CXELisp2 handoff

Corpus: 20,000 deterministic input cases; 20,751 emitted comparison lines.

| Group | Compared | Equal now | Fixed this turn | Left |
|---|---:|---:|---:|---:|
| Reader/printer corpus | 20,751 | 20,507 | 2,138 (294 byte-code `princ` + 258 dotted-list print forms + 274 char-table prints + 505 text-property `princ` + 255 bool-vector lengths + 294 prelude byte-code `princ` + 258 native dot tokens) | 244 |
| Format row | 1,432 | 1,428 | 59 | 4 `object-intervals` support errors in direct dynamic run |
| Selected prebuilt reader/print/number/time rows | 970 | 970 | 0 | 0 |
| Minimal byte-code `princ` row | 1 | 1 | 1 | 0 |
| Minimal text-property `princ` row | 1 | 1 | 1 | 0 |

Remaining corpus cause: trailing symbol escape `foo\` at EOF (244). That native atom scanner group still fails after two changed sentinel designs and rebuilt rows; its test is retained as `test/par-cxelisp2-reader-symbol-escape-eof.el` and logged per the two-failure rule. The native reader now treats a lone dot immediately before `)` as a symbol; the minimized row matches and the complete deterministic corpus is 20,507/20,751 equal after all active fixes. The byte-code, char-table, and bool-vector groups have no remaining differences.

Next step: sweep number printing, mixed arithmetic, and number conversion cases from item 2, beginning with `string-to-number`, `number-to-string`, `logb`, and `ldexp`. The `run-par-dump-rows.py` version-6 dump remains incompatible with the dynamic cold image; direct row runs work. Updated anvil commands are in `/tmp/nelisp-cloud/anvil.el/bin` and need `HOME=/tmp/cxelisp2-home`; `valgrind` is still absent.
