# CXELisp2 handoff

Corpus: 20,000 deterministic input cases; 20,751 emitted comparison lines.

| Group | Compared | Equal now | Fixed this turn | Left |
|---|---:|---:|---:|---:|
| Reader/printer corpus | 20,751 | 19,720 | 799 (294 byte-code + 505 text-property `princ`) | 1,031 |
| Format row | 1,432 | 1,428 | 59 | 4 `object-intervals` support errors in direct dynamic run |
| Selected prebuilt reader/print/number/time rows | 970 | 970 | 0 | 0 |
| Minimal byte-code `princ` row | 1 | 1 | 1 | 0 |
| Minimal text-property `princ` row | 1 | 1 | 1 | 0 |

Remaining corpus causes: char-table reader support (274), malformed dotted list `(a .)` acceptance (258), bool-vector `#&` dispatch (255), trailing symbol escape at EOF (244). The minimal source cases for the two completed printer fixes are checked by their independent GNU rows.

Next step: fix the 274 char-table lines. The smallest generated read form starts `#^[nil nil syntax-table ...]`; runtime signals `void-function emacs-char-table--raw-set`. Inspect the runtime owner and GNU `read.c`, add a minimal char-table row, then push. The rebuilt cold runtime remains incompatible with the old version-6 dump. Updated anvil commands are in `/tmp/nelisp-cloud/anvil.el/bin` and need `HOME=/tmp/cxelisp2-home`; `valgrind` is still absent.
