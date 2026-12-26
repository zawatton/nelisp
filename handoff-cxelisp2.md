# CXELisp2 handoff

Corpus: 20,000 deterministic input cases; 20,751 emitted comparison lines.

| Group | Compared | Equal now | Fixed this turn | Left |
|---|---:|---:|---:|---:|
| Reader/printer corpus | 20,751 | 20,249 | 1,880 (294 byte-code `princ` + 258 dotted-list print forms + 274 char-table prints + 505 text-property `princ` + 255 bool-vector lengths + 294 prelude byte-code `princ`) | 502 |
| Format row | 1,432 | 1,428 | 59 | 4 `object-intervals` support errors in direct dynamic run |
| Selected prebuilt reader/print/number/time rows | 970 | 970 | 0 | 0 |
| Minimal byte-code `princ` row | 1 | 1 | 1 | 0 |
| Minimal text-property `princ` row | 1 | 1 | 1 | 0 |

Remaining corpus causes: dotted-list input `(a .)` (258) and trailing symbol escape `foo\` at EOF (244). The prelude `princ` wrapper now unwraps byte-code code strings and strips string properties; the byte-code and text-property minimal rows match GNU, and the full deterministic corpus has 20,249/20,751 matching lines after loading the updated prelude. Char-table output is also fixed across its 274 rows. The trailing escape remains mismatched after two attempts; this group is written down per the two-failure rule.

Next step: change the native reader to treat a lone dot immediately before `)` as a symbol. The `lisp/nelisp-stdlib-reader.el` compatibility parser handles the minimal case, but the runtime native parser still reports invalid syntax; update its lexer owner and rebuild. The `run-par-dump-rows.py` version-6 dump remains incompatible with the dynamic cold image; direct row runs work. Updated anvil commands are in `/tmp/nelisp-cloud/anvil.el/bin` and need `HOME=/tmp/cxelisp2-home`; `valgrind` is still absent.
