# CXELisp2 handoff

Corpus: 20,000 deterministic input cases; 20,751 emitted comparison lines.

| Group | Compared | Equal now | Fixed this turn | Left |
|---|---:|---:|---:|---:|
| Reader/printer corpus | 20,751 | 20,233 | 1,312 (294 byte-code + 505 text-property `princ` + 258 dotted-list tokens + 255 bool-vector lengths) | 518 |
| Format row | 1,432 | 1,428 | 59 | 4 `object-intervals` support errors in direct dynamic run |
| Selected prebuilt reader/print/number/time rows | 970 | 970 | 0 | 0 |
| Minimal byte-code `princ` row | 1 | 1 | 1 | 0 |
| Minimal text-property `princ` row | 1 | 1 | 1 | 0 |

Remaining corpus causes: char-table reader/printer representation (274), trailing symbol escape at EOF (244). The minimized dotted-list row confirms GNU reads `(a .)` as a list containing the symbol `.`. The reader constructs the char-table tag but its own char-table accessors reject the constructed object; the output stays an 8-slot vector. This needs a representation decision before the group can be fixed. GNU requires bool-vector payload length equality, allowing only its historical extra byte for byte-aligned lengths; the runtime now applies that check. The trailing escape `foo\` remains mismatched after two attempts (native atom scanner error sentinel then EOF token); the minimal test is `test/par-cxelisp2-reader-symbol-escape-eof.el`, and a second build still returned `(ok foo\ 4)`. This group is left open per the two-failure rule.

Next step: resolve the char-table constructor/accessor representation. The full standalone dynamic build completed for both native reader edits, and the minimal bool-vector row passes. Its cold image is not the version-6 `build/nemacs-runtime.dump` accepted by `run-par-dump-rows.py`, so use direct row runs or regenerate the matching dump before that harness. Updated anvil commands are in `/tmp/nelisp-cloud/anvil.el/bin` and need `HOME=/tmp/cxelisp2-home`; `valgrind` is still absent.
