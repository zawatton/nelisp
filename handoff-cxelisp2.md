# CXELisp2 handoff

Corpus: 20,000 deterministic input cases; 20,751 emitted comparison lines.

| Group | Compared | Equal now | Fixed this turn | Left |
|---|---:|---:|---:|---:|
| Reader/printer corpus | 20,751 | 19,955 | 1,586 (294 byte-code `princ` + 258 dotted-list print forms + 274 char-table prints + 505 text-property `princ` + 255 bool-vector lengths) | 796 |
| Format row | 1,432 | 1,428 | 59 | 4 `object-intervals` support errors in direct dynamic run |
| Selected prebuilt reader/print/number/time rows | 970 | 970 | 0 | 0 |
| Minimal byte-code `princ` row | 1 | 1 | 1 | 0 |
| Minimal text-property `princ` row | 1 | 1 | 1 | 0 |

Remaining corpus causes after the char-table printer adapter: byte-code `princ` (294), dotted-list `.` printing (258), and trailing symbol escape at EOF (244). The runtime char-table constructor and Lisp accessors agree on the 8-slot tagged vector and 256-entry ASCII storage; the prelude printer had assumed its separate 65-slot view. A printer adapter now emits `#^[...]` from the raw slots, matching all 274 char-table cases in the full deterministic corpus. GNU requires bool-vector payload length equality, allowing only its historical extra byte for byte-aligned lengths; the runtime now applies that check. The trailing escape `foo\` remains mismatched after two attempts (native atom scanner error sentinel then EOF token); the minimal test is `test/par-cxelisp2-reader-symbol-escape-eof.el`, and a second build still returned `(ok foo\ 4)`. This group is left open per the two-failure rule.

Next step: fix the 294 byte-code `princ` corpus differences in the actual prelude wrapper. The full corpus direct comparison after loading the updated prelude printer had 19,955/20,751 matching lines and no char-table differences. The `run-par-dump-rows.py` version-6 dump remains incompatible with the dynamic cold image; direct row runs work. Updated anvil commands are in `/tmp/nelisp-cloud/anvil.el/bin` and need `HOME=/tmp/cxelisp2-home`; `valgrind` is still absent.
