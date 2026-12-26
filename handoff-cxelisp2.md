# CXELisp2 handoff

Corpus: 20,000 deterministic input cases; 20,751 emitted comparison lines.

| Group | Compared | Equal in previous image | Fixed | Left after source overlay |
|---|---:|---:|---:|---:|
| Reader/printer corpus | 20,751 | 19,426 | 294 byte-code `princ` lines | 1,536 |
| Format row | 1,432 | 1,373 | 59 | 0 format conversions; 4 `object-intervals` support errors in direct dynamic run |
| Selected prebuilt reader/print/number/time rows | 970 | 970 | 0 | 0 |
| Minimal byte-code `princ` row | 1 | 0 | 1 | 0 |

The source overlay also exposes 505 text-property `princ` differences because the Lisp `princ` string path preserves properties. Current corpus causes: text-property `princ` output (505), char-table reader support (274), malformed dotted list `(a .)` acceptance (258), bool-vector `#&` dispatch (255), trailing symbol escape at EOF (244). Their total is 1,536.

Next step: fix the 505 text-property output lines in `princ` and add a minimal row from `#("text" 0 4 (face bold))`. The byte-code row uses `#[(x) "\\bT\\207" [x] 1]`; its direct cold-runtime output now matches GNU. The rebuilt cold runtime remains incompatible with the old version-6 dump. Updated anvil commands are in `/tmp/nelisp-cloud/anvil.el/bin` and need `HOME=/tmp/cxelisp2-home`; `valgrind` is still absent.
