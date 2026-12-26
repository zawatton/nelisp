# cxman4 handoff

## Progress

- Census: 97 marked blocks; 222 result/error/print marks; 211 marks have a candidate Lisp form and 11 are unparsed interactive/output-only marks. 968 definition directives; 960 unique names.
- Compared: 10 rows / 42 calls over 11 names. Equal after fixes: 41 calls; differences found: 11; fixed: 10; left: 1 known representation difference. The commands sweep also found and fixed `insert-special-event` accepting `sleep-event` and its wrong-arity error.
- Keymap ERT: 80/80 passed. Command builtins ERT: 27/28 passed; the remaining test reaches EOF while seeking `suppress-keymap` in its shim source. GNU goldens are byte-identical from unrelated directories.
- `manual-examples.py` now records a candidate form for each parsed mark. Those candidates have not yet been batch-run systematically.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints its tagged-vector representation with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime char tables are tagged vectors and fall through the generic vector printer. Resolving this needs char-table serialization design shared by printer and representation. Constructor and arity behavior match through the compatibility definition.

## Next

Build a bounded runner for extracted forms, skip interactive/window-system cases, and compare the next safe chapter blocks. Continue definition coverage and fixes; revisit char-table print compatibility as the open design item. Safe candidate sweep: 109 forms across 8 chapters; 108 match and the only mismatch is `make-keymap` char-table printing. Two attempted printer fixes did not resolve it; defer and document the layout/design question.
