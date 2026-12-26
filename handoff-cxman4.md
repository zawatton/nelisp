# cxman4 handoff

## Progress

- Census: 97 marked blocks; 222 result/error/print marks; 211 marks have a candidate Lisp form and 11 are unparsed interactive/output-only marks. 968 definition directives; 960 unique names.
- Compared: 10 rows / 42 calls over 11 names. Equal after fixes: 41 calls; differences found: 11; fixed: 10; left: 1 known representation difference. The commands sweep also found and fixed `insert-special-event` accepting `sleep-event` and its wrong-arity error.
- Keymap ERT: 80/80 passed. Command builtins ERT: 27/28 passed; the remaining test reaches EOF while seeking `suppress-keymap` in its shim source. GNU goldens are byte-identical from unrelated directories.
- `manual-examples.py` emits 109 safe candidate calls across 8 chapters; 113 forms are excluded for interaction or unstable host state. GNU and runtime batch sweeps completed in parallel with per-file time limits: 108/109 candidates match; only `make-keymap` printing differs. The emitted scripts are temporary sweep evidence, not stable checked-in golden rows.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints its tagged-vector representation with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime char tables are tagged vectors and fall through the generic vector printer. Two printer attempts at `lisp/nelisp-stdlib-prn.el` did not resolve the mismatch and were reverted. Smallest example: `(prin1-to-string (make-keymap))`; GNU begins `(keymap #^[nil nil keymap ...])`, runtime `(keymap #^[nil nil nil ...])` after the attempted special printer. Runtime table subtype/field offsets do not map directly to GNU’s `#^` field layout. Constructor and arity behavior match through the compatibility definition. This needs a char-table serialization design decision.

## Next

Next: increase coverage with dedicated calls for the remaining documented definitions and compare focused rows by chapter. Open design item is the `make-keymap` `#^` serialization mismatch. Continue safe fixed-output manual blocks, then prioritize likely ordinary Lisp call patterns.
