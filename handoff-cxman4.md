# cxman4 handoff

## Progress

- Census: 97 marked blocks; 222 result/error/print marks; 211 marks have a candidate Lisp form and 11 are unparsed interactive/output-only marks. 968 definition directives; 960 unique names.
- Compared: 11 rows / 46 calls over 16 names. Equal after fixes: 45 calls; differences found: 15; fixed: 14; left: 1 known representation difference. Fixed `insert-special-event` sleep-event/arity behavior and added basic abbrev-table creation, predicate, get, and put support.
- Keymap ERT: 80/80 passed. Command builtins ERT: 27/28 passed; the remaining test reaches EOF while seeking `suppress-keymap` in its shim source. GNU goldens are byte-identical from unrelated directories.
- `manual-examples.py` emits 109 safe candidate calls across 8 chapters; 113 forms are excluded for interaction or unstable host state. GNU and runtime batch sweeps completed in parallel with per-file time limits: 108/109 candidates match; only `make-keymap` printing differs. The emitted scripts are temporary sweep evidence, not stable checked-in golden rows.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints its tagged-vector representation with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime char tables are tagged vectors and fall through the generic vector printer. Two printer attempts at `lisp/nelisp-stdlib-prn.el` did not resolve the mismatch and were reverted. Smallest example: `(prin1-to-string (make-keymap))`; GNU begins `(keymap #^[nil nil keymap ...])`, runtime `(keymap #^[nil nil nil ...])` after the attempted special printer. Runtime table subtype/field offsets do not map directly to GNU’s `#^` field layout. Constructor and arity behavior match through the compatibility definition. This needs a char-table serialization design decision.

## Next

Abbrev table row: 4/4 rows match GNU, including normal, edge, and wrong-arity calls for `make-abbrev-table`, `abbrev-table-p`, `abbrev-table-get`, and `abbrev-table-put`; GNU golden is byte-identical from `/tmp`. Two attempts to load all of `nelisp-stdlib-misc.el` into the older dump failed in its hash dependency (`nelisp--hash-pairs`); the changed function block loaded and passed independently. Next: continue definition coverage in `abbrevs` and `threads`, then modes/keymaps. Open design item remains `make-keymap` char-table printing.
