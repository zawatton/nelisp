# cxman4 handoff

## Progress

- Census: 97 marked blocks; 222 result/error/print marks; 211 marks have a candidate Lisp form and 11 are unparsed interactive/output-only marks. 968 definition directives; 960 unique names.
- Compared: 17 rows / 70 calls over 19 names. Equal after fixes: 69 calls; differences found: 16; fixed: 15; left: 1 known representation difference. Fixed `insert-special-event` sleep-event/arity behavior, basic abbrev-table creation/predicate/get/put, and `current-thread` wrong-arity error data.
- Keymap ERT: 80/80 passed. Command builtins ERT: 27/28 passed; the remaining test reaches EOF while seeking `suppress-keymap` in its shim source. GNU goldens are byte-identical from unrelated directories.
- `manual-examples.py` emits 109 safe candidate calls across 8 chapters; 113 forms are excluded for interaction or unstable host state. GNU and runtime batch sweeps completed in parallel with per-file time limits: 108/109 candidates match; only `make-keymap` printing differs. The emitted scripts are temporary sweep evidence, not stable checked-in golden rows.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints its tagged-vector representation with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime char tables are tagged vectors and fall through the generic vector printer. Two printer attempts at `lisp/nelisp-stdlib-prn.el` did not resolve the mismatch and were reverted. Smallest example: `(prin1-to-string (make-keymap))`; GNU begins `(keymap #^[nil nil keymap ...])`, runtime `(keymap #^[nil nil nil ...])` after the attempted special printer. Runtime table subtype/field offsets do not map directly to GNU’s `#^` field layout. Constructor and arity behavior match through the compatibility definition. This needs a char-table serialization design decision.

## Next

Abbrev table row: 4/4 rows match GNU, including normal, edge, and wrong-arity calls for `make-abbrev-table`, `abbrev-table-p`, `abbrev-table-get`, and `abbrev-table-put`; GNU golden is byte-identical from `/tmp`. Two attempts to load all of `nelisp-stdlib-misc.el` into the older dump failed in its hash dependency (`nelisp--hash-pairs`); the changed function block loaded and passed independently. Thread row: 3/3 rows match GNU after reloading the changed `current-thread` owner; its golden is byte-identical from `/tmp`. `threadp`, `thread-name`, `thread-live-p`, and `current-thread` each have normal/edge/wrong-arity coverage. Next: continue remaining `abbrevs` and `threads` definitions, then modes/keymaps. Open design item remains `make-keymap` char-table printing.
