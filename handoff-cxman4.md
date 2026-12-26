# cxman4 handoff

## Progress

- Inventory: 97 marked manual blocks; 968 definition directives; 960 unique names.
- Compared: 6 rows / 27 calls over 7 names: `lookup-key`, `define-key`, `make-sparse-keymap`, `make-keymap`, `kbd`, `event-convert-list`, and `keymapp`.
- Equal after fixes: 26 calls; differences found: 6; fixed: 5; left: 1 known representation difference.
- Unique names exercised: 7 / 960; names not yet exercised: 953. Marked blocks fully extracted and executed by a generated harness: 0 / 97.
- `par-cxman4-keymaps.gnu` is byte-identical when GNU runs from an unrelated directory. Focused keymap ERT: 80 passed, 0 unexpected.

## Open difference

`(prin1-to-string (make-keymap))` on GNU begins with `(keymap #^[nil nil keymap ...])`; the runtime prints `(keymap [nil nil nil nil nil nil nil nil])`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. The runtime char table is currently a tagged vector and falls through its generic vector printer. Correcting this needs a char-table serialization design shared by printer and char-table representation; the constructor and wrong-arity behavior already match through the compatibility definition.

## Next

Continue with the next safe keymap manual block and identify/fix the next behavioral difference. Revisit char-table print compatibility as the open design item.
