# cxman4 handoff

## Progress

- Inventory: 97 marked blocks; 968 definition directives; 960 unique names.
- Compared: 7 rows / 31 calls over 8 names: `lookup-key`, `define-key`, `make-sparse-keymap`, `make-keymap`, `kbd`, `event-convert-list`, `keymapp`, `keymap-lookup`.
- Equal after fixes: 30 calls; differences found: 7; fixed: 6; left: 1 known representation difference.
- Unique names exercised: 8 / 960; names not yet exercised: 952. Marked blocks still need executable extraction and systematic comparison.
- The `.gnu` golden is byte-identical from an unrelated directory. Focused keymap ERT: 80 passed, 0 unexpected.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints its tagged-vector representation with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime `emacs-char-table` is a tagged vector and falls through the generic vector printer. Correcting this needs char-table serialization design shared by printer and representation. Constructor and arity behavior match through the compatibility definition.

## Next

Add the next documented pure command examples to a chapter row, then extend the extractor to emit runnable forms and continue the census across chapters. Revisit char-table print compatibility as the open design item.
