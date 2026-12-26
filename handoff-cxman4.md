# cxman4 handoff

## Progress

- Inventory: 97 marked blocks; 968 definition directives; 960 unique names.
- Compared: 7 parity rows / 31 calls over 8 names: `lookup-key`, `define-key`, `make-sparse-keymap`, `make-keymap`, `kbd`, `event-convert-list`, `keymapp`, `keymap-lookup`.
- Equal after fixes: 30 calls; differences found: 7; fixed: 6; left: 1 known representation difference.
- Unique names exercised: 8 / 960; names not yet exercised: 952. The extractor inventories marked blocks but does not yet split them into runnable forms; batch comparison of all 97 blocks remains undone.
- The `.gnu` golden is byte-identical from an unrelated directory. Focused keymap ERT: 80 passed, 0 unexpected.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints a tagged vector with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime `emacs-char-table` is a tagged vector and the generic printer does not emit that syntax. Fixing this needs a char-table serialization design shared by printer and representation. Constructor and arity behavior match through the compatibility definition.

## Next

Extend `manual-examples.py` to split marked blocks into executable forms and run each eligible file in isolated GNU/runtime processes. Continue the definition census and fixes across the next chapters; revisit char-table printing as the open design item.
