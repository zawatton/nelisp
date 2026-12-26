# cxman4 handoff

## Progress

- Inventory: 97 marked blocks; 968 definition directives; 960 unique names.
- Compared: 9 rows / 39 calls over 10 names. Keymap rows: 31 calls; commands event rows: 8 calls.
- Equal after fixes: 38 calls; differences found: 9; fixed: 8; left: 1 known representation difference.
- The 10 exercised names are `lookup-key`, `define-key`, `make-sparse-keymap`, `make-keymap`, `kbd`, `event-convert-list`, `keymapp`, `keymap-lookup`, `event-modifiers`, and `event-basic-type`. 950 names remain unexercised.
- GNU goldens are byte-identical from unrelated directories. Keymap ERT: 80/80 passed. Command builtins ERT: 27/28 passed; the remaining test fails while searching for `suppress-keymap` in its shim source (EOF). Initial load-path attempts also missed `nelisp-text-buffer`; `src/` fixed that dependency.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints its tagged-vector representation with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime char tables are tagged vectors and fall through its generic vector printer. Resolving this needs char-table serialization design shared by printer and representation. Constructor and arity behavior match through the compatibility definition.

## Next

Finish the marked-form extractor and run safe forms in isolated GNU/runtime processes. Continue the function census and fixes across the remaining chapters; revisit char-table print compatibility as the open design item.
