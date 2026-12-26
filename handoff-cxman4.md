# cxman4 handoff

## Progress

- Census: 97 marked blocks; 222 result/error/print marks; 211 marks have a candidate Lisp form and 11 are unparsed interactive/output-only marks. 968 definition directives; 960 unique names.
- Compared: 31 rows / 125 calls over 31 names. Equal after fixes: 124 calls; differences found: 26; fixed: 25; left: 1 known representation difference. Fixed `insert-special-event` sleep-event/arity behavior, abbrev table creation/property/definition/query basics, and `current-thread` wrong-arity error data.
- Keymap ERT: 80/80 passed. Command builtins ERT: 27/28 passed; the remaining test reaches EOF while seeking `suppress-keymap` in its shim source. GNU goldens are byte-identical from unrelated directories.
- `manual-examples.py` emits 109 safe candidate calls across 8 chapters; 113 forms are excluded for interaction or unstable host state. GNU and runtime batch sweeps completed in parallel with per-file time limits: 108/109 candidates match; only `make-keymap` printing differs. The emitted scripts are temporary sweep evidence, not stable checked-in golden rows.

## Open difference

`(prin1-to-string (make-keymap))` on GNU uses `#^` char-table syntax; the runtime prints its tagged-vector representation with `[...]`. GNU `src/print.c` has a `PVEC_CHAR_TABLE` printer branch. Runtime char tables are tagged vectors and fall through the generic vector printer. Two printer attempts at `lisp/nelisp-stdlib-prn.el` did not resolve the mismatch and were reverted. Smallest example: `(prin1-to-string (make-keymap))`; GNU begins `(keymap #^[nil nil keymap ...])`, runtime `(keymap #^[nil nil nil ...])` after the attempted special printer. Runtime table subtype/field offsets do not map directly to GNU’s `#^` field layout. Constructor and arity behavior match through the compatibility definition. This needs a char-table serialization design decision.

## Next

Abbrev row: 10/10 rows match GNU with normal, edge, multibyte, nil-expansion, missing-name, property, and wrong-arity cases for `make-abbrev-table`, `abbrev-table-p`, `abbrev-table-get`, `abbrev-table-put`, `define-abbrev`, `abbrev-symbol`, `abbrev-expansion`, `abbrev-get`, and `abbrev-put`; golden is byte-identical from `/tmp`. Two attempts to load all of `nelisp-stdlib-misc.el` into the older dump failed in its hash dependency (`nelisp--hash-pairs`/hash representation); the changed function block loaded and passed independently. Thread rows: 8/8 rows match GNU after reloading changed thread owners; goldens are byte-identical from `/tmp`. `threadp`, `thread-name`, `thread-live-p`, `current-thread`, `make-mutex`, `mutexp`, `mutex-name`, `mutex-lock`, and `mutex-unlock` have normal/edge/wrong-arity coverage. Hook row: 3/3 rows match GNU after reloading the arity wrappers; `add-hook` and `remove-hook` cover insertion/removal, duplicates/missing functions, and wrong arities; golden is byte-identical from `/tmp`. Next: continue remaining `abbrevs` and `threads` definitions, then keymaps/modes. Open design item remains `make-keymap` char-table printing.
