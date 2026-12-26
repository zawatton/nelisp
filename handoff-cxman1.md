# cxman1 handoff

## Counts

- Texinfo census: 333 documented entries and 532 marked examples extracted.
- Marked non-window forms compared in GNU and runtime: 529 / 529; raw exact matches after loading current owner definitions: 491; source fixes: 1 (`format-message`); raw mismatches left: 38, including printer-only, machine-specific, random, and missing-context rows still to classify.
- Generated behavior rows compared: 118; equal: 118; fixed: 0; left: not yet fully enumerated by documented name.
- Documented callable entries: 321. Exact call coverage is being computed against the test file.
- `hash-table-contains-p` was absent from the old prebuilt runtime but exists in `scripts/nelisp-stdlib-prelude.el`; source-loaded comparison rows match GNU. No owner implementation change was needed.
- `delq` was also stale in the prebuilt binary, while the current prelude source matches GNU. Added a 3-row minimal comparison and 2 ERT tests; both pass when the owner definition is loaded.

## Latest sweep

- Per chapter raw matches: objects 48/53, numbers 63/63, strings 72/74 after the `format-message` fix, lists 142/143 after loading the current `delq` owner, sequences 160/168, records 3/3, symbols 3/25 (symbol rows are affected by embedded function-printer newlines and incomplete example setup).
- Initial concrete differences: `eq` and `memq` on equal-valued floats; destructive `delq` mutation; `format-message` buffer rendering; missing `cl-digit-char-p`; `seq-group-by` ordering; thread/mutex/condition-variable print forms. `system-name` and `seq-random-elt` rows need environment/random normalization; context-dependent symbol rows need setup extraction.

## Next step

Next classify `eq`/`memq` float identity at the runtime primitive owner. Minimal evidence: `(eq (float 3) (float 3))` and `(memq 1.2 '(1.1 1.2 1.3))` return nil in GNU, t and the matching tail list in the prebuilt runtime; `sxhash-eq` also collapses the two equal floats. `delq` source already matches GNU when loaded; its raw mismatch is stale-prebuilt behavior. `format-message` now converts buffer arguments only for `%s`; its new comparison row passes 5 / 5 and ERT passes 3 / 3.
