# cxman1 handoff

## Counts

- Texinfo census: 333 documented entries and 532 marked examples extracted.
- Marked non-window forms compared in GNU and runtime: 529 / 529; raw exact matches after loading current owner definitions: 492; source fixes: 1 (`format-message`); raw mismatches left: 37, including printer-only, machine-specific, random, and missing-context rows still to classify.
- Generated behavior rows compared: 118; equal: 118; fixed: 0; left: not yet fully enumerated by documented name.
- Documented callable entries: 321. Exact call coverage is being computed against the test file.
- `hash-table-contains-p` was absent from the old prebuilt runtime but exists in `scripts/nelisp-stdlib-prelude.el`; source-loaded comparison rows match GNU. No owner implementation change was needed.
- `delq` was also stale in the prebuilt binary, while the current prelude source matches GNU. Added a 3-row minimal comparison and 2 ERT tests; both pass when the owner definition is loaded.

## Latest sweep

- Per chapter raw matches: objects 48/53, numbers 63/63, strings 72/74 after the `format-message` fix, lists 142/143 after loading the current `delq` owner, sequences 161/168 after loading the current `seq-group-by` owner, records 3/3, symbols 3/25 (symbol rows are affected by embedded function-printer newlines and incomplete example setup).
- Initial concrete differences: `eq` and `memq` on equal-valued floats; destructive `delq` mutation; `format-message` buffer rendering; missing `cl-digit-char-p`; `seq-group-by` ordering; thread/mutex/condition-variable print forms. `system-name` and `seq-random-elt` rows need environment/random normalization; context-dependent symbol rows need setup extraction.

## Next step

Next classify `eq`/`memq` float identity at the runtime primitive owner. Minimal evidence: distinct `3.0` objects from `float`, `read`, and `string-to-number` compare nil in GNU and t in the runtime; same-variable identity remains t in both. `sxhash-eq` also collapses distinct equal-valued floats in the runtime, so a source-only shim cannot recover object identity. `delq` and `seq-group-by` source already match GNU when loaded; their stale-prebuilt rows have 3 / 3 comparison passes each and both ERT suites pass 2 / 2. `format-message` buffer `%s` now passes 5 / 5 and ERT 3 / 3.
