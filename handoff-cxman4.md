# cxman4 handoff

## Progress

- Inventory: 97 marked manual blocks; 968 definition directives; 960 unique names.
- Compared: 2 parity rows containing 12 calls over `make-sparse-keymap`, `define-key`, and `lookup-key`.
- Equal after fixes: 12 calls; differences found: 4; fixed: 4; known differences left in these rows: 0.
- Overall unique names exercised: 3 / 960; names not yet exercised: 957. Manual blocks still not exercised: 96 / 97.
- Row `par-cxman4-keymaps` matches GNU; its `.gnu` is byte-identical from an unrelated directory. Focused keymap ERT: 80 passed, 0 unexpected.

## Next

Extract and run the next safe marked keymap example block. Continue normal, edge, and wrong-argument coverage for additional documented keymap names, fixing differences at their owning definitions.
