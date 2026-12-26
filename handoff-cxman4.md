# cxman4 handoff

## Progress

- Inventory: 97 marked manual blocks; 968 definition directives; 960 unique names.
- Compared: 1 parity row, 5 calls covering `make-sparse-keymap`, `define-key`, and `lookup-key`.
- Equal after fixes: 5 call results; differences found: 2; fixed: 2; known differences left in this row: 0.
- Overall unique names exercised: 3 / 960; names not yet exercised: 957. Marked blocks not yet exercised: 96 / 97.
- Completed row: `par-cxman4-keymaps`; GNU golden verified byte-identical from an unrelated directory.

## Next

Extract and run the next safe marked keymap example block. Add normal, edge, and wrong-argument cases for the next documented functions; fix each difference at its owning definition and keep counts current.
