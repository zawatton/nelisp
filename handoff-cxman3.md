# cxman3 handoff

## Progress

- Census: 74 result-bearing manual examples and 693 documented definition forms across buffers, positions, markers, text, nonascii, searching, syntax, and parsing.
- Executable result groups compared: 3; equal: 2; different: 1; fixed: 1; known differences left in the sampled groups: 0.
- Global status: 74 manual examples and 693 definitions remain to compare/exercise; this is not a completed manual pass.

## Finished

- `char-before`: the fallback implementation let arithmetic raise `wrong-type-argument` with predicate `number-or-marker-p` for a string position. GNU `editfns.c` validates POS with `fix_position`, producing predicate `integer-or-marker-p`. Added the explicit type check in `files-standalone-buffer.el` and covered integer boundaries, multibyte text, marker positions, narrowed buffers, and wrong arguments in `test/par-cxman3-text.el`.
- `par-cxman3-text` now matches all 3 output groups under the selfgate runner.

## Next

- Continue manual examples with the next chapter group, then add and run normal, edge, and wrong-argument cases for documented names. Keep ranking differences by likely use in real Lisp.
