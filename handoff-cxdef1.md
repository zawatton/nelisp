# cxdef1 handoff

Compared: 6/11 numbered items. Equal: 3. Fixed: 2 runtime behaviors. Left: 6.

Items 1–3 matched the refreshed prebuilt runtime; each has a focused GNU golden and parity row. Item 4 is fixed in `nlre--compile-pattern` and `nlre--posix-class-p`: custom-table upper/lower classes retain a case image in the 20-pattern recency window, and custom-table native class programs decline to the Lisp matcher. The new row checks reuse, eviction after 20 patterns, adjacent class cases, and an invalid-regexp error.

Item 5, `regexp-category-pattern-cache`: reproduced with `\\cX` on buffer `za`; GNU returns `(nil nil)` after adding `z` to category X while runtime returns `(nil 2)`. Inspected GNU `src/search.c:compile_pattern` and NeLisp candidate/match paths. Two fixes tried: retaining category table with compiled AST, and forcing category candidate filtering. Both still returned `(nil 2)` because the string/window matcher path bypasses that filter. No source/test changes retained. Next: trace `nlre--string-match-lisp-1` and its compiled-cache binding; the bug is search candidate semantics, not atom category membership.

Callgrind row means (3 rxscan-lines repeats): before 39,355,527; after loading the current Lisp definition 39,354,542. One-run checks also showed rxsb 2,709,504 → 2,709,278, rxla 3,231 → 3,231, rmj 7,781,443 → 7,766,927, fbcf 902 → 902. Local counts only.
Item 6, regexp-plain-unibyte-wide-case: the existing wide-case sweep `test/par-rx-case-wide.el` is 1,641/1,641 equal on the refreshed runtime. Added focused GNU parity row `par-cxdef1-regexp-plain-unibyte-wide-case` for wide case image, neighboring literal cases, forward/backward search and wrong-type error. GNU source checked: `src/search.c` plain pattern translation path. Removed the stale defect entry; no tolerance/fuzz rows existed.

Next: trace item 5's compiled category pattern binding in `nlre--string-match-lisp-1` and fix it. Then item 7, `case-table-changed-in-place`.

## anvil

Used: `file-read`, `file-create`, `file-delete-lines`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `anvil-golden`, `anvil-rowdiff`/par row runner, ERT distilled. `file-create` with an inline escaped multiline argument produced literal `\\n`; corrected using a temporary file input. Initial `anvil-golden` call targeted the .el and emptied it; restored the test and reran with the .gnu target. No anvil patch yet.
