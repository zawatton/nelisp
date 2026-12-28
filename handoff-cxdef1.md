# cxdef1 handoff

Compared: 5/11 numbered items. Equal: 3. Fixed: 1 runtime behavior. Left: 7.

Items 1–3 matched the refreshed prebuilt runtime; each has a focused GNU golden and parity row. Item 4 is fixed in `nlre--compile-pattern` and `nlre--posix-class-p`: custom-table upper/lower classes retain a case image in the 20-pattern recency window, and custom-table native class programs decline to the Lisp matcher. The new row checks reuse, eviction after 20 patterns, adjacent class cases, and an invalid-regexp error.

Item 5, `regexp-category-pattern-cache`: reproduced with `\\cX` on buffer `za`; GNU returns `(nil nil)` after adding `z` to category X while runtime returns `(nil 2)`. Inspected GNU `src/search.c:compile_pattern` and NeLisp candidate/match paths. Two fixes tried: retaining category table with compiled AST, and forcing category candidate filtering. Both still returned `(nil 2)` because the string/window matcher path bypasses that filter. No source/test changes retained. Next: trace `nlre--string-match-lisp-1` and its compiled-cache binding; the bug is search candidate semantics, not atom category membership.

Callgrind row means (3 rxscan-lines repeats): before 39,355,527; after loading the current Lisp definition 39,354,542. One-run checks also showed rxsb 2,709,504 → 2,709,278, rxla 3,231 → 3,231, rmj 7,781,443 → 7,766,927, fbcf 902 → 902. Local counts only.
