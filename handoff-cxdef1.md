# cxdef1 handoff

Compared: 4/11 numbered items. Equal: 3. Fixed: 1 runtime behavior. Left: 7.

Items 1–3 matched the refreshed prebuilt runtime; each has a focused GNU golden and parity row. Item 4 is fixed in `nlre--compile-pattern` and `nlre--posix-class-p`: custom-table upper/lower classes retain a case image in the 20-pattern recency window, and custom-table native class programs decline to the Lisp matcher. The new row checks reuse, eviction after 20 patterns, adjacent class cases, and an invalid-regexp error.

Next: item 5, `regexp-category-pattern-cache`; reproduce `\cX` after `modify-category-entry`, inspect GNU `src/search.c:compile_pattern`, then fix at the category pattern cache owner.

Callgrind row means (3 rxscan-lines repeats): before 39,355,527; after loading the current Lisp definition 39,354,542. One-run checks also showed rxsb 2,709,504 → 2,709,278, rxla 3,231 → 3,231, rmj 7,781,443 → 7,766,927, fbcf 902 → 902. Local counts only.
