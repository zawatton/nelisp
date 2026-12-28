# cxdef1 handoff

Compared: 11/11 numbered items. Equal: 3. Fixed: 5 runtime behaviors. Left: 3 design items.

Items 1–2 and 6 matched the refreshed prebuilt runtime; items 3–5 and 7 have focused GNU goldens and runtime fixes. Item 4 is fixed in `nlre--compile-pattern` and `nlre--posix-class-p`: custom-table upper/lower classes retain a case image in the 20-pattern recency window, and custom-table native class programs decline to the Lisp matcher. The new row checks reuse, eviction after 20 patterns, adjacent class cases, and an invalid-regexp error.

Item 5, `regexp-category-pattern-cache`: fixed the cached category first map at the compiled-pattern owner. GNU `src/search.c:compile_pattern` reuses entries by regexp/translation/syntax/whitespace/charset, with no category-table key. NeLisp now snapshots the category table per compiled category regexp, uses it only to filter candidate starts, refreshes it after 20 cache entries, and routes category patterns around native routes that lack this cache. Row `par-cxdef1-regexp-category-pattern-cache` covers stale reuse, a fresh adjacent category pattern, negated category, buffer search, and a type error. 58 regexp ERTs pass.

Callgrind row means (3 rxscan-lines repeats): before 39,355,527; after loading the current Lisp definition 39,354,542. One-run checks also showed rxsb 2,709,504 → 2,709,278, rxla 3,231 → 3,231, rmj 7,781,443 → 7,766,927, fbcf 902 → 902. Local counts only.
Item 6, regexp-plain-unibyte-wide-case: the existing wide-case sweep `test/par-rx-case-wide.el` is 1,641/1,641 equal on the refreshed runtime. Added focused GNU parity row `par-cxdef1-regexp-plain-unibyte-wide-case` for wide case image, neighboring literal cases, forward/backward search and wrong-type error. GNU source checked: `src/search.c` plain pattern translation path. Removed the stale defect entry; no tolerance/fuzz rows existed.

Next: item 8, `regexp-size-limit`.

## anvil

Used: `file-read`, `file-create`, `file-delete-lines`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `anvil-golden`, `anvil-rowdiff`/par row runner, ERT distilled. `file-create` with an inline escaped multiline argument produced literal `\\n`; corrected using a temporary file input. Initial `anvil-golden` call targeted the .el and emptied it; restored the test and reran with the .gnu target. No anvil patch yet.
Item 7, case-table-changed-in-place: GNU's `src/casetab.c:set_case_table` installs canonical and equivalence table references on the buffer; GNU Lisp `case-table.el:set-case-syntax-pair` clears table extra slots without replacing those installed references. NeLisp had looked up the freshly derived canon after mutation. Added buffer-local installed canon/eqv snapshots in `lisp/nelisp-stdlib-casetab.el` and made regexp translation read the installed canon. The parity row checks stale result, reinstallation, identity neighbor, and wrong-type error. 58 regexp ERTs pass. Callgrind after change: rxsb 2,709,208; rxla 3,231; rmj 7,775,356; rxscan-lines 39,356,042; fbcf 904. Baselines: 2,955,460; 3,270; 7,850,707; 39,532,738; 1,261 (row iteration counts differ as recorded in the baseline TSV).

Callgrind after item 5: rxsb 2,709,824; rxla 3,231; rmj 7,770,971; rxscan-lines 39,353,377; fbcf 899. Existing baseline rows: 2,955,460; 3,270; 7,850,707; 39,532,738; 1,261. Local counts only.

Item 5 completed after the earlier two attempts: the missing boundary was the native string matcher, which still answered category regexps from native cache despite the Lisp candidate fix. Category patterns now decline both native string matcher routes and use the cached Lisp first-map snapshot. The refreshed-runtime row and GNU golden pass; ERT 58/58 pass. No tolerance or fuzz exception existed.

Anvil notes: the first broad ERT run after item 7 exposed 37/58 failures from an unbound nelisp-casetab--current in isolated loading; adding a bound guard fixed it, and later ERT runs pass. No patch was needed: the initial file-create/golden mistakes were call-site errors, not missing tool behavior.

Item 8, regexp-size-limit: reproduced GNU's `Regular expression too big` on 32,505 repeated ASCII literals (32,504 succeeds). Added `par-cxdef1-regexp-size-limit` and a boundary guard for plain ASCII literals, so the entry example and adjacent limits now match. The full item still needs the design above: patterns with escapes, repetitions, and multibyte text can expand differently in GNU's 32,768-byte compiled buffer.

Next: item 9, `forward-word-unibyte-high-byte`.
Item 9, forward-word-unibyte-high-byte: GNU `src/syntax.c:scan_words` fetches unibyte bytes through its multibyte classifier; high bytes do not become word constituents from the syntax table. NeLisp's Lisp fallback now treats bytes >=128 as nonword only in unibyte buffers. Added `par-cxdef1-forward-word-unibyte-high-byte` for a high-byte separator, backward boundary, ASCII and multibyte neighbors, and an argument type error. Parity passes; forward-word ERT 6/6 passes. Callgrind rows after change: rxsb 2,708,955; rxla 3,231; rmj 7,773,863; rxscan-lines 39,357,501; fbcf 902.

Items 8, 10, and 11 are reproduced and written as design decisions: GNU exact regex bytecode-size preflight, wide class-image semantics, and safe fallback for GNU's undefined wide backward fastmap.
Item 10 reproduced: with case-folding and a custom case table mapping `x` to `か`, `[x]` against unibyte `x` is GNU 0, runtime nil. GNU `execute_charset` tests the translated character against the compiled range table; the design above is needed to keep class-image work off ordinary byte matching.

Item 11 reproduced: under the same wide image, backward regexp search of unibyte `x` returned GNU nil at point 2 and runtime 1. GNU's C fastmap index is out of bounds, so the proposal keeps the native map bounded and uses the Lisp matcher.

Gate follow-up: final gate initially caught the mirrored `set-case-table` in `scripts/nelisp-stdlib-prelude.el` out of sync and three tier callees without pins. Synced the installed canon/eqv snapshots into the prelude and pinned `nlre--category-regexp-p`, `nlre--check-regexp-size`, and `nlre--class-table-snapshot`. After that, ns-gate passed (11,241 checked, 0 findings) and tier-precheck passed (21 checked). The seven cxdef1 comparison rows pass; ERT 64/64 passes. The final aggregate gates are running next.
