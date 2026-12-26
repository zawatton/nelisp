# cxman3 handoff

## Latest checkpoint (2026-06-09)

- 236 `par-cxman3-*` rows were run in GNU and NeLisp; all 236 matched. That includes the five rows added in this continuation: inserted-region decode, find/set auto-coding, yank-pop, and fill-region. The latest full parallel sweep included all 236 rows. The two transient failures in its first pass were due to omitted source loads for `emacs-cc-coding-1.el` and `emacs-cc-coding-2.el`; adding those mappings yielded 236/236.
- The extractor reports 74 marked manual blocks and 150 result marks. 68 blocks matched; the remaining six require tree-sitter setup (five) or the manual's buffer-list session state (one). 81 difference groups have been fixed historically; 0 differences remain among the 236 current comparison rows.
- Three-call coverage is 411/541 documented callable definitions. The 130 uncovered names are: 75 tree-sitter API names (GNU Emacs 31.1 here has no `treesit` feature), 35 text names requiring window/mouse UI or optional zlib/GnuTLS/SQLite/libxml support, 10 non-ASCII coding prompts or terminal/keyboard APIs, five window-motion names, two buffer/window UI names, two syntax-description commands, and `re--describe-compiled`.
- Decision needed to finish full definition coverage: whether this task's target is the features compiled into the provided GNU Emacs 31.1 and the explicit headless scope, or whether to provision feature-enabled GNU builds plus an interactive/window system. Until that is settled, optional-module and UI functions cannot have portable GNU-derived expectations. No expected output was invented for them.
- Final checks: `unsafe-inventory`, `lisp-byte-compile`, `emacs-compat`, `reader-surface-audit`, and `native-inventory` pass; ERT ran 0 tests in the five new row files; focused `buffer-local-variables` passes. `ns-gate`/`ns-inventory` and preflight fail on 18 unpinned namespace collisions and 10 paren-check findings in `emacs-buffer-builtins.el`, `emacs-cc-editfns-2.el`, `emacs-subr-extras.el`, and `files-standalone-buffer.el` (the `emacs-cc-census-buffer-w101.el` wrapper issue was cleaned up). Do not raise the collision baseline without choosing canonical owners. Tier-precheck passes after adding 15 baked pins. Full portability replay of every historical `.gnu` file remains unchecked; the 37-row historical check and all continuation rows were generated from `/tmp` under `LC_ALL=C.UTF-8 TZ=UTC`.
- Anvil: `defs-search`, `defs-signature`, `file-read`, `file-replace-string`, `nested-defun-read`, and `ert-run-distilled` helped. `nested-parens-check` said `emacs-buffer-builtins.el` was balanced even though `make parens-check` found a grouping error; the gate is authoritative. Useful future additions: row-runner source-load mappings in test metadata, a compact all-row portability replay, and a focused Anvil wrapper around `parens-check` diagnostics.
- Final next step: resolve the feature-scope decision, then fix the namespace/parens gate findings or document a justified baseline change; replay all historical GNU outputs before claiming completion.

## Progress

- Census extractor: 74 marked `@example`/`@lisp` forms and 693 documented definitions across the eight requested chapters.
- Current inventory: 236 `par-cxman3-*` rows. The latest dynamic sweep was 228/228 equal; locale-info, find-operation-coding-system, shift-selection, decode-coding-inserted-region, find-auto-coding, set-auto-coding, yank-pop, and fill-region each match in focused rows. No differences remain in those focused rows. The textsec adapter reads script values with `char-table-range` rather than `elt`; locale-info and find-operation-coding-system now report GNU's wrong-arity data through coding owners. Recent rows cover buffer-hash, tab indentation, primitive-undo, sort-subr, self-insert, sentence-end, perform-replace, rigid code indentation, track-changes, locale info, shift-selection, inserted-region decoding, automatic coding lookup/selection, kill-ring cycling, and fill-region. `narrow-to-page` also matches after its native conversion declines to the Lisp wrapper.
- GNU portability: the 37 rows added since the baseline reproduce byte-for-byte from `/tmp` with `LC_ALL=C.UTF-8 TZ=UTC`.
- The rows mention 407 of 541 callable or command definitions; three-call coverage for all names remains incomplete. All 74 manual blocks (150 result marks) were run in GNU and NeLisp; 68 blocks matched. Six manual blocks remain: five tree-sitter grammar/node setups and one buffer-list block tied to manual session state.
- Difference groups fixed to date: 81. `get-byte` now matches: its Lisp owner had the string branch reversed and now validates and reads the supplied string correctly. `get-pos-property`, coding-priority, undo-boundary, buffer-hash, secure-hash-algorithms, textsec script-table access, locale-info, and find-operation-coding-system arity now match GNU behavior. `narrow-to-page` also matches after declining native conversion. Earlier native refresh/fset attempts were superseded by the owner fixes.
- Window-system-dependent commands are excluded. Tree-sitter examples that need a grammar or node setup remain uncovered.
- The full dynamic build and dump bake succeed after the early `apply-partially` fallback. The row sweep must use `target/nelisp-dynamic` with that dump; the older `target/nelisp` rejects the dynamic image. `compall-gen` previously reported no record for `get-pos-property`; that refresh path is no longer needed for the fix.
- Next: continue three-call coverage across the remaining callable names, then run the extracted manual examples independently where setup permits. Before the final push, run touched-file ERT, the required make gates, `tools/ai/preflight.sh`, and tier-precheck.

## Finished

- Added position calls for `previous-line`, newline editing, direct multibyte helpers `string-as-multibyte` and `max-char`, byte-access behavior for `get-byte`, charset query/priority coverage, `posix-search-backward`, `encode-char`, and `decode-char`. Wrong-arity search data was corrected by explicit `&rest` validation; decode-char’s owner helper now matches GNU’s generic invalid code-point error and accepts integral floats. The prebuilt runtime had an older `newline` implementation with different negative-count error text; loading the base `emacs-edit-builtins.el` definition makes all three row results match GNU.

- Added focused calls for `next-line` covering forward and backward movement, line-boundary behavior, and invalid argument types; GNU and runtime agree.

- `char-before`: the fallback implementation now reports GNU's `integer-or-marker-p` data for wrong types, respects narrowed point bounds, and indexes the accessible substring relative to `point-min`. The original fallback used `number-or-marker-p` and could return text outside a narrowing. Covered integer boundaries, multibyte text, markers, narrowing, and wrong arguments in `test/par-cxman3-text.el`.
- `par-cxman3-text` now matches all 3 output groups under the selfgate runner.
- Buffer size, point bounds, substring values, reversed bounds, wrong argument data, multibyte text, and narrowing match in 2 output groups (`par-cxman3-buffer`). `par-cxman3-buffer-state` now checks gap position, byte-based gap size, and `not-modified`; all GNU and runtime calls match.
- Forward/backward search, not-found behavior, invalid regexp type/count, multibyte text, and narrowing match in 2 more groups (`par-cxman3-search`).
- `syntax-ppss` nesting, comment state, buffer boundaries, wrong position type, and narrowing match in 2 groups (`par-cxman3-syntax`).
- Marker insertion types, movement on insertion, detaching, and wrong marker type match in 2 groups (`par-cxman3-markers`).
- Multibyte/unibyte string conversion, byte counts, character counts, widths, and wrong argument data match in 2 groups (`par-cxman3-nonascii`).
- `parse-partial-sexp` list structure, nested depth, comments, invalid start type, and narrowing match in 2 groups (`par-cxman3-parse`).
- `forward-char` / `backward-char` normal motion, negative counts, buffer boundary signals, and invalid count data match in 2 groups (`par-cxman3-motion`) after adding a standalone-only fixnum check wrapper around the existing primitives. Loading the source is required to test this against the prebuilt older runtime.
- Nine point/line predicates and accessors had a shared wrong-arity data mismatch (`#<subr NAME>` instead of `NAME`). A standalone wrapper now normalizes it to GNU's symbol-based data; `par-cxman3-basic-positions` matches in 9 output groups with the owner source loaded.
- Buffer lookup/creation, name, liveness, kill, and invalid lookup argument match in 2 groups (`par-cxman3-buffer-list`).
- Character syntax, syntax-class decoding, syntax descriptor parsing, and wrong argument data match in 1 group (`par-cxman3-syntax-codes`).
- Delete/insert-before-markers, marker positions, wrong edit arguments, and narrowed-boundary errors match in 3 groups (`par-cxman3-text-edit`).
- Regexp match captures, match bounds, missing groups, wrong group types, and narrowed searches match in 2 groups (`par-cxman3-regexp`).
- Text properties at multibyte positions, property changes, removal, and invalid positions match in 2 groups (`par-cxman3-text-properties`).
- Mark position, mark marker/buffer, active state, wrong mark arity, and invalid set-mark position match in 1 group (`par-cxman3-mark`).
- Narrowing status/bounds, multibyte region contents, invalid region arguments, `widen`, and `save-restriction` restoration match in 2 groups (`par-cxman3-narrowing`).
- `buffer-string` wrong-arity data now uses its symbol name through the standalone arity wrapper, preserving the fallback definition shape. Its normal, empty, and invalid-arity cases pass when the wrapper is loaded. `delete-and-extract-region` normal, empty, and invalid-position cases match in 2 groups.
- `insert-char` repeats multibyte characters, handles zero count, rejects non-integer count data, and preserves point in 3 groups (`par-cxman3-insert-char`).
- Current-buffer identity, set-buffer return/selection, invalid buffer type, and current-buffer arity match in 1 group (`par-cxman3-current-buffer`).
- Modified-state transitions, character/text ticks, clearing the modified flag, and invalid arguments match in 1 group (`par-cxman3-modified`).
- Base and indirect buffer relationships, creation, and invalid buffer type match in 1 group (`par-cxman3-indirect-buffer`).
- Buffer-local creation, local value access, local-variable removal, and invalid variable arguments match in 2 groups (`par-cxman3-buffer-local`).
- `goto-char` integer/marker movement, point marker positions, multibyte positions, wrong types, and narrowed bounds match in 1 expanded group (`par-cxman3-goto-char`).
- `forward-line` positive/negative counts, remaining-line return values, invalid count data, narrowed movement, and symbol-based arity data match in 1 expanded group (`par-cxman3-forward-line`).
- `replace-match` multibyte capture replacement, wrong types, wrong subexpression arity, and symbol-based wrong-arity data match in 1 group (`par-cxman3-replace-match`).
- `current-column` had the same primitive-identity arity mismatch; it is included in the standalone normalization list. Tab stops, multibyte width, forced movement, and bad arguments match in 2 groups (`par-cxman3-column`).
- `line-number-at-pos` absolute/relative numbering, marker positions, narrowing, and invalid position data match in 2 groups (`par-cxman3-line-number`).
- `skip-chars-forward` / `skip-chars-backward` return values, multibyte movement, invalid pattern types, and narrowed limits match in 2 groups (`par-cxman3-skip-chars`).
- `scan-sexps` nested/reverse movement, malformed input signals, forward-sexp boundary behavior, and invalid positions match in 2 groups (`par-cxman3-sexp-scan`).
- Buffer-name generation with collisions, alternate base, cleanup, and invalid name type match in 2 groups (`par-cxman3-buffer-name`).
- Character-table setup, multibyte indexing, unset values, and out-of-range access match in 1 group (`par-cxman3-char-table`).
- `string-match`, `string-match-p`, `looking-at`, and `looking-back` capture state, start positions, failures, and wrong types match in 2 groups (`par-cxman3-string-match`).
- Byte/character position conversion in multibyte and unibyte buffers, invalid byte positions, and wrong position types match in 2 groups (`par-cxman3-byte-position`).
- `scan-lists` forward/reverse nesting, malformed syntax signals, and invalid start/count arguments match in 2 groups (`par-cxman3-scan-lists`).
- Syntax-class skipping, backward skipping, comment movement, and invalid syntax class types match in 2 groups (`par-cxman3-syntax-motion`).
- Unicode general-category/script properties, maximum-code boundary, and invalid character/property inputs match in 1 group (`par-cxman3-char-property`).
- `string-to-unibyte`, `byte-to-string`, and unibyte/multibyte character conversion at boundary values match in 1 group (`par-cxman3-unibyte-conversion`).
- Visited file name nil/set/read and invalid buffer/file-name arguments match in 1 group (`par-cxman3-file-name`).
- `regexp-quote` and `regexp-opt` literal/alternative construction, empty alternatives, multibyte matches, and wrong inputs match in 1 group (`par-cxman3-regexp-build`).
- Negative and zero search counts, direction changes, point results, and `search-backward` count behavior match in 2 groups (`par-cxman3-search-count`).
- Custom syntax-table copying, character syntax updates, invalid table inputs, and invalid syntax descriptors match in 1 group (`par-cxman3-syntax-table`).
- Line beginning/end and BOL/EOL positions, negative line offsets, multibyte lines, and narrowed bounds match in 2 groups (`par-cxman3-line-boundaries`).
- Point/min/max marker constructors, insertion type, marker movement, and constructor arity match in 1 group (`par-cxman3-marker-constructors`).
- `buffer-end` positive/negative/zero direction results and invalid direction type match in 1 group (`par-cxman3-buffer-end`).
- `insert-buffer-substring` cross-buffer multibyte extraction, reversed bounds, and invalid buffer input match in 1 group (`par-cxman3-insert-buffer-substring`).
- `current-word` and `thing-at-point` extraction in word/symbol contexts, punctuation boundary, and wrong types match in 1 group (`par-cxman3-thing-at-point`).
- `regexp-opt-depth` and `regexp-opt-charset` construction, Unicode alternatives, and wrong argument types match in 1 group (`par-cxman3-regexp-depth`).
- `kill-new`, `kill-append`, and `current-kill` ring ordering, multibyte text, and wrong arguments match in 1 group (`par-cxman3-kill-ring`).
- `insert-and-inherit` property inheritance, multibyte insertion, empty insertion, and invalid text input match in 2 groups (`par-cxman3-inherit-insert`).
- `count-lines` forward/reversed ranges, marker endpoints, blank lines, and invalid position types match in 1 group (`par-cxman3-count-lines`).
- `save-excursion` point restoration after normal and error exits, empty body behavior, and return values match in 1 group (`par-cxman3-save-excursion`).
- `save-current-buffer` current-buffer restoration after normal/error bodies, return values, and empty body match in 1 group (`par-cxman3-save-current-buffer`).
- `beginning-of-buffer` / `end-of-buffer` full and partial movement, point bounds, and invalid arguments match in 2 groups (`par-cxman3-buffer-ends`).
- `forward-word` / `backward-word` Unicode movement, zero/negative counts, and invalid count types match in 2 groups (`par-cxman3-word-motion`).
- `get-buffer` now normalizes wrong-arity error data from its standalone polyfill; buffer lookup, buffer predicate, generated name, and invalid calls match in 1 group (`par-cxman3-buffer-names`).
- `rename-buffer` now reports symbol-based wrong-arity data; renamed/current buffer reads, absent buffers, and invalid calls match in 1 group (`par-cxman3-buffer-rename`).
- Buffer-local default lookup, local creation/read/removal, and invalid variable/arity cases match in 1 group (`par-cxman3-buffer-locals`).
- Buffer modified-state reads, set/clear, buffer validation, and wrong arity match in 1 group (`par-cxman3-buffer-modified`).
- Text property any/not-all searches, next/previous change boundaries, character property reads, and invalid ranges/types match in 1 group (`par-cxman3-text-property-search`).
- Match boundaries, captures, no-match groups, match data, and invalid arguments match in 1 group (`par-cxman3-match-data`).
- Regexp forward/backward movement, match placement, unsuccessful search, and invalid types/counts match in 1 group (`par-cxman3-re-search`).
- `save-restriction` restores narrowed bounds and point after normal and error exits following `widen` in 1 group (`par-cxman3-save-restriction`).
- `with-syntax-table` uses a temporary character class and restores the original table after normal and error exits in 1 group (`par-cxman3-with-syntax-table`).
- `set-marker` buffer attachment, detachment, marker position and invalid marker/position arguments match in 1 group (`par-cxman3-set-marker`).
- `get-file-buffer` and `find-buffer-visiting` return the matching or absent buffer and handle invalid path types; `get-file-buffer` now reports GNU's symbol-based arity data (`par-cxman3-file-buffer-lookup`).
- `insert-before-markers` moves both insertion types, preserves contents on empty text, and matches wrong type/arity data in 1 group (`par-cxman3-insert-before-markers`).
- `insert-buffer-substring-no-properties` copies multibyte contents without properties and matches wrong type/arity behavior (`par-cxman3-insert-buffer-substring`).
- `text-properties-at` now returns a fresh plist copy. A later property removal no longer changes a previously captured result; `par-cxman3-text-property-mutate` matches GNU.
- `buffer-local-variables` now enumerates user locals and GNU's default locals, returning values or bare symbols as appropriate. The normalized symbol inventory and selected value/removal cases match GNU in `par-cxman3-buffer-local-variables`.
- `kill-all-local-variables` clears a user-local value, restores `fundamental-mode`, and matches invalid arity behavior (`par-cxman3-kill-all-local-variables`).
- `buffer-last-name` now tracks the previous name across successful standalone renames, including temporary buffers, and matches wrong type/arity behavior (`par-cxman3-buffer-last-name`).
- `push-mark`, `pop-mark`, `mark`, and `mark-marker` agree on mark placement and invalid arguments (`par-cxman3-mark-stack`).
- `remove-list-of-text-properties` removes all named properties, preserves the old captured plist, and matches invalid input behavior (`par-cxman3-remove-list-text-properties`).
- Buffer text/character modified ticks advance after insertion; wrong buffer and wrong arity cases match (`par-cxman3-buffer-ticks`).
- Strict forward/backward word motion handles punctuation, multibyte text, zero/negative counts, and invalid arguments (`par-cxman3-strict-word`).
- `compare-buffer-substrings` orders multibyte buffer ranges, accepts marker endpoints, and reports symbol-based arity data (`par-cxman3-compare-buffer-substrings`).
- `beginning-of-line` and `end-of-line` preserve movement results, use GNU's fixnum error data, and report symbol-based arity data (`par-cxman3-line-motion`).
- Word search skips embedded word fragments, searches both directions, preserves no-error results, and matches invalid argument behavior (`par-cxman3-word-search`).
- Lax word search ignores punctuation differences in both directions and matches no-error, type, count, and arity cases (`par-cxman3-word-search-lax`).
- `compare-strings` matches equal and differing multibyte ranges, case-folded comparison, and invalid range/type behavior (`par-cxman3-compare-strings`).
- `count-words` and `count-words-region` match on full, partial, empty, marker, and invalid ranges (`par-cxman3-count-words`).
- `beginning-of-defun` and `end-of-defun` move across Lisp definitions with positive/negative counts and match wrong type/arity cases (`par-cxman3-defun-motion`).
- `delete-and-extract-region` returns removed multibyte text, handles reverse and out-of-range bounds, and matches wrong argument data (`par-cxman3-delete-extract-region`).
- `delete-char` handles forward/backward and zero counts, buffer boundaries, and GNU wrong type/arity data (`par-cxman3-delete-char`).
- `delete-backward-char` handles ordinary and zero deletes, buffer boundaries, wrong types, and wrong arity (`par-cxman3-delete-backward-char`).
- Regex and literal string replacement, capture references, empty strings, multibyte text, wrong types, and arity errors match in 1 group (`par-cxman3-replace-strings`) after preserving GNU's function arity data for both Lisp implementations.
- Custom syntax class forward/backward scans, boundary behavior, syntax descriptors, and invalid inputs match in 1 group (`par-cxman3-syntax-skip`); wrong arity from the Lisp syntax wrappers now names each function like GNU.
- ASCII/Unicode `char-charset` and `charset-after` results, end-of-buffer, and invalid positions/types match in 1 group (`par-cxman3-charset`).
- `case-fold-search`, `buffer-read-only`, and `inhibit-read-only` effects on search/editing and error data match in 2 groups (`par-cxman3-variables`).

## Current checkpoint

- Census extractor: 74 marked `@example`/`@lisp` forms and 693 documented definitions across all eight requested chapters. This census is complete.
- Current test inventory: 154 `par-cxman3-*` rows. Latest source-loaded sweep: 154 compared, 154 equal. Latest GNU portable sweep from `/tmp` with `LC_ALL=C.UTF-8 TZ=UTC`: 154 compared, 154 byte-identical.
- Distinct documented names referenced by current rows: 269. Of 541 callable/command definition forms, 269 distinct names are referenced; required three-call coverage for every callable/macro is incomplete. All 74 example blocks (150 result marks) have been executed; 68 match and 6 remain (5 tree-sitter setup blocks, 1 buffer-list manual-session block). The temporary harness is under `/tmp/cxman3-examples`.
- Difference fixes recorded through this checkpoint: 58 mismatch groups fixed, 0 open in the checked focused rows. `buffer-swap-text` now returns GNU’s `nil` and rejects direct swaps involving indirect buffers or bases with indirect children. `insert-buffer-substring-as-yank` now reports GNU’s `(1 . 3)` arity range. `get-buffer` now rejects nil and other non-buffer, non-string values with GNU’s `stringp` type error.
- Skipped only commands that require a window system. Tree-sitter examples that need a grammar or node setup are not yet covered.

## Next

- The native `get-pos-property` arity row failed twice to refresh with `COMPALL_REFRESH=get-pos-property`: `target/nelisp-dynamic` cold-load rejected the image at `apply-partially`; `target/nelisp` loaded but selected zero profiles and reported the requested row was not generated. Minimal input remains `(get-pos-property 1)`; GNU reports `(wrong-number-of-arguments get-pos-property 1)`, runtime reports `(wrong-number-of-arguments (3 . 4) 2)`. Leave the generated table untouched; next inspect native profile selection and the correct build order, then continue with other rows.
- Resolve native `get-pos-property` wrong-arity data (GNU minimal call: `(get-pos-property 1)` gives `(wrong-number-of-arguments get-pos-property 1)`; runtime gives `(wrong-number-of-arguments (3 . 4) 2)`). Then continue three-call coverage beyond the current 318/541 callable names, and revisit the six manual blocks left.

- Continue three-call coverage for the remaining callable names, prioritizing buffer and text operations, then run the extracted manual examples individually. Keep each source-loaded comparison isolated and GNU-derived. `par-cxman3-buffer-selection` covers normal, excluded-buffer, and bad-argument cases for `buffer-list`, `other-buffer`, `bury-buffer`, and `unbury-buffer` (GNU row passes).
- Before the last push, run ERT for touched files, the required `unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory` gates, `tools/ai/preflight.sh`, and tier-precheck against `origin/lane/cloud-base-r188c`.
- Likely conflict points: `scripts/nelisp-stdlib-prelude.el`, `packages/emacs-lib-core/src/emacs-edit-builtins.el`, `packages/emacs-lib-core/src/files-standalone-buffer.el`, and `handoff-cxman3.md`.
- Continue adding three-call coverage for remaining callable names, then run the 74 extracted manual examples independently where setup permits. Repeat source-loaded and portable sweeps after additions.

## Next

- The native `get-pos-property` arity row failed twice to refresh with `COMPALL_REFRESH=get-pos-property`: `target/nelisp-dynamic` cold-load rejected the image at `apply-partially`; `target/nelisp` loaded but selected zero profiles and reported the requested row was not generated. Minimal input remains `(get-pos-property 1)`; GNU reports `(wrong-number-of-arguments get-pos-property 1)`, runtime reports `(wrong-number-of-arguments (3 . 4) 2)`. Leave the generated table untouched; next inspect native profile selection and the correct build order, then continue with other rows.
- Resolve native `get-pos-property` wrong-arity data (GNU minimal call: `(get-pos-property 1)` gives `(wrong-number-of-arguments get-pos-property 1)`; runtime gives `(wrong-number-of-arguments (3 . 4) 2)`). Then continue three-call coverage beyond the current 318/541 callable names, and revisit the six manual blocks left.

- `get-byte` and `get-pos-property` wrong-argument behavior remains different in the native entry. The prescribed dynamic rebuild completed, but two matching dump bakes failed in GNU bootstrap loading because `emacs-buffer-builtins` did not provide its feature. Continue tracing `nelisp--gb-edit` bootstrap replay or build a compatible cold image, then test both native owner fixes.

- Current focused totals: 191 rows; 191 compared, 189 equal, 2 different; 37 newly added GNU outputs portable; 69 mismatch groups fixed, `get-byte` and `get-pos-property` remain.

- Added a `get-pos-property` probe; GNU source in `src/editfns.c` confirms it is a native primitive (validates position with `CHECK_FIXNUM_COERCE_MARKER`). The Lisp owner source now has explicit named arity validation, but the prebuilt native dispatch still supplies range-form wrong-arity data.
