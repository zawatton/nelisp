# cxman3 handoff

## Progress

- Census: 74 result-bearing manual examples and 693 documented definition forms across buffers, positions, markers, text, nonascii, searching, syntax, and parsing.
- The census extractor now skips each `@deffn` category and records the documented command/predicate name; it found 124 `@deffn` entries.
- Current custom rows reference 137 distinct documented names; the per-name three-call coverage over all 693 entries remains incomplete.
- Executable focused groups compared: 123; equal: 107; different: 26; fixed: 26; known differences left: 1 (buffer add-text-properties after text-properties-at).
- Existing subject-area selfgate sweep: 125 rows passed; 1 compiler row was excluded by the runner and is outside this manual scope.
- Custom inventory: 81 `par-cxman3-*` rows; 80 pass and `par-cxman3-text-property-mutate` remains different.
- Global status: 74 manual examples and 693 definitions remain to compare/exercise; this is not a completed manual pass.
- GNU baseline portability check from `/tmp`, `LC_ALL=C.UTF-8 TZ=UTC`: all 81 fixtures reproduced byte-for-byte.
- Gates passed: `unsafe-inventory`, `lisp-byte-compile`, `emacs-compat`, `reader-surface-audit`, `native-inventory`, `ns-gate`, `ns-inventory`, and `tier-precheck`. `preflight.sh` and the complete required ERT set remain to run.

## Finished

- `char-before`: the fallback implementation now reports GNU's `integer-or-marker-p` data for wrong types, respects narrowed point bounds, and indexes the accessible substring relative to `point-min`. The original fallback used `number-or-marker-p` and could return text outside a narrowing. Covered integer boundaries, multibyte text, markers, narrowing, and wrong arguments in `test/par-cxman3-text.el`.
- `par-cxman3-text` now matches all 3 output groups under the selfgate runner.
- Buffer size, point bounds, substring values, reversed bounds, wrong argument data, multibyte text, and narrowing match in 2 further output groups (`par-cxman3-buffer`).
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
- `compare-buffer-substrings` orders multibyte buffer ranges, accepts marker endpoints, and reports symbol-based arity data (`par-cxman3-compare-buffer-substrings`).
- `beginning-of-line` and `end-of-line` preserve movement results, use GNU's fixnum error data, and report symbol-based arity data (`par-cxman3-line-motion`).
- Word search skips embedded word fragments, searches both directions, preserves no-error results, and matches invalid argument behavior (`par-cxman3-word-search`).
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

## Open difference

- Small repro: `(set-text-properties 1 4 '(face bold))`, then `(text-properties-at 2)`, then `(add-text-properties 2 4 '(help-echo "hint"))`. The dump-backed runtime drops `face`; GNU preserves it. Loading the Lisp wrapper and forcing the reference span path still differed, so trace the active optimized buffer mutation path next.

## Next

- Trace the open `add-text-properties` mismatch through the active dump-backed buffer mutation path; then continue per-name calls and executable manual examples across the remaining definitions. Rank by likely use in real Lisp.
