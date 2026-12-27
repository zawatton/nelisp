# Lisp library parity census (cxelisp1)

GNU Emacs 31.1 is the specification. Calls must be evaluated once per side under guards; results, error data, and argument mutation are compared. Macro rows also record normalized expansion and interpreted versus byte-compiled behavior.

## Measured rows

| Library | Functions | Calls | Equal | Fixed | Left with reason |
|---|---:|---:|---:|---:|---|
| process control | `kill-process` through `emacs-process-posix--send` | 129 | 129 | 1 | Fixed: when a child has no private process group and no PTY, signal the child PID directly instead of raising `Child has no private process group`. GNU `process_send_signal` falls back to the immediate subprocess PID when process groups are unavailable. `par-cxelisp1-kill-process` passes 12/12; `par-subprocess` passes 117/117. |
| closure lexical sentinel | `aref` closure environment view | 1 | 1 | 1 | Fixed the lexical `t` marker in the `aref` environment view: append it only when no captured lexical pair is present and preserve an existing terminal `t` marker without duplicating it. `par-nested-env` now passes 17/17 and one `par-startup` output now matches; no other closure rows regressed. |
| closure capture minimal repro | `eval` nested closure environment | 1 | 1 | 1 | Fixed: `nl_capture_walk_frame_w` now applies the lambda free-symbol filter to explicit eval-alist cells; unused outer `keep` is excluded. `par-cxelisp1-closure-min` passes 1/1. |
| `cl-macs` loop forms | Ten normalized `cl-loop` expansions and interpreted/byte-compiled results | 20 | 20 | 0 | Numeric/list/vector iteration, accumulators, predicates, conditionals, and named return match. |
| `cl-extra` | `cl-pairlis`, `cl-subst`, `cl-tree-equal`, `cl-delete-duplicates` | 10 | 10 | 0 | Alist/vector pairing, substitution, equal/different trees, duplicate policies, and destructive argument state match. |
| `let-alist` | Ten macroexpansion, evaluation, and byte-compiled cases | 10 | 10 | 0 | Nested/missing keys, nil/zero values, alist input, nested forms, shadowing, and wrong type match; gensyms normalized by identity. |
| `wid-edit` | Widget creation, values, get/put, lookup, character/editable fields, deletion, invalid type | 11 | 11 | 0 | Uses GNU widget fixtures; values and buffer effects match. |
| `ring` | Creation, conversion, insert/remove, rotate, copy, clear, reference, membership, invalid index/type | 15 | 15 | 0 | Empty, overflow, list/vector/string, zero-size, negative/out-of-range and bad ring cases match, including mutation. |
| `subr-x` string helpers and macros | `string-empty-p`, `string-trim`, `if-let*`, `when-let*`, `and-let*` | 34 | 34 | 0 | Edge strings and wrong types, five normalized expansions, and interpreted/byte-compiled behavior match. |
| `map` helpers | `mapcar`, `mapc`, `mapconcat` | 33 | 33 | 0 | Eleven shapes each include empty/list/vector, multibyte/unibyte strings, nested conses, and invalid values; result, error, and post-call argument match. |
| generalized variables (`gv`) | Ten `gv`/place macroexpansions and five interpreted/byte-compiled mutation pairs | 15 | 15 | 0 | `setf`, `nth`, `aref`, `cl-incf`, `cl-pushnew`, `push`, `pop`, hash places, `cl-rotatef`, and `cl-psetf` match. |
| `pcase` macros | Ten normalized `pcase`, `pcase-let`, `pcase-let*`, `pcase-dolist`, `pcase-lambda`, and pattern forms; four interpreted/byte-compiled behavior pairs | 14 | 14 | 0 | Gensyms are normalized by identity. Pattern binding, predicates, guards, app/or patterns, and three argument values match. |
| `cl-seq` higher-order sequence helpers | `cl-some`, `cl-every`, `cl-count-if`, `cl-find-if`, `cl-reduce` | 55 | 55 | 0 | Eleven list/vector/string/multibyte/unibyte/dotted and invalid-input cases per function match. |
| `cl-seq` helpers | `cl-subseq`, `cl-remove`, `cl-position` | 33 | 33 | 0 | Eleven inputs each across nil/empty, singleton, duplicate list, vector, multibyte/unibyte strings, nested/dotted cons input, symbol, and integer match. |
| `seq` traversal helpers | `seq-map`, `seq-take`, `seq-drop`, `seq-empty-p` | 44 | 44 | 0 | Eleven input shapes per function cover nil, lists, vectors, multibyte and unibyte strings, nested cons, and invalid scalar arguments. |
| `seq` sequence helpers | `seq-uniq`, `seq-filter` | 22 | 22 | 0 | Each has 11 inputs including nil/empty, singleton, duplicate lists, vectors, multibyte/unibyte strings, nested conses, and invalid scalar input; all guarded outputs match. |
| `comint` filename helpers | `comint--unquote-argument`, `comint-quote-filename` | 20 calls / 10 inputs | 20 | 0 | Plain/empty strings, quote characters, environment expansion, missing variables, multibyte and unibyte input match in `par-cxelisp1-comint-filename`; no fix needed. |
| `ansi-osc` | `ansi-osc-filter-region`, `ansi-osc-apply-on-region`, title/directory/hyperlink handlers, `ansi-osc-compilation-filter` | 31 | 31 | 0 | Tables cover BEL/ST endings, incomplete controls, empty/unknown codes, Unicode/unibyte input, repeated calls, file/non-file directory URLs, hyperlink boundaries, and compilation modes; no current difference. |
| native JSON parse options | `json-parse-string` | 10 | 10 | 0 | Scalars, alist/hash-table objects, list/vector arrays, custom null/false values, duplicates, whitespace, malformed/truncated, and unibyte invalid input match. |
| json (`json.el`, native) | `json-parse-string` and row-covered parser surface | 19 | 19 | 0 | No differences in `par-json-parse`; this row does not cover every public function or native entry. |
| json insertion | `json-insert` owner implementation loaded in standalone bootstrap | 644 | 644 | 1 | Fixed: `emacs-cc-json-1.el` was available but not loaded; `par-json-write` now matches 643/643 internal cases, and `par-cxelisp1-json-insert` verifies insertion return value and buffer contents. |
| Requested-library existing row sweep | 155 `par-*` files covering the named Lisp libraries | 34,494 | 34,494 | 1 | All currently runnable task-scoped rows match GNU on the rebuilt image. This count includes five new table-driven cl-seq rows (115 edge calls), one `subr-x` string row (34 calls), two map rows (86 calls), three color rows (42 calls), and one base64 row (23 calls), and one format-spec row (21 calls), and two ansi-color rows (40 calls), and one text-property-search row (23 calls), and one time-date row (24 calls), and one seq take/drop row (48 calls) and one seq macro row (23 calls) and the JSON insertion fix; full public-function inventory coverage remains unfinished. |
| subr-x / compiler bridge | `comp-subr-arities-h` initialization via `nelisp-comp` | 1 | 1 | 1 | Fixed: initialize the C-declared unbound variable when its `defvar` initializer was skipped. `par-comp-subr-x-census` passes with the changed owner loaded. |
| subr-x string helpers | `string-trim`, `string-remove-prefix`, `string-remove-suffix` | 34 | 34 | 0 | GNU-backed cases cover empty/missing/exact matches, custom trim patterns, multibyte/unibyte strings, and wrong types. |
| file names / subr-x helpers | `file-name-base`, `par-file-names2` portability | 425 | 425 | 1 | Fixed the missing `files.el` startup definition (6/6). Made the auto-save probe use a writable temporary HOME and assert the stable predicate instead of a random generated suffix; the 419-case row now passes. | Fixed: the standalone omitted the existing pinned GNU `files.el` definition. `par-time-date` and `par-url-expand-owners` now pass 3/3 each. |
| buffer undo | `buffer-enable-undo` standalone bootstrap bridge | 1 | 1 | 1 | Fixed: load the existing `emacs-undo-builtins` owner after CL preload. `par-cxelisp1-buffer-enable-undo` passes; current dynamic-image checks also pass `par-text-property-mutation` 25/25, random 1200/1200, notification 4/4, native-read 8/8, and live-cache 12/12. |
| buffer / text-property substrate | `make-indirect-buffer`, after-change helpers, font-lock defaults in startup | 1 | 1 | 1 | Fixed availability of the existing core buffer owners after CL preload. `par-cxelisp1-indirect-buffer` passes; `par-text-property-direct` and `par-text-property-native-read` now pass. Current dynamic-image checks for `live-cache`, random, mutation, and notification all match their GNU rows; `fast-guard` is not a runnable row. |
| generator / condition-case | Uninterned error-variable binding used by `iter-do` | 3 | 3 | 1 | Fixed: native condition matching now binds uninterned symbols. `par-cxelisp1-uninterned-condition` passes on the rebuilt dynamic runtime. |
| generator macros | Normalized `iter-yield-from` and `iter-do` macroexpansions plus compiled/interpreted execution | 5 | 3 | 0 | Both macroexpansions and compiled `iter-do` match. Interpreted and byte-compiled `iter-yield-from` still signal `void-function make-finalizer` in the default standalone runtime. Both pass when the Lisp fallback is explicitly loaded. |
| cl-lib and seq | Selected sequence, mutation, and keyword-argument probes | 80 | 80 | 0 | These are direct edge probes, not a census of each public function. |
| map query table | `map-keys`, `map-values`, `map-pairs`, `map-nested-elt` | 36 | 36 | 0 | Includes alist/plist/vector, empty/missing/nil values, nested paths, and type errors. Three generic-dispatch errors compare stable signal and offending-argument data, omitting only bytecode closure source-location metadata. |
| map mutation and shape table | `map-elt`, `map-delete`, `map-copy`, `map-length`, `map-contains-key` | 50 | 50 | 0 | Alist/plist/vector lookup, defaults, deletion and original-argument state, copying, lengths, and key membership match. |
| gv place table | `setf`, `incf`, `decf`, `gv-ref`, `gv-deref`, `gv-get` | 23 | 23 | 0 | Includes place mutation/identity, evaluation order, normalized expansions, and interpreted versus byte-compiled closures. |
| cl-seq focused table rows | `cl-subseq`, `cl-position`, `cl-count`, `cl-delete`, `cl-remove`, `cl-remove-if`, `cl-remove-if-not` | 115 | 115 | 0 | GNU-backed table cases include nil/empty, list/vector/string, multibyte/unibyte, keyword filters, invalid indices/types, and destructive argument observation for `cl-delete`. |
| seq take/drop table | `seq-drop`, `seq-take`, `seq-drop-while`, `seq-take-while` | 48 | 48 | 0 | Nil/empty/list/vector/string, multibyte/unibyte, negative/overflow counts, and predicate errors match. |
| seq macro table | `seq-let`, `seq-setq` | 23 | 23 | 0 | Compares normalized macroexpansions, 20 interpreted edge cases, and interpreted versus byte-compiled behavior. |
| cl-generic | Generic dispatch, eql/type methods, defaults, and setf | 10 | 10 | 0 | No differences in these probes. |
| cl-generic dispatch table | `cl-defgeneric`, `cl-defmethod`, `cl-call-next-method` | 20 | 20 | 0 | Eql/type precedence, optional args, around/before/after, next methods, and no-method errors match. |
| map | Selected alist/plist/vector/hash operations and improper calls | 19 | 14 | 0 | Left: dotted forms report GNU `invalid-function (alpha . 1)` versus runtime `void-function alpha`; `par-cxelisp1-dotted-call` captures `eval` and `map-put`. |
| pcase, ansi-color, format-spec | Selected valid patterns, color sequences, and specifiers | 32 | 32 | 0 | No differences in these probes. |
| pcase macro table | `pcase`, `pcase-let`, `pcase-dolist` | 23 | 23 | 0 | Literal/list/vector/and/or/not/pred/app/guard patterns, normalized expansions, and compiled versus interpreted results match. |
| ansi-color table | `ansi-color-apply` | 20 | 20 | 0 | SGR styles, 256/true colors, malformed/incomplete controls, split context, and unibyte/multibyte strings match. |
| ansi-color sequence table | `ansi-color-parse-sequence`, `ansi-color-apply-sequence` | 20 | 20 | 0 | SGR parsing, reset/add/remove/replacement codes, malformed and non-SGR sequences match. |
| format-spec table | `format-spec` | 21 | 21 | 0 | Width, precision, flags, missing-field policies, splitting, multibyte/unibyte values, and malformed inputs match. |
| ring | Ring creation, mutation, traversal, and errors | 20 | 20 | 0 | No differences in these probes. |
| ring edge table | `make-ring`, `ring-insert`, `ring-delete`, `ring-ref`, `ring-rotate`, `ring-copy`, `ring-stack` | 24 | 24 | 0 | Overflow, empty behavior, negative indices, deletion, copy isolation, conversion, and order match. |
| rx table | `rx` macro expansions, regexp matching, and interpreted/byte-compiled behavior | 22 | 22 | 0 | Fifteen expansion forms plus positive/negative matches and compiled/interpreted pairs match. |\n| button table | `make-button`, accessors, type inheritance, navigation, activation, text buttons, and buttonize helpers | 23 | 23 | 0 | Label, properties, type, navigation, overlay/text button, and region behavior match. |\n| tabulated-list table | `tabulated-list-get-id`, `get-entry`, tag operations, delete/set-col, print, and group helpers | 29 | 29 | 0 | Twenty calls cover entry properties, mutations, rendering, and nested group flatten/categorize/sort. |\n| ewoc table | `ewoc-create`, insertion, traversal, data updates, map/filter/delete, navigation, refresh, headers and footers | 22 | 22 | 0 | Empty and populated buffers, list order, node data, and Unicode payloads match. |\n| avl-tree table | `avl-tree-enter`, `avl-tree-delete`, `avl-tree-member`, `avl-tree-mapcar`, `avl-tree-stack-*`, and shape queries | 20 | 20 | 0 | Empty, ordering, duplicate replacement/update, deletion, copy, clear, traversal, stacks, and invalid input match. |
| rx | Long route sweeps | 34 | 34 | 0 | `par-rx-route-zero` and `par-rx-route-zero3` matched with longer time limits. |
| iso8601 and parse-time | Date, time, zone, duration, interval, and invalid input | 15 | 15 | 0 | No differences in these probes. |
| time-date table | `seconds-to-time`, `time-to-seconds`, `days-to-time`, `date-to-day`, `days-between`, `date-leap-year-p`, `format-seconds` | 24 | 24 | 0 | Fixed UTC dates, negative/fractional durations, leap years, and formatted units match. |
| xml | Parser, XML node accessors, entity substitution, escaping, malformed input | 14 | 14 | 0 | Nested and namespace parse, references, malformed cases and byte strings match. |
| dom | Tags/attributes, children, text, tree search, mutation | 21 | 21 | 0 | DOM selectors, ancestry, constructors and mutations match. |
| base64 | Encode/decode, whitespace, invalid input, bytes | 10 | 10 | 0 | No differences in these probes. |
| base64 encode/decode table | `base64-encode-string`, `base64-decode-string` | 23 | 23 | 0 | Binary/unibyte, multibyte, padding, whitespace, strict invalid input, and type errors match. |
| color values | `color-values-from-color-spec`, `color-name-to-rgb`, `color-values` | 42 | 42 | 0 | Hex widths, `rgb:`/`rgbi:`, named colors, invalid specs, wrong types, and unspecified colors match. |
| let-alist | Selected nested, nil, and shadowing cases | 5 | 5 | 0 | No differences in these probes. |
| button | Overlay button creation, lookup, properties, labels, and bounds | 9 | 9 | 0 | `par-cxelisp1-button` matched on GNU Emacs 31.1 and the runtime. |
| generator / finalizer visibility | `fboundp` after requiring `generator` | 1 | 1 | 0 | `make-finalizer` is globally bound on both sides; earlier cleanup failures are not explained by a missing global definition. |
| generator lifecycle table | `iter-next`, `iter-close`, `iter-make` | 15 | 15 | 0 | Yield/termination/cleanup behavior and invalid iterator cases match after normalizing only generated `cps-state-terminal-*` symbol names. |
| ewoc | Node creation, navigation, collection, deletion, buffer text | 10 | 10 | 0 | `par-cxelisp1-ewoc` matched. |
| condition-case under lexical binding | Uninterned error variable in lexical `eval` | 1 | 1 | 1 | Fixed: tag-16 condition variables now bind through the active lexical frame. |
| closure condition-case | Handler and unwind-protect inside lexical closure | 2 | 2 | 0 | `par-cxelisp1-closure-condition-case` passed. |
| avl-tree | Insert, search, traversal, copy, delete, clear | 13 | 13 | 0 | `par-cxelisp1-avl-tree` matched. |
| thunk | Delay/force caching, lazy bindings, let-star, invalid input | 10 | 10 | 0 | `par-cxelisp1-thunk` matched; the initial parallel-`let` setup was corrected using GNU output. |
| inline | `define-inline`, argument evaluation, expansion, byte-compiled call | 4 | 4 | 0 | `par-cxelisp1-inline` matched interpreted and byte-compiled behavior. |
| nadvice | Around, before, filter-args, member, remove | 10 | 10 | 0 | `par-cxelisp1-nadvice` matched. |
| lexical closures | Capture, mutation, nested closure, multiple bindings | 6 | 6 | 0 | `par-cxelisp1-closure-capture` matched; ordinary closure capture passes outside generator CPS expansion. |
| text-property-search | Forward/backward, equality, nil, predicate, not-current | 7 | 7 | 0 | `par-cxelisp1-text-property-search` matched GNU test patterns. |
| URL parse | Authority, path/query, port, relative, IPv6, file, data; explicit HTTP backend load | 13 | 13 | 0 | Rechecked after setup: `par-cxelisp1-url-parse` 11/11, `par-cxelisp1-url-port` 1/1, and `par-cxelisp1-url-http-port` 1/1 all match; the earlier backend-registration/coding-system report is stale. |
| text buttons | Text-button label, bounds, type, property, category | 8 | 8 | 0 | `par-cxelisp1-text-button` matched. |
| EIEIO | Classes, slots, generic dispatch, subclass, clone | 10 | 10 | 0 | `par-cxelisp1-eieio` matched. |
| cl-print | String/list/vector, limits, print-length and print-level | 9 | 9 | 0 | `par-cxelisp1-cl-print` matches; the row compares the propertized ellipsis value without outer-printer depth effects. |
| cl-print properties | Returned text and ellipsis property payload | 2 | 2 | 0 | `par-cxelisp1-cl-print-properties` confirmed the underlying property data matches. |
| generator | Resume, send, close, iteration, and delegation | 21 | 21 | 1 | Current rows pass: generator macro/compiled behavior 5/5, finalizer visibility 1/1, and lifecycle 15/15. The uninterned condition-variable binding fix remains recorded separately. |
| generator / `iter-yield-from` | Nested delegation under lexical binding | 5 | 5 | 0 | `par-cxelisp1-generator-macro` compares normalized expansions and interpreted/byte-compiled behavior and passes 5/5 on the rebuilt runtime. |


| DOM helper mutation | `dom-remove-node` and the underlying destructive `delq` effect | 12 | 12 | 1 | `par-cxelisp1-dom-helpers` has one wrong parent-list mutation in the prebuilt image. GNU's `dom-remove-node` calls destructive `delq`; loading the current `delq` owner form from `scripts/nelisp-stdlib-prelude.el` restores the expected DOM mutation and passes 12/12. |

| `delq` destructive semantics | nil, empty, no match, head, middle, tail, repeated, eq identity, dotted and wrong type | 10 | 10 | 1 | Added `par-cxelisp1-delq`; raw stale-image results were 4/10 equal. Loading the existing `delq` owner from `scripts/nelisp-stdlib-prelude.el` passes all ten and gives DOM removal its expected parent-list mutation. |

## Requested library inventory

The requested scope spans `cl-lib` (`cl-seq`, `cl-extra`, `cl-macs`), `seq`, `map`, `subr-x`, `pcase`, `gv`, `generator`, `thunk`, `ring`, `avl-tree`, `rx`, `let-alist`, `inline`, `nadvice`, `eieio`, `cl-generic`, `cl-print`, `text-property-search`, `time-date`, `iso8601`, `parse-time`, `json`, `xml`, `dom`, `url-parse`, `url-util`, `base64`, `color`, `format-spec`, `ansi-color`, `ansi-osc`, comint helpers, `tabulated-list`, `ewoc`, `wid-edit`, and `button`. The measured rows below are a partial sample; they are not an exhaustive per-function census.

## Difference grouping and decisions

| Cause | Comparison rows | Fixed | Left with reason |
|---|---|---:|---|
| No observed mismatch | `par-json-parse` (19 rows) and listed probe sets | 0 | No repair needed for these inputs. |
| JSON insertion owner omitted at boot | `par-json-write` (643 internal rows), `par-cxelisp1-json-insert` (1 row) | 1 | Fixed: standalone startup now loads the existing JSON insertion owner after buffer builtins. Both rows pass on rebuilt dynamic image. |
| Uninitialized compiler variable | `par-comp-subr-x-census` (1 row) | 1 | Fixed in `emacs-cc-comp-2.el`: a host-declared uninitialized variable can make `defvar` skip its initializer, so the owner now initializes it unless it is already a hash table. |
| Uninterned condition variable not bound | `par-cxelisp1-uninterned-condition` (3 rows) | 1 | Fixed in `nelisp-cc-evalport-env-leaves-logic.el`: the condition matcher now accepts tag 16 uninterned symbols as binding targets. This makes generator `iter-do` resume and terminate correctly. |
| Generator finalizer visibility | `par-cxelisp1-generator-finalizer` and `par-cxelisp1-generator-macro` | 6 | 6 | 1 | After rebuilding the serialized runtime image, `make-finalizer` is available and generator macro execution matches interpreted and byte-compiled GNU results. |
| Generated lexical condition variable | `par-cxelisp1-generator-finalizer` and `par-cxelisp1-lexical-condition` | 1 | Fixed in `nelisp-cc-evalport-env-leaves-logic.el`: uninterned error variables now bind through the lexical frame; standalone lexical `eval` passes. |
| Improper function form | `par-cxelisp1-dotted-call` (10 calls) | 1 | Fixed in `lisp/nelisp-cc-eval-inner.el`: before Rust delegation, detect a dotted or circular function designator with no arguments and signal `invalid-function` carrying the complete form. GNU and rebuilt `target/nelisp-dynamic` match 10/10, including `eval` and `map-put`. |
| `commandp` subr/closure order | `par-cxelisp1-commandp-advice` and three `par-obarray-*` rows (45 outputs) | 1 | Fixed in `nelisp--commandp-reference` in `scripts/nelisp-stdlib-prelude.el`: match GNU `Fcommandp` by checking `subrp` before closure classification. All four official comparison rows pass 45/45 on the rebuilt dynamic image. |
| Case conversion undo recorded twice | `par-pbuf-case-undo` (52 outputs) | 1 | Fixed in `emacs-buffer-builtins--case-region-checked`: compare the undo-list head before and after the primitive, then add a fallback pair only when the primitive did not record one. The row passes 52/52, including unchanged conversions. |
| Closure environment view trimming | `par-nested-env`, `par-nested-env2`, `par-startup`, `par-cxelisp1-closure-min` (56 outputs) | 2 | Five outputs remain different: GNU `cconv-make-interpreted-closure` macroexpands and uses `cconv-fv` to retain only actually captured lexical/dynamic variables; this runtime preserves the raw environment. The active capture path now filters explicit eval-alist cells; the remaining five are bare-name/local-declaration filtering cases. |
| Unmeasured library surface | All listed libraries beyond the rows above | 0 | Per-function docstring/test/edge sweeps, argument mutation, macroexpansion, and compiled/interpreted comparisons remain incomplete. |

## Method and session notes

- Ran `python3 tools/ai/selfgate/run-par-dump-rows.py --tag x --root . --binary target/nelisp --dump build/nemacs-runtime.dump --row par-json-parse --evidence /tmp/ev`: `complete=True`, `rows=19/19`, `match=True`.
- Rebuilt the anvil definition index over `lisp`, `packages`, and `scripts`: 1,547 files, 33,684 definitions, 1,501,267 references.
- Anvil initially failed because its batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/nelisp-cloud/home` resolved it.
- Fixed two measured causes: the compiler bridge's uninitialized `comp-subr-arities-h` and native condition-case's failure to bind uninterned condition variables. Other direct probes found the `map-put` error-data mismatch and missing generator finalizer support, both recorded above. Macroexpansion and byte-compiled/interpreted parity are still incomplete.
| Text-property search table | `text-property-search-forward`, `text-property-search-backward` | 23 | 23 | 0 | Match bounds, values, point movement, nil/equal/custom predicates, not-current, and no-match behavior match. |

| base64 | encode/decode strings and regions | 31 | 31 | 0 | Covers empty, padding, whitespace, unibyte/binary, multibyte errors, invalid input and region mutation; GNU/runtime match. |

| iso8601 | `iso8601-valid-p`, `iso8601-parse` | 12 | 12 | 0 | Covers date validity, time/offset/fraction syntax, invalid and truncated input, nil/wrong type; all match GNU. |

| parse-time | `parse-time-string` | 12 | 12 | 0 | RFC/date/time/zone forms, empty, nil, wrong type and malformed input all match. |

| url-util | percent encoding, query parsing/building, URL helpers | 14 | 14 | 0 | Covers escaping, malformed escapes, query forms, normalization, domains, filenames/extensions and type errors; all match. |

| cl-seq additional APIs | `cl-endp`, `cl-fill`, `cl-replace`, `cl-substitute-if`, `cl-nsubstitute`, `cl-find-if-not`, `cl-position-if-not`, `cl-stable-sort` | 14 | 14 | 0 | Covers dotted/wrong lists, fill and destructive replacement, keywords, vectors, strings and stable key sort; all match. |

| seq indexed and sorted operations | `seq-doseq`, `seq-do-indexed`, `seq-map-indexed`, `seq-sort-by` | 12 | 12 | 0 | Expansion, list/string/vector/empty cases and sort keys match. |

| cl-extra additional APIs | `cl-equalp`, `cl-mapc`, `cl-mapcan`, `cl-round`, `cl-random`, `cl-make-random-state`, `cl-concatenate`, `cl-list-length`, `cl-tailp`, `cl-get` | 13 | 13 | 0 | Covers numeric/string/vector equality, sequence mapping, deterministic random state, concatenation, list tails, properties and wrong types; all match. |

| cl-seq search and predicate forms | `cl-search`, `cl-mismatch`, `cl-position-if`, `cl-count-if-not`, `cl-remove-if-not`, substitute/delete variants | 12 | 12 | 0 | Covers list/string/vector search, from-end, unequal lengths and destructive/non-destructive predicate operations; all match. |

| subr-x additional macros and helpers | `thread-first`, `thread-last`, `named-let`, string/display helpers | 13 | 13 | 0 | Covers expansion, lexical named loop, truncation, glyph splitting, display properties and buffer modified state; all match. |

| cl-macs control macros | `cl-case`, `cl-ecase`, `cl-typecase`, `cl-dolist`, `cl-dotimes`, `cl-psetq`, `cl-shiftf`, `cl-callf` | 12 | 12 | 0 | Includes normalized expansion, default/error branches, list/type dispatch, loops and parallel/destructive place updates; all match. |

| cl-macs binding macros | `cl-progv`, `cl-flet*`, `cl-letf*`, `cl-once-only`, `cl-multiple-value-setq`, `cl-callf2`, `cl-remf` | 11 | 11 | 0 | Covers dynamic binding, local functions, generalized places, once-only evaluation, value assignment and plist mutation; all match. |

| url-util extra helpers | entity escaping, hex decoding, percentages, URL date/path/encoding helpers | 12 | 12 | 0 | Covers hex digit cases, nil/path queries, normalization, truncation and fixed-time date output; all match. |

| cl-seq list/tree helpers | `cl-member-if`, association variants, `cl-nsubstitute-if`, `cl-subst-if`, `cl-sublis`, `cl-merge` | 12 | 12 | 0 | Covers predicate lookup, alists, destructive/non-destructive tree substitution and sorted merge; all match. |

| cl-macs keyword and type macros | `cl-function`, `cl-the`, `cl-return`, `cl-return-from` | 12 | 12 | 0 | Based on GNU `cl-macs-tests.el`: keyword ordering/defaults/errors, typed values, return control flow, and interpreted/byte-compiled calls match. |

| subr-x `with-work-buffer` | work buffer reuse, scoping, unwind behavior | 10 | 10 | 0 | Covers contents, point, buffer restoration, nested calls, error cleanup, and result values; all match. |

| map merge operations | `map-merge`, `map-merge-with` | 10 | 10 | 0 | Covers alist/plist targets, precedence, duplicate keys, combiner behavior, empty inputs, preserved inputs and invalid types; all match. |

| cl-extra/printing | `cl-fresh-line`, `terpri` | 30 | 30 | 1 | Fixed the runtime owner `emacs-cc-print-1--terpri`: stdout ensure calls remember explicit newline state, skip duplicate output, and return GNU values/errors. Verified all 17 terpri outputs with the owner source loaded; `cl-fresh-line` also matches. |

| cl-seq destructive set and tree APIs | `cl-nunion`, `cl-nintersection`, `cl-nset-difference`, `cl-set-exclusive-or`, `cl-nset-exclusive-or`, `cl-rassoc`, substitution variants | 10 | 10 | 0 | Includes destructive effects on both inputs, dotted trees, predicates and no-match cases; all match. |

| cl-seq `cl-assoc` | key, test, test-not, from-end and range options | 10 | 10 | 0 | Covers no match, nil, dotted entries, string equality and custom key extraction; all match. |

| cl-extra pretty printers | `cl-prettyprint`, `cl-prettyexpand` | 38 | 38 | 0 | Covers nil, symbols, strings, vectors, nested/long forms, and expansion of ordinary and CL forms; all match. |

| subr-x pixel width and truncation | `string-pixel-width`, `truncate-string-pixelwise` | 12 | 12 | 0 | Covers empty, ASCII/multibyte, buffer, nil/wrong type, width boundaries and ellipsis; all match in batch. |

| cl-defun arguments | `cl-defun` | 19 | 19 | 0 | Required/optional arguments, supplied-p variables, `&aux`, keyword cases, interpreted/byte-compiled calls, and normalized macroexpansion match. |

| Obarray iteration | `mapatoms` | 10 | 10 | 0 | Wrong obarrays, empty/private tables, callback mutation, symbol membership, callback errors, and nil return match. |

| cl-defmacro arguments | `cl-defmacro` | 11 | 11 | 0 | Optional defaults, rest/key arguments, destructuring, nested destructuring, unknown-key errors, macroexpansion, and byte-compiled invocation match. |
| `cl-macs` load-time phase | `cl-load-time-value` and `cl-eval-when`, including interpreted and byte-compiled forms | 12 | 12 | 1 | Added a standalone wrapper at the `cl-load-time-value` owner so in-memory compilation evaluates the form once and compiled functions retain the value; `par-cxelisp1-cl-macs-phase` passes 12/12 with the owner source loaded. The baked-runtime test path still needs to load this package source before the row. |
| `cl-seq` reduce | `cl-reduce` empty, singleton, list, vector, string, order and range arguments | 10 | 10 | 0 | GNU `cl-reduce` folds in sequence order, reverses argument order for `:from-end`, and calls the reducer with zero arguments on empty input without an initial value; all ten comparisons match. |
| `seq` predicate traversal | `seq-some` / `seq-every-p` nil, list, vector, string, improper and wrong-type inputs | 10 | 10 | 0 | Predicate truth and short-circuit-compatible return values and errors match across the selected sequence types. |
| `cl-extra` sequence predicates | `cl-some` / `cl-every` single and multiple sequence forms | 10 | 10 | 0 | GNU `cl-extra.el` uses `cl-map` for multi-sequence cases and short-circuits on the first decisive predicate result; ten calls match, including unequal lengths and improper lists. |
| `cl-seq` substitution | `cl-substitute` positional, keyword, count, predicate, range and copy-state cases | 11 | 11 | 0 | GNU `cl-seq.el` copies the input only when a match is replaced and honors count/range and `:from-end`; the original list remains unchanged in the copy-state probe. All 11 calls match. |
| `cl-seq` destructive substitution | `cl-nsubstitute` list, vector, string, count, range and reverse selection | 10 | 10 | 0 | GNU reuses list/vector storage, returns a copied string result, and applies `:from-end` to the last match; original argument state and results agree in all ten calls. |
| `cl-seq` replacement | `cl-replace` list, vector, string, range and overlapping self-copy | 10 | 10 | 0 | GNU `cl-replace` modifies and returns the destination, copies only the available source span, and handles overlapping self-copy; destination and source argument states match. |
| cl-seq predicate search and count | cl-position-if / cl-count-if lists, vectors, strings, ranges, keys and errors | 12 | 12 | 0 | GNU delegates these operations to cl-position and cl-count with :test funcall; the selected first/last positions, counts, and unknown-keyword error data match. |
| cl-seq negative predicate search and count | cl-position-if-not / cl-count-if-not over lists, vectors, strings and ranges | 10 | 10 | 0 | GNU delegates negative predicate checks through :test-not funcall; positions, counts, from-end selection and wrong-type error data match. |
| cl-extra sequence mapping | cl-map list, vector, string, nil result, multiple inputs, improper input and bad result type | 10 | 10 | 0 | GNU cl-map applies cl-mapcar then coerces the result when TYPE is non-nil; output sequence types, shortest-input truncation, and errors match. |
| cl-extra list-tail mapping | cl-maplist / cl-mapl single and multiple list traversal and side effects | 10 | 10 | 0 | GNU applies each call to successive cdr tails, stops when any input is exhausted, and returns the original first list from cl-mapl; side effects and results match. |
| seq prefix and suffix | seq-drop / seq-take lists, vectors, strings, multibyte characters, bounds and wrong types | 12 | 12 | 0 | GNU keeps the input sequence type, clamps counts to sequence length, and returns the original or empty sequence for nonpositive counts as documented; all 12 calls match. |
| seq multi-input mapping | seq-mapn list, vector, string, nil, improper, wrong-type and callback-arity cases | 10 | 9 | 0 | One remaining error-data difference: GNU reports (wrong-number-of-arguments #<subr identity> 2), while the runtime reports the bytecode arity pair (1 . 1). GNU seq-mapn directly applies the callback; this is a generic runtime function-object/arity error representation issue. |
| seq indexed mapping | seq-map-indexed lists, vectors, strings, unibyte strings, nil and invalid inputs | 10 | 10 | 0 | GNU increments the index after each callback and preserves character/byte iteration semantics; all ten outputs and errors match. |
| seq partition and mapcat | seq-partition / seq-mapcat sequence types, empty, boundaries, result coercions and errors | 20 | 20 | 0 | GNU seq-partition groups up to N and returns nil for nonpositive N; seq-mapcat concatenates mapped sequences to the requested type. All 20 calls match. |
| seq set equality and uniqueness | seq-set-equal-p / seq-uniq lists, vectors, strings, custom comparators and duplicate multiplicity | 10 | 10 | 0 | GNU set equality ignores order and duplicate multiplicity; seq-uniq preserves first occurrences without modifying input. All ten outputs match. |
| seq membership and positions | seq-contains-p / seq-position / seq-positions lists, vectors, strings, custom predicates and invalid sequence | 12 | 12 | 0 | GNU visits elements in order, returns the predicate result or first/all zero-based positions, and supports a custom equality function. All 12 calls match. |
| seq copying and reverse | seq-copy / seq-reverse list, vector, string, shallow nested state, unibyte and multibyte | 10 | 10 | 0 | GNU seq-copy is shallow and seq-reverse preserves the sequence type without modifying inputs; mutation of a shared nested element and all outputs match. |
| seq concatenation | seq-concatenate list, vector and string results, mixed inputs, empty calls, bytes and errors | 10 | 10 | 0 | GNU coerces each input before concatenating to the requested result type and does not mutate inputs; all ten outputs and failures match. |
| seq access and setters | seq-length / seq-elt / seq-first / seq-rest list, vector, string, nil, bounds and mutation | 12 | 12 | 0 | GNU delegates to length/elt, and gv setters update the existing list/vector storage. Invalid types and out-of-range values match. |
| seq side-effect traversal | seq-do / seq-do-indexed list, vector, string, empty, improper and wrong-type inputs | 10 | 10 | 0 | GNU seq-do returns the original sequence while seq-do-indexed returns nil; callback order and index values match for all ten calls. |
| seq sorting | seq-sort / seq-sort-by list, vector, string, empty, transformed keys and invalid input | 10 | 10 | 0 | GNU sorts a copy and restores the original sequence type; transformed-key order and source immutability match in all ten calls. |
| seq predicate prefixes | seq-drop-while / seq-take-while list, vector, string, nil, improper and wrong-type inputs | 10 | 10 | 0 | GNU stops at the first failing predicate and preserves input type; results and errors match across these ten cases. |
| seq splitting and filtering | seq-split / seq-keep list, vector, string, boundaries, empty, invalid sizes and callback outputs | 12 | 12 | 0 | GNU seq-split returns type-preserving chunks and errors below size one; seq-keep returns non-nil mapped results as a list. All 12 calls match. |
| seq extrema and random selection | seq-min / seq-max numeric lists and vectors, strings, empty inputs and membership checks | 10 | 10 | 0 | GNU applies min/max to sequence elements and errors on unsupported/empty values; random selection always returns a member and rejects empty input. All ten probes match. |
| seq set algebra | seq-union / seq-intersection / seq-difference list, vector, empty and custom equality cases | 12 | 12 | 0 | GNU union preserves first appearance while removing duplicates; intersection/difference preserve sequence1 order and honor testfn. All twelve results match. |
| seq grouping | `seq-group-by` list, vector, string, nil, duplicate and nested keys | 10 | 10 | 1 | Fixed the seq loader to keep GNU `seq-group-by` instead of restoring the native implementation: for `(a b a c b)`, GNU orders groups `(a c b)` by last key occurrence while runtime native ordered `(a b c)`. `par-cxelisp1-seq-group-by` now matches 10/10 after loading `packages/emacs-lib-core/src/seq.el`. |
| cl-generic dispatch | cl-defgeneric / cl-defmethod typed, eql, optional, multi-argument, before/after/around and next-method cases | 20 | 20 | 0 | GNU generic method precedence and qualifiers match for the selected dispatches; wrong arity and no-applicable-method conditions agree. |
| eieio class objects | defclass, make-instance, inherited slots, accessors, generics, mutation and clone | 10 | 10 | 0 | GNU defclass creates class predicates, accessors and constructors; inheritance, slot updates, generic dispatch and clone isolation match. |
| eieio slot errors | unbound/invalid slots, defaults, explicit nil, clone, and object constructors | 10 | 10 | 0 | Conditions and stable slot/operation data match. EIEIO includes object identity strings in some error payloads, so this row compares the condition and final stable datum and omits allocation addresses. |
| pcase macros | pcase / pcase-let expansions and behavior for pred, guard, and/or, app, destructuring and lambda | 37 | 37 | 0 | GNU pcase patterns normalize gensyms consistently; expansion and interpreted/compiled behavior rows match. |
| seq subsequences | seq-subseq list, vector, string, negative bounds, empty ranges and out-of-range errors | 12 | 12 | 0 | GNU counts negative bounds from sequence end, uses exclusive END, and reports invalid list/string/vector bounds; all 12 outputs and error data match. |
| cl-extra properties and line output | cl-remprop, cl-float-limits, cl-find-class, cl-fresh-line | 13 | 13 | 0 | The baked image lacks the active terpri compatibility source, producing two extra newlines; loading the owner package source makes `par-cxelisp1-cl-extra-properties` match 13/13. GNU cl-fresh-line delegates to terpri with ensure. |
| text-property-search | forward/backward searches with explicit values, predicates, boundary continuation, and no-current mode | 23 | 23 | 0 | GNU property searches preserve point on failure and return the match span/property; all 23 boundary and direction cases match. |
| native json-parse-string | json-parse-string scalar, object/array representations, null/false values, duplicate keys and malformed data | 10 | 10 | 0 | The native parser matches GNU for custom object/array types, UTF-8, duplicate-key overwrite, whitespace and malformed/truncated inputs in these cases. |
| XML helper functions | xml-substitute-numeric-entities / xml-escape-string / xml-remove-comments | 10 | 10 | 0 | GNU handles decimal entities, ignores malformed numeric references, validates illegal characters, and removes closed comments only; all ten cases match. |
| DOM helpers | dom-inner-text, selectors by class/id/tag, attributes, append/remove child, text traversal | 12 | 12 | 0 | GNU selectors use regexp matching, text helpers recurse through element children, and mutation helpers edit the DOM in place; results/state match. |
| XML region parser | xml-parse-region comments, CDATA, PI, multiple roots, DTD, namespaces, duplicate attributes and malformed input | 10 | 10 | 0 | GNU region parsing and namespace expansion match across valid documents and malformed nesting/entity cases; all ten calls agree. |
| legacy JSON encoders | json-encode / json-encode-list / json-encode-alist / json-encode-plist scalar, vector, list, hash and object forms | 12 | 12 | 0 | GNU json.el encodes supported Lisp structures and signals json-error for unsupported objects; all twelve outputs/error data match. |
| URL utility edges | url-build-query-string / url-unhex-string / url-normalize-url multiple values, flags, escaping and defaults | 14 | 14 | 0 | GNU encodes keys/values, preserves empty-value policy, decodes percent bytes and suppresses CR/LF unless allowed; URL normalization strips default ports and fragments as expected. |
| time-date arithmetic | seconds-to-time, time-to-seconds, days-to-time, date-to-day, days-between, date-leap-year-p, format-seconds | 24 | 24 | 0 | GNU time-date converts fractions and negative values, calculates Gregorian day spans/leap years, and formats unit widths and names; all 24 cases match. |
| base64 native functions | base64-encode-string / base64-decode-string empty, binary, padding, whitespace, line wrapping and strict errors | 31 | 31 | 0 | Native encoders match GNU for multibyte/unibyte and binary bytes; decoder behavior agrees for invalid alphabets, missing/extra padding and strict mode. |
| ISO 8601 and parse-time | iso8601-parse date/week/ordinal/offset cases and parse-time-string natural-language date forms | 24 | 24 | 0 | GNU accepts the selected partial dates, week/ordinal dates, zone offsets and textual date variants; malformed inputs and decoded fields match. |
| color math | color-rgb-to-hex / color-blend / color-gradient / color-complement boundaries and precision | 10 | 10 | 0 | GNU rounds/prints 16-bit and 8-bit hex components, blends endpoints, and omits gradient endpoints; all ten numeric results match. |
| ANSI color state | ansi-color-apply / ansi-color-filter-apply SGR, unsupported controls, split escapes and context reset | 10 | 10 | 0 | GNU stores incomplete escape sequences between calls, applies supported SGR styles and strips other controls; text and face state agree for all ten inputs. |
| ANSI OSC filtering and handlers | ansi-osc-filter-region and title/directory/hyperlink handlers including split sequences | 31 | 31 | 0 | GNU removes complete OSC spans, remembers incomplete starts across calls, and dispatches supported handlers; region text/state and handler results match. |
| format-spec | substitutions, flags, widths, precision, truncation, missing keys, split mode and invalid inputs | 21 | 21 | 0 | GNU format-spec output, missing-key policies and error data match for these normal, multibyte/unibyte and malformed cases. |
| ewoc traversal | ewoc-map / ewoc-filter / ewoc-node navigation, data update and rendering state | 22 | 22 | 0 | GNU visits nodes in order, refreshes only non-nil map results, deletes failed filter nodes and maintains node navigation; all 22 outputs match. |
| tabulated-list | setup, print/update, get-id/entry, tags, column edits, sorting and deletion | 29 | 29 | 0 | GNU tabulated-list printing and point/tag/update behavior match across the selected normal, empty and missing-entry cases. |
| buttons and widgets | button creation/type/property/activation and wid-edit value/match/validate actions | 34 | 34 | 0 | GNU button-activate dispatches action/mouse-action with button-data, and widget-value delegates through widget properties; selected outputs and errors match. |
| nadvice | advice-add / advice-remove / advice-member-p around, before, after, filter-args and filter-return | 10 | 10 | 0 | GNU advice registration, execution order, result filters, membership and removal match for these call forms. |
| comint filename helpers | comint--unquote-argument / comint-quote-filename empty, whitespace, quote, env, unicode and unibyte values | 10 | 10 | 0 | GNU removes surrounding quotes, expands environment references, and escapes configured magic filename characters; all ten string forms match. |
| cl-print | cl-prin1 / cl-prin1-to-string / cl-print-to-string-with-limit custom printing and ellipsis properties | 11 | 11 | 0 | GNU cl-print preserves print-level ellipsis properties and bounded rendering; custom object and nested value output matches. |
| AVL tree | avl-tree-enter / delete / member / map / flatten / copy / stack boundaries | 20 | 20 | 0 | GNU replacement/update callbacks, nil sentinels, ordering, copy isolation and stack traversal match in the selected AVL operations. |
| ring navigation and resize | ring-next / ring-previous wrapping, extend/resize, empty size, copy independence and nil membership | 10 | 10 | 0 | GNU wraps neighbors, retains newest entries on shrink, preserves old storage on copy, and treats nil as a valid element; all ten states match. |
| thunk | thunk-delay / thunk-force / thunk-evaluated-p / thunk-let / thunk-let* lazy caching and evaluation order | 10 | 10 | 0 | GNU evaluates delayed bindings on first use, caches values and respects sequential dependency in thunk-let*; selected macros/functions match. |
| map.el basic representations | map-elt / map-keys / map-values / map-delete / map-nested-elt alist, plist, hash, array | 12 | 12 | 0 | GNU uses type-specific key equality and returns associated values/defaults; keys, values, deletion and nested lookup agree across representations. |
| map.el mutation and conversion | map-delete / map-put! / map-insert / map-into / map-merge alist, plist, hash and array states | 50 | 50 | 0 | GNU returns updated map forms, mutates supported representations, and reports map-not-inplace when in-place insertion cannot preserve object identity; all 50 calls match. |
| map iteration | map-apply / map-do alist, plist, hash-table, array, empty and callback order cases | 10 | 10 | 0 | GNU passes key/value pairs for map entries and index/value pairs for arrays; callback order, nil return and empty behavior match. |
| map pcase patterns | map destructuring and nested map patterns, defaults, misses, hash maps, expansions and compiled behavior | 12 | 12 | 0 | Read GNU map.el pattern construction and tested literal-key, missing-key, nested and hash cases plus macroexpansion and byte compilation; all match. |

| map predicates and transforms | mapp / map-empty-p / map-length / map-contains-key / key/value apply / filter / remove / copy / some | 20 | 20 | 0 | GNU map.el generic and representation methods match for lists, plists, arrays and hash tables, including empty, missing-key and range cases. |

| subr-x string trimming | string-blank-p / string-trim / left / right normal and custom regexp whitespace cases | 24 | 24 | 0 | GNU source documents the trim regexp rules and empty results; normal/custom boundaries, multibyte/unibyte values and errors match. |

| subr-x conditional binding macros | if-let* / when-let* / and-let* sequential, empty, legacy and test-only bindings plus expansion | 14 | 14 | 0 | Read GNU subr.el macro definitions; binding order, nil short circuit, empty forms and observed expansions match in interpreted evaluation. |

| subr-x join and emptiness | string-join and string-empty-p nil, singleton, multibyte, unibyte, separator and wrong-type cases | 13 | 13 | 0 | GNU mapconcat-backed string joining and zero-length checks agree, including the selected wrong-type errors. |

| subr-x legacy conditional macros | if-let / when-let single, multiple and test bindings, empty cases and expansions | 10 | 10 | 0 | GNU 31.1 compatibility macro source and runtime behavior agree for the retained legacy syntax and expansions. |

| cl-delete-if destructive behavior | cl-delete-if list/vector, head/middle/all/no removal, key, count and range | 10 | 10 | 0 | GNU cl-seq delegates to destructive cl-delete; observed returned sequence and original storage contents agree across selected cases. |

| cl-remove-duplicates keywords | cl-remove-duplicates default/test/test-not/key/start/end/from-end on lists, vectors, strings | 12 | 12 | 0 | GNU cl-seq delegates to cl--delete-duplicates; selected keyword and sequence behaviors match, including empty inputs. |

| cl-substitute-if keywords | cl-substitute-if default/key/count/start/end/from-end for lists, vectors and strings | 10 | 10 | 0 | GNU cl-seq delegates the predicate to cl-substitute; all selected keyword, sequence and error results match. |

| cl-nsubstitute-if mutation | cl-nsubstitute-if list/vector/string identity and :key/:count/:start/:end/:from-end | 10 | 10 | 0 | GNU cl-seq delegates to destructive cl-nsubstitute; returned values and observed argument storage agree for selected shapes and keywords. |

| cl-find-if-not / cl-count-if-not | predicate negation, key/range/from-end search, counts, empty and wrong-type cases | 10 | 10 | 0 | GNU cl-seq delegates to cl-find/cl-count with :test-not; selected search direction, keyword and error behavior match. |

| cl-search subsequence API | list/vector/string, empty, absent, from-end, bounds, test-not and wrong-type cases | 10 | 10 | 0 | GNU cl-seq scans candidate subsequences and returns the leftmost match unless :from-end; selected boundaries and errors match. |

| cl-mismatch sequence comparison | equal/prefix/middle mismatch, ranges, from-end, custom test, empty and wrong-type cases | 10 | 10 | 0 | GNU cl-seq returns the first mismatch index, or the unmatched prefix boundary; all selected shapes and keyword options match. |

| cl-set-difference / cl-subsetp | set membership, empty sets, custom :test/:test-not/:key, duplicate elements and wrong type | 12 | 12 | 0 | GNU cl-seq set operations preserve list order and use their documented membership tests; all selected cases match. |

| cl-sort / cl-stable-sort | destructive list/vector/string sorting, key extraction, equal keys, empty and error cases | 11 | 11 | 0 | GNU cl-seq uses destructive list sort and copies values back for vectors/strings; returned sequences and original storage match in selected cases. |

| cl place macros | cl-rotatef / cl-shiftf / cl-psetf expansion, parallel evaluation order, place updates and byte-compiled behavior | 11 | 11 | 0 | GNU cl-macs place expansions and interpreted/compiled results agree for symbol and vector places, including empty and singleton forms. |

| subr-x threading macros | thread-first / thread-last forms, bare symbols, empty/single forms, expansions and compiled behavior | 12 | 12 | 0 | GNU subr-x inserts the threaded value as first/last argument and wraps bare symbols as calls; expansion and evaluation results match. |

| cl-flet / cl-labels | local function calls, mutual/self recursion, `cl-return-from`, macroexpansions, failure and byte compilation | 12 | 12 | 0 | Fixed the owner `cl-labels` expansion to match GNU `letrec` lowering: nonrecursive prefix uses `let*`, recursive group uses `let` plus assignments, and function bodies use GNU-style block/progn forms. Tests load the changed owner source. |

| cl-labels self-tail expansion | tail and non-tail recursive macroexpand forms over if/when/cond/progn/and/or | 10 | 10 | 0 | Fixed the owner macro to run GNU-style self-tail-call lowering and normalize redundant progn forms; all ten expansions now match. |

| cl-flet function scope | local/global function-cell separation, nested/shadowed flet, function values, mapping, expansion and errors | 10 | 10 | 0 | GNU cl-flet defines local functions only in BODY; selected scope and restoration behavior match on the runtime build. |



| POSIX process group routing | `kill-process` on pipe, PTY, and default child processes with both name and process arguments and nil/t current-group | 12 | 12 | 0 | GNU `process_send_signal` treats absent private process groups as a signal-routing fallback. The Lisp owner previously raised `Child has no private process group` for PTYs and when current-group was nil. `emacs-process-posix--send` now sends to the child PID when no safe private group exists and permits PTY current-group routing through the tty foreground group. |


| Closure capture of explicit special-variable environments | `eval` closure environment results for `nv-s1`, `nv-ns1`, `nv-s2` across let, parameter and nested let cases (`par-nested-env2`) | 12 | 9 | 0 | 3 outputs remain: KD B1/B3 include `(nv-s1 nv-ns1)` and KD B4 includes `(nv-s1 nv-ns1 nv-s2)`. Two filtered-capture approaches at `nl_capture_local_names_w` failed to remove the names; the next investigation must trace where the explicit eval alist is added to the captured environment. |


| json full row sweep | `json-parse-string`, `json-serialize`, JSON table/record/motion/random/scan helpers across all 12 `par-json*.el` rows | 21,351 | 21,351 | 0 | GNU `src/json.c` defines `json-parse-string` options for object/array/null/false values. The full current-runtime row sweep of all 12 JSON files matched, including large generated records and scan cases. |


| XML / DOM / URL parse and utility sweep | 15 rows across `xml.el`, `dom`, `url-parse`, `url-util`, `url-expand`, port handling and nxml loading | 131 | 131 | 0 | Current paired runtime matches the selected public parser, DOM traversal, URL component/port and expansion cases across all fifteen existing rows. |


| base64 / color / format-spec / ANSI color and OSC sweep | 13 existing parity rows across encoding, color parsing/arithmetic, format substitutions, ANSI state/sequences and OSC handlers | 230 | 230 | 0 | All selected inputs, malformed strings, state transitions and handler cases match the GNU goldens. |


| comint / tabulated-list / ewoc / wid-edit / button sweep | 7 existing rows covering filename quoting, table navigation/rendering, ewoc traversal, widget editing and button actions | 114 | 114 | 0 | All selected public helper calls and state changes match the GNU goldens. |


| time-date / iso8601 / parse-time sweep | 4 existing rows covering parsing, formatting, time arithmetic, ISO8601 forms and string-oriented parse-time | 51 | 51 | 0 | All selected UTC-stable dates, offsets and malformed inputs match the GNU goldens. |


| pcase / gv / ring / avl-tree / generator / thunk / EIEIO / cl-generic / cl-print / inline / nadvice sweep | 21 existing rows covering sequence storage, dispatch, expansion, lifecycle and advice behavior | 259 | 259 | 0 | All selected rows match GNU, including macro expansion and interpreted/byte-compiled cases represented in these tests. |


| Requested-library existing-row sweep | 29 additional `par-*` files across cl/seq/subr-x/map/pcase/gv/ring/avl-tree/generator/thunk/EIEIO/print/time/JSON/XML/URL/color/ANSI/comint/editor helpers | 25,199 | 25,199 | 0 | Ran with four workers, 180-second per-row limits and isolated evidence directories. All rows matched the current paired runtime. |


| rx / let-alist / text-property-search / map / inline / nadvice sweep | 47 existing rows covering regexp macros and routes, alist destructuring, text-property search, map callbacks/mutation/merge and inline/advice helpers | 27,277 | 27,277 | 0 | All selected rows match. Three `rx-route-zero*` cases took 79–151 seconds but completed inside their 180-second per-row limit. |



| seq-into conversions | list/vector/string conversion, empty inputs, multibyte and unibyte strings, source preservation, invalid type and invalid elements | 14 | 14 | 0 | GNU `seq-into` supports list/vector/string destinations and leaves input storage unchanged; selected conversions and error data match. |

| seq-into-sequence default generic | nil/list/vector/multibyte/unibyte/bool-vector, identity preservation, and invalid scalar/symbol/dotted/hash inputs | 12 | 12 | 1 | Fixed the boot prelude owner because the cached vendor byte-code lacks GNU 31's public generic; after rebuild it is fbound at startup and its default results and error data match. |

| seq-remove-at-position | list/vector/string, empty/boundary indices, multibyte/unibyte values, source preservation and wrong type | 14 | 14 | 0 | GNU returns a same-type copy without modifying the input; selected valid and invalid indices match. |

| seq-contains compatibility API | list/vector/string, empty, nil element, custom symmetric/asymmetric test and invalid types | 14 | 14 | 0 | GNU `seq-contains` returns the first matching element and applies TESTFN as `(elt element)`; selected deprecated-API results and errors match. |

| seq-each alias | list/vector/string/empty/improper, callback order, return value, callback errors, multibyte/unibyte | 12 | 12 | 1 | Fixed the boot prelude alias to `seq-do`; startup now exposes `seq-each` and preserves GNU callback order, return value and errors. |

| cl-gcd | zero/one/many integer arguments, signs, large bignums, zero values and wrong types | 12 | 12 | 0 | GNU returns the nonnegative greatest common divisor, using 0 for no arguments; all selected values and error data match. |

| cl-lcm | zero/one/many integer arguments, signs, large bignums, zero values and wrong types | 13 | 13 | 0 | GNU returns the nonnegative least common multiple, using 1 for no arguments and 0 when an argument is zero; selected values and errors match. |

| cl-revappend | empty/single/multiple lists, nil/list tails, tail sharing, source preservation, dotted and wrong types | 12 | 12 | 0 | GNU implements this as `nconc` of a fresh reverse; the input list remains unchanged and the supplied tail is shared. |

| cl-nreconc | nil/single/multiple/dotted lists, tail sharing, and destructive input state | 12 | 12 | 0 | GNU applies `nconc` to `nreverse`; returned values, original-head mutation, shared tail, and wrong-type errors match. |

| cl-mapcon | single/multiple list traversal, unequal lengths, nil outputs, callback order, bad callback return and malformed lists | 12 | 12 | 0 | GNU maps over list tails and `nconc`s callback results; selected concatenation, order and errors match. |

| cl-coerce | list/vector/string/array/bool-vector, char/symbol, float, multibyte/unibyte input and invalid types | 16 | 16 | 0 | GNU applies the requested Common Lisp type conversion and reports invalid conversions; all selected values and errors match. |

| cl-parse-integer | sign, radix, whitespace, junk-allowed, substring bounds, unibyte strings and invalid arguments | 15 | 15 | 0 | GNU parses the requested interval and radix, returning nil for allowed junk without digits; selected values and error data match. |

| cl-floor | positive/negative integers and fractions, quotient/remainder, zero divisor, bignums and arity errors | 13 | 11 | 0 | Numeric results match. Left: `(cl-floor)` reports GNU arity data `((1 . 2) 0)`; runtime substitutes a compiled-function object, a shared evaluator diagnostic issue. |

| cl-ceiling | positive/negative integers and fractions, quotient/remainder, zero divisor, bignums and arity errors | 13 | 11 | 0 | Numeric results match. Left: `(cl-ceiling)` reports GNU arity data `((1 . 2) 0)`; runtime substitutes a compiled-function object, sharing the evaluator diagnostic cause with `cl-floor` and `seq-mapn`. |

| cl-truncate | positive/negative integers and fractions, quotient/remainder, zero divisor, bignums and arity errors | 13 | 11 | 0 | Numeric results match. Left: `(cl-truncate)` reports GNU arity data `((1 . 2) 0)`; runtime embeds a compiled-function object, the same evaluator diagnostic group as `cl-floor` and `cl-ceiling`. |

| cl-mod | sign combinations, exact/fractional quotient, zero divisor, bignums, bad types and arity | 13 | 12 | 0 | Numeric remainders match. Left: `(cl-mod)` reports GNU arity data `((2 . 2) 0)`; runtime embeds the compiled closure, same evaluator diagnostic cause. |

| cl-isqrt | zero/small/perfect/non-perfect/bignum inputs, negative/noninteger/wrong type and arity | 13 | 12 | 0 | Integer roots and `arith-error` cases match. Left: `(cl-isqrt)` has GNU arity data `((1 . 1) 0)`; runtime embeds a compiled function object, same evaluator diagnostic group. |

| cl-signum | positive/negative/zero integers, signed and fractional floats, bignums, wrong types and arity | 13 | 12 | 0 | Numeric signs match. Left: `(cl-signum)` has GNU arity data `((1 . 1) 0)`; runtime embeds a compiled function object, same evaluator diagnostic group. |

| cl-intersection | empty, duplicates, list/equal/numeric/string, `:test`, `:test-not`, `:key`, bad keyword, dotted and wrong types | 13 | 13 | 0 | GNU preserves the non-destructive set-intersection result and supported keyword semantics; all selected outputs/errors match. |

| cl-union | empty/equal/duplicate lists, numbers/strings, `:test`, `:test-not`, `:key`, non-destructive arguments and invalid inputs | 13 | 13 | 0 | GNU returns union elements without corrupting either input and respects keyword membership tests; selected outputs/errors match. |

| cl-assoc-if | predicate lookup, empty/no match, `:key`, dotted entries, and invalid alist/keyword | 12 | 12 | 0 | GNU applies PREDICATE to keyed association keys through `cl-assoc`; selected lookup and error cases match. |

| cl-assoc-if-not | negated predicate lookup, empty/no match, `:key`, dotted entries and invalid alist/keyword | 12 | 12 | 0 | GNU applies the negated predicate to keyed association keys through `cl-assoc`; selected outputs and errors match. |

| cl-rassoc-if | predicate lookup on cdrs, empty/no match, `:key`, dotted entries and invalid alist/keyword | 12 | 12 | 0 | GNU applies PREDICATE to keyed association values through `cl-rassoc`; selected outputs and errors match. |

| cl-rassoc-if-not | negated predicate on cdrs, empty/no match, `:key`, dotted entries and invalid alist/keyword | 12 | 12 | 0 | GNU applies the negated predicate to keyed association values; selected outputs and errors match. |

| cl-delete-if-not | destructive list/vector/string filtering, `:count`, `:from-end`, `:key`, ranges and invalid inputs | 13 | 13 | 0 | GNU removes items failing the predicate and mutates list storage where possible; values, mutations and errors match. |

| cl-substitute-if-not | list/vector/string, non-match, count/from-end/ranges/key, source preservation and invalid inputs | 12 | 12 | 0 | GNU substitutes for elements failing PREDICATE without changing the input; selected values and errors match. |

| cl-nsubstitute-if-not | destructive list/vector/string, count/from-end/ranges/key, return identity and invalid inputs | 12 | 12 | 0 | GNU reuses mutable sequence storage when possible; selected returned values, mutations and errors match. |

| cl-nsublis | atom/nested tree, identity and mutation, `:test`, `:test-not`, `:key`, predicate filters and invalid inputs | 13 | 13 | 0 | GNU substitutes through the tree destructively via `setcar`; returned identity, mutation and keyword behavior match. |

| cl-subst-if-not | atom/nested/vector trees, no-match, non-destructive source state, `:key`, invalid keyword and types | 12 | 12 | 0 | GNU copies/rebuilds tree structure while replacing elements that fail the predicate; selected values and errors match. |

| cl-subst-if | atom/nested/vector trees, matching/nonmatching predicates, non-destructive source, `:key` and invalid inputs | 12 | 12 | 0 | GNU replaces elements matching PREDICATE and preserves the input tree; selected values and errors match. |

| cl-nsubst-if | destructive atom/nested/vector trees, matching/nonmatching predicates, identity, `:key` and invalid inputs | 12 | 12 | 0 | GNU mutates matching tree cells in place; result identity, mutations and errors match. |

| cl-nsubst-if-not | destructive atom/nested/vector trees, matching/nonmatching predicates, identity, `:key` and invalid inputs | 12 | 12 | 0 | GNU mutates tree cells for elements failing PREDICATE; selected result identity, mutations and errors match. |

| cl-member-if-not | list tail results, keyed predicates, empty/no-match, dotted list and invalid input/keyword | 12 | 12 | 0 | GNU returns the original tail beginning at the first element that fails PREDICATE; all selected results and errors match. |

| cl-notany | empty/all-false/any-true, list/vector/string, parallel sequences, short-circuit mutation and bad inputs | 12 | 12 | 0 | GNU negates `cl-some` while preserving short-circuit and multi-sequence behavior; all selected results/errors match. |

| cl-notevery | empty/all-true/any-false, list/vector/string, parallel sequences, short-circuit mutation and bad inputs | 12 | 12 | 0 | GNU negates `cl-every` with its short-circuit and multi-sequence behavior; selected results and errors match. |

| cl-getf generalized variable | plist reads/default/duplicates, `setf` replace/insert/nil values, malformed plist and wrong type | 12 | 12 | 0 | Loading the owning `cl-extra` library installs the GNU gv expander; reads, mutations and errors match. |

| cl-random-state-p | generated/copied/random-seeded states, private constructor and nil/scalar/symbol/vector/list/hash impostors | 12 | 12 | 0 | GNU accepts only `cl--random-state` objects; constructor and impostor checks match. |

| cl-assert macro | success/failure, custom errors, show-args, deferred message arguments, expansion and compiled execution | 10 | 10 | 0 | GNU expansion, interpreted behavior and byte-compiled behavior agree, including error data and unevaluated success-only messages. |

| cl-check-type macro | valid/wrong values, custom message, satisfies/type specs, side-effect count, expansion and compiled execution | 10 | 10 | 0 | GNU macroexpansion and interpreted/byte-compiled errors and values match, with each place expression evaluated once. |

| cl-destructuring-bind macro | required/nested/optional/rest/key/aux/dotted patterns, arity errors, normalized expansion and byte-compiled behavior | 10 | 5 | 0 | Interpreted and byte-compiled behavior match GNU. Left: five expansion forms differ because the runtime's `nelisp--cl-destructure-bindings` fallback emits different `pop`/list-check forms than GNU `cl--do-arglist`. |

| cl-multiple-value-bind macro | zero/one/multiple/fewer/extra values, nested form, side-effect count, normalized expansion and compiled behavior | 10 | 10 | 0 | GNU expansion, interpreted results and byte-compiled results match for list-backed multiple values. |

| cl-block / cl-return-from macros | empty/no-return, early/outer/nested returns, side effects, macroexpansion, interpreted and compiled behavior | 10 | 10 | 0 | GNU block expansion, lexical exit behavior, values and errors match when interpreted and byte-compiled. |

| cl-with-gensyms macro | empty/single/multiple/duplicate names, nested scopes, expansion, symbol identity and compiled behavior | 10 | 10 | 0 | Gensym symbols and numeric name suffixes are normalized; GNU expansion, interpreted and compiled behavior match. |

| cl-describe-type | ten unknown type symbols and stable batch error data | 10 | 0 | 0 | Left: GNU signals `user-error` for unknown types; runtime fails earlier with `void-function called-interactively-p`. Interactive command context is not available in this runtime path. |

| cl-gensym | no prefix, string and integer prefixes, fallback prefixes, uninterned identity and counter progression | 12 | 12 | 1 | Fixed `cl-gensym` to match GNU `make-symbol` output and `cl--gensym-counter` semantics. |

| cl-gentemp | default/custom prefixes, interned identity, collision skipping, counter progression | 11 | 11 | 0 | Runtime matches GNU 31.1 across ordinary, fallback-prefix and existing-name cases. |

| cl-typep | atomic, compound, range, predicate and unknown types | 17 | 17 | 0 | Runtime matches GNU type recognition and error data on the covered cases. |

| iter-next | forwarding :next and yield result through a controlled iterator | 12 | 12 | 0 | GNU `generator.el` delegates directly to the iterator; runtime preserves the call and result. |

| thunk-force | controlled delayed functions returning nil, booleans, numbers, strings, dotted data; invalid values and arity | 12 | 12 | 0 | Read GNU `thunk.el`: the owner directly funcalls the delayed value; all selected return and error cases match. |

| iter-close | controlled iterators returning nil, scalars, dotted/list/vector and Unicode values | 12 | 12 | 0 | GNU delegates `:close nil` to the iterator; selected results match. |

| thunk-evaluated-p | controlled callbacks checking the truth argument and returned value across 12 values | 12 | 12 | 0 | GNU delegates the truth argument to the delayed function; runtime matches return values. |

| thunk-delay macro | 13 bodies: literals, side effects, dotted/vector values, condition-case; normalized expansion plus interpreted and byte-compiled force behavior | 13 | 13 | 0 | GNU expansion, lazy evaluation, cached return values and byte-compiled behavior match. |

| thunk-let macro | 12 empty, unused, dependent, side-effect, duplicate, invalid, nested and failing bindings; normalized expansion, interpreted and byte-compiled behavior | 12 | 12 | 0 | GNU expansion and lazy/eager scope behavior match in the selected cases. |

| thunk-let* macro | 12 sequential, unused, side-effect, nested, invalid and failing bindings; normalized expansion, interpreted and byte-compiled behavior | 12 | 12 | 0 | GNU sequential binding expansion, lazy evaluation, errors and byte-compiled results match. |

| iter-lambda macro | 12 generators: scalar/nil/Unicode/vector/dotted yields, sequences, local bindings, empty body; normalized expansion, interpreted and byte-compiled output | 12 | 12 | 0 | GNU generator expansion and both execution modes match for selected yield sequences. |

| iter-defun macro | 12 named generators: scalar/nil/Unicode/vector/dotted yields, sequences, local binding, empty body; normalized expansion and interpreted/byte-compiled runs | 12 | 12 | 0 | GNU macro expansion and iterator results match across both execution modes. |

| iter-yield | 12 value types passed outside a generator; error condition and data | 12 | 12 | 0 | GNU `iter-yield` signals the documented outside-generator error for all tested values. |

| iter-make macro | 12 empty/single/multiple yield bodies with nil, scalar, Unicode, vector, dotted and local values; normalized expansion, interpreted and byte-compiled behavior | 12 | 12 | 0 | GNU generated iterator expansion and both execution modes match. |

| map-every-p / map-do | alist, plist, vector, hash, empty, predicates and invalid map; callback outcomes | 12 | 12 | 1 | `map-do` now visits arrays by index/value and signals `cl-no-applicable-method` for unsupported maps. The row normalizes only callback byte-code source-location metadata in that condition's data. |

| map-some | alist, plist, vector, hash, empty, first matching value, false predicates and invalid map | 12 | 12 | 0 | Uses the fixed `map-do` array iteration and generic unsupported-map condition; the row normalizes callback byte-code source-location metadata. |

| map-filter | alist, plist, vector, string, hash, nil pairs, predicates, invalid predicate/map | 12 | 12 | 1 | Added `seq-map-indexed` and `seq-do-indexed` prelude fallbacks; fixes vector and string map filtering. |

| seq-map-indexed | empty/list/vector/multibyte and unibyte strings, dotted and invalid sequences, wrong callback; callback values and indices | 12 | 12 | 0 | New guarded fallback matches GNU element/index order and selected errors. |
| seq-do-indexed | empty/list/vector/multibyte and unibyte strings, dotted and invalid sequences, wrong callback; side-effect order and nil return | 12 | 12 | 0 | New guarded fallback matches GNU traversal order and selected errors. |

| map-remove | alist, plist, vector, string, hash, nil pairs, predicates and invalid map | 12 | 12 | 0 | GNU removal returns retained alist entries; runtime matches selected representations. Callback byte-code source-location metadata is normalized for unsupported-map error data. |

| map-keys-apply | 12 nil/alist/plist/vector/string/unibyte/hash/invalid map and callback cases | 12 | 12 | 0 | GNU delegates to `map-apply`; keys and array indices match. Generic error callback metadata is normalized. |

| map-values-apply | 12 nil/alist/plist/vector/string/unibyte/hash and invalid map/callback cases | 12 | 12 | 0 | GNU applies FUNCTION to each map value; selected sequences and errors match. Generic error callback metadata is normalized. |

| string-trim-right | 14 default/custom regexp, empty, whitespace, Unicode, unibyte, no-match and wrong-type/regexp cases | 14 | 14 | 0 | GNU trailing-regexp matching and retained leading content match. |

| string-trim-left | 14 default/custom regexp, empty, whitespace, Unicode, unibyte, no-match and wrong-type/regexp cases | 14 | 14 | 0 | GNU leading-regexp matching and retained trailing content match. |

| string-trim | 15 default/custom left/right patterns, empty, whitespace, Unicode, unibyte, no-match and wrong-type/regexp cases | 15 | 15 | 0 | GNU independent left/right trimming rules and errors match. |

| seq-keep | 12 nil/list/vector/Unicode/unibyte, dotted/invalid sequence, callback and result filtering cases | 12 | 12 | 1 | Added the missing guarded seq prelude fallback as `delq nil` over `seq-map`, matching GNU. |

| seq-count | 12 nil/list/vector/multibyte/unibyte, dotted/invalid sequence and callback cases | 12 | 12 | 0 | GNU counts matching values in sequence order; selected inputs and errors match. |

| seq-find | 12 empty/default, first/middle/last/no-match, list/vector/Unicode/unibyte and invalid sequence/predicate cases | 12 | 12 | 0 | GNU first-match and fallback default behavior match. |

| seq-reduce | 12 empty, numeric/list/string/vector/multibyte/unibyte, nil values, accumulator order and invalid inputs | 12 | 12 | 0 | GNU accumulator-first fold order and initial-value behavior match. |

| seq-random-elt | 12 deterministic stubbed indices across list/vector/Unicode/unibyte/bool-vector, empty and invalid sequences | 12 | 12 | 1 | Added the missing guarded fallback; stubbed `random` verifies index bound and selected result. |

| map-let macro | 12 symbol/key/default, nil/missing/hash/vector/plist, nested and side-effect forms; normalized expansions plus interpreted/byte-compiled behavior | 12 | 12 | 0 | GNU map-let expansion, defaults and binding behavior match. |

| seq-position | 12 empty/no-match/first/multiple list/vector/string/unibyte and custom equality cases | 12 | 12 | 0 | GNU first zero-based match and custom comparator order match. |
| seq-positions | 12 empty/no-match/first/multiple list/vector/string/unibyte and custom equality cases | 12 | 12 | 1 | Added the missing guarded `seq-positions` fallback using `seq-do-indexed`; all selected indices and errors match GNU. |

| string-blank-p | 12 empty, ASCII whitespace, non-whitespace, Unicode, unibyte and wrong-type strings | 12 | 12 | 0 | GNU checks exactly space/tab/newline/carriage return; runtime values match. |

| hash-table-empty-p | 12 empty/populated/cleared hash tables and wrong-type inputs | 12 | 12 | 0 | GNU count-based emptiness and error data match. |

| hash-table-keys | 12 empty, eq/equal/eql, nil-key/value, compound and invalid table cases; canonicalized hash order | 12 | 12 | 0 | GNU key extraction matches after sorting the unspecified hash iteration order for comparison. |
| hash-table-values | 12 empty, eq/equal/eql, nil-key/value, compound and invalid table cases; canonicalized hash order | 12 | 12 | 0 | GNU value extraction matches after sorting the unspecified hash iteration order for comparison. |

| string-chop-newline | 12 empty/no newline/one or repeated newline/CRLF/Unicode/unibyte and wrong-type cases | 12 | 12 | 0 | GNU removes exactly one terminal LF and preserves other trailing characters. |

| string-clean-whitespace | 12 empty/space/tab/newline/CRLF/mixed/Unicode/nonbreaking/unibyte and wrong-type strings | 12 | 12 | 0 | GNU collapses blank/line breaks and trims edges as documented. |

| string-truncate-left | 13 negative/zero/small/exact/large lengths, Unicode/unibyte and wrong-type arguments | 13 | 13 | 0 | GNU always prefixes ellipsis when truncating and preserves short inputs. |

| string-fill | 12 width, long-word, empty, whitespace, existing lines, tabs, punctuation, Unicode/unibyte and wrong-type cases | 12 | 12 | 0 | GNU `fill-region` wrapping and edge handling match on the paired runtime with its runtime dump. |

| string-limit | 12 front/end/short/empty/zero/negative, Unicode, UTF-8 byte-boundary and invalid-type cases | 12 | 12 | 0 | GNU character and coding-system byte limits preserve complete encoded characters; runtime matches. |

| string-pad | 12 empty/short/exact/long, both sides, custom character, Unicode/unibyte, bad length/padding/type cases | 12 | 12 | 0 | GNU character-count padding, side selection and validation match. |
