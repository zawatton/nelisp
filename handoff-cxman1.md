# cxman1 handoff

## Counts

- Texinfo census: 333 documented entries and 532 marked examples extracted.
- Marked non-window forms compared in GNU and runtime: 529 / 529; exact matches after loading current owner definitions and the sequence chapter's `cl-lib` context: 514; source fixes: 1 (`format-message`); 15 rows still differ.
- Existing behavior rows compared: 118; equal: 118. Three calls of my own now cover all 321 callable entries (963 calls across eight chapter rows): 890 match exactly, 73 wrong-argument error-data rows differ.
- The new chapter rows use one process per file and GNU 31.1 goldens generated from `/tmp` with `LC_ALL=C.UTF-8 TZ=UTC`. Rows are encoded as character-code lists so a byte-code function's embedded newlines do not split a comparison row.
- `hash-table-contains-p` was absent from the old prebuilt runtime but exists in `scripts/nelisp-stdlib-prelude.el`; source-loaded comparison rows match GNU. No owner implementation change was needed.
- `delq` was also stale in the prebuilt binary, while the current prelude source matches GNU. Added a 3-row minimal comparison and 2 ERT tests; both pass when the owner definition is loaded.

## Latest sweep

- Per chapter matches: objects 48/53, numbers 63/63, strings 72/74 after the `format-message` fix, lists 142/143 after loading the current `delq` owner, sequences 163/168 after loading the current `seq-group-by` owner, records 3/3, symbols 23/25.
- Initial concrete differences: `eq` and `memq` on equal-valued floats; destructive `delq` mutation; `format-message` buffer rendering; missing `cl-digit-char-p` unless GNU runs with `cl-lib`; `seq-group-by` ordering; thread/mutex/condition-variable print forms. `system-name` and `seq-random-elt` rows need environment/random normalization; context-dependent symbol rows need setup extraction.

## Remaining design decision

All 73 remaining call-grid differences are in the third, wrong-argument call. The runtime reports an internal byte-code wrapper in `wrong-number-of-arguments` data; GNU reports either the source function name or its `(min . max)` arity pair. Examples: `(zerop)` gives GNU `((1 . 1) 0)`; `(frexp)` gives GNU `(frexp 0)`. A source-level `nelisp--eval-call` change did not affect the loaded native eval path and was reverted. Changing each fixed-arity function to `&rest` would alter `func-arity` and was also reverted. The remaining design choice is whether native call frames retain the original symbol and GNU subr/closure arity identity, or normalize the error from a pinned per-name compatibility map.

Names with wrong-argument differences: hash: `hash-table-contains-p`; lists: `drop-while`, `take-while`, `all`, `member-if`, `any`, `last`, `butlast`, `nbutlast`, `copy-tree`, `flatten-tree`, `ensure-list`, `ensure-proper-list`, `number-sequence`, `remq`, `remove`, `delete-dups`, `alist-get`, `rassq-delete-all`, `plistp`; numbers: `frexp`, `ldexp`, `copysign`, `bignump`, `fixnump`, `zerop`, `plusp`, `minusp`, `oddp`, `evenp`, `lsh`, `/`; objects: `make-finalizer`; sequences: `seq-elt`, `seq-length`, `seq-drop`, `seq-take`, `seq-drop-while`, `seq-map`, `seq-reduce`, `seq-empty-p`, `seq-sort`, `seq-uniq`, `seq-group-by`, `make-char-table`, `char-table-subtype`, `char-table-parent`, `set-char-table-parent`, `char-table-extra-slot`, `set-char-table-extra-slot`, `char-table-range`, `map-char-table`; strings: `string-or-null-p`, `char-or-string-p`, `split-string`, `string-trim-left`, `string-trim-right`, `string-trim`, `string-lines`, `string-equal-ignore-case`, `string-collate-equalp`, `string-greaterp`, `string-collate-lessp`, `string-suffix-p`, `set-case-syntax-pair`, `set-case-syntax-delims`, `set-case-syntax`, `string=`, `string<`, `string>`; symbols: `obarray-make`, `obarrayp`.

The 15 remaining manual-example differences after loading the current `seq-group-by` owner are: `eq`/`memq` float identity (one row), opaque thread/mutex/condition printer forms (four), randomized selection results (five), host-dependent system/user strings (two), and symbol function printing plus initial obarray size (two). `seq-group-by` ordering is corrected by loading its current owner and is no longer in that list. These need separate decisions about float identity, opaque object addresses, random-result invariants, and environment normalization.

Float `eq`/`memq` remains a runtime object-identity design issue. Distinct equal-valued floats from `float`, `read`, and `string-to-number` compare nil in GNU and t in the runtime; same-variable identity is t in both, and `sxhash-eq` also collapses them. A source-only value-based shim cannot preserve both cases. The dynamic rebuild completed. Its row runner needs the matching dump written to `/tmp/nemacs-runtime-dynamic.dump`; with that dump, the numeric 177-call grid is complete and still has the same 11 wrong-arity differences. The short float-owner `&rest` guard attempt was reverted because it changes `func-arity` and source loading did not override the installed native functions. Rebootstrap restored the base dump for `target/nelisp`. If further work confirms float identity as an object-model limit, retain it as the design decision.

`delq` and `seq-group-by` source already match GNU when loaded; their rows pass 3 / 3 and their ERT suites 2 / 2. `format-message` buffer `%s` passes 5 / 5 and ERT 3 / 3.

## Anvil

Used `defs-index-rebuild`, `defs-search`, `defs-grep`, `defs-references`, `nested-defun-read`, `nested-defun-list`, `file-read`, `file-read-regexp`, `file-replace-string`, `anvil-rowdiff`, `anvil-ert-compare`, and `anvil-gates`. Rebuilt the index after setup; the first grep attempt used the wrong key and was corrected to `regexp`. Setup printed a Valgrind memcheck startup warning; Callgrind version check succeeded. No Anvil patches written: no repeated missing capability justified one.

## Current blockers and next step

Item 1 numeric identity probes confirm fresh float `eq` and compiled equal float literal `eq` differ (runtime true, GNU nil); `eql`, bignum `eq`/`eql`, and compiled bignum behavior match. GNU `src/data.c` implements `eq` as object identity; `src/fns.c` implements `eql` with float bit comparison and bignum numeric comparison. The runtime AOT owner `lisp/nelisp-cc-sexp-eq.el` represents floats as immediate raw bits, so it has no distinct-object identity to return for equal-valued fresh floats. This requires an object-model/runtime representation design, and no safe Lisp-only edit can fix both fresh and same-variable cases.

The string grid current run has 165 rows; 153 match and 12 differ, all wrong-argument error data. They belong to the same call-frame/name/arity normalization design recorded above, not string value or documented divergences. The 963-call chapter grid has 890 exact matches and 73 wrong-argument error-data mismatches; other normal and edge calls match. Item 3 is therefore blocked on preserving GNU-visible function identity and arity in native call frames or choosing a compatibility map. Float identity and call error normalization are the remaining design decisions; after those decisions, rerun the full chapter grids and resolve the already listed host, random, and opaque-object manual-form differences.

## Verification status

Final gate suite passed (`unsafe-inventory`, `ns-gate`, `lisp-byte-compile`, `emacs-compat`, `reader-surface-audit`, `native-inventory`, `ns-inventory`). `tier-precheck.py origin/lane/cloud-base-r188d` still reports `nelisp--cc03-word-syntax-p` deleted from this branch although it exists in the base branch prelude and is referenced there; this is a pre-existing branch/base mismatch, not changed in this task. `preflight.sh` has one environment-sensitive failure: `bench-aot-tco` measured 0.847x against 0.95x threshold; the other 11 gates passed. No ERT files were changed in this continuation. Counts for open behavior work: 963 chapter calls compared, 890 equal, 0 fixes in this continuation, 73 error-data differences left; 165 string calls compared, 153 equal, 12 error-data differences left. Next step after design decision: implement function identity/arity preservation at the native call boundary, then rerun affected tests and all gates.

### Anvil follow-up

`nested-defun-read` and `nested-defun-replace` failed for definitions inline inside the quoted native-unit source (they are on a line after the quote, while the finder requires line start). `file-read` and `file-replace-string` still worked. Wrote `anvil-patch/0001-read-inline-quoted-defuns.patch` against develop; it removes the line-start restriction and adds an ERT regression. Anvil ERT: 2 / 2 passed.

## Wrong-arity sweep after r188d merge

Merged `origin/lane/cloud-base-r188d`; tier-precheck now passes with 0 callees. GNU 31.1 source: `src/bytecode.c:539` signals the bytecode arity descriptor `(MIN . MAX)` with actual count; `src/eval.c:2648,3311,3429,3447` signals a subr identity and actual count on dispatch; `src/data.c:4147` declares the condition data. The 85 grid mismatches occur before argument predicates or `CHECK_*` can run: each wrong call has zero arguments, so arity takes precedence and no argument value is examined. This groups them by reporting path: bytecode/lambda arity range vs named subr identity/arity.

The first 51-case bytecode-range group was attempted in `scripts/nelisp-standalone-build.el`. Unwrapping the bytecode form at `bf_wrong_number_of_args` built but did not change the captured error. A second repair in `bf_subr_arity_repair` caused `target/nelisp-dynamic` to segfault after 5 string rows; both edits are reverted. This group remains open after two attempts. Next: fix named-subr identity/reporting (23 recorded mismatches), then return to the bytecode path using the binder repair without the unsafe descriptor construction. Latest dynamic grid after base merge: 72 arity differences plus two stale hash-table-contains-p void-function rows; the older 85 count overlaps the string subset and is not the current unique row count.

## Named-subr attempt result

Changed both `nl_eic_primitive_w` and `nl_eic_subr_call_w` to use the GNU-visible function name when `call_name` was nil, following `eval.c:2648` and `eval.c:3311`. After a full build and all eight chapter-row sweeps, the mismatch names and counts did not change; reverted those call-site edits. The attempted path is not where these wrong-arity results are produced. Latest dynamic run has 72 unique wrong-number-of-arguments data differences across the current eight call-grid rows, including 18 in strings; records match. The earlier reported 85 is not the current unique mismatch count after the r188d merge. Fixed in these attempts: 0. Left: 72. Next: trace the active bytecode/Lisp wrapper arity path and call-form name preservation, then fix at the emitting evaluator path. `scripts/nelisp-standalone-build.el` is clean after reverting both unsuccessful edits; only handoff changes are pending.
