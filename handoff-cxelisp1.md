# cxelisp1 handoff

Counts so far (unique comparison coverage; avoid summing overlapping probes):

| Scope | Compared | Equal | Fixed | Left |
|---|---:|---:|---:|---:|
| Focused existing par rows (map, JSON, RX, time/date, URL, color, EIEIO, subr, text-property, widget; RX long rows rerun) | 50,157 internal rows | 50,157 | 0 | No differences in this selection. |
| `par-comp-subr-x-census` with changed Lisp owner loaded | 1 row | 1 | 1 | Compiler bridge initialization regression fixed. |
| `par-cxelisp1-uninterned-condition` on rebuilt dynamic binary | 3 rows | 3 | 1 | Uninterned condition-variable binding regression fixed; `iter-do` cases now match. |
| `par-cxelisp1-commandp-advice` plus three `par-obarray-*` rows | 45 outputs | 45 | 1 | Subr-before-closure classification fixed; all four official comparison rows now pass on the rebuilt dynamic image. |
| `par-pbuf-case-undo` | 52 outputs | 52 | 1 | Case wrapper now adds undo only if the primitive left the undo list unchanged; unchanged text cases still record one group. |
| Requested-library table rerun (`par-cxelisp1-*`) | 55 table files, 840 outputs | 840 | 0 new fixes in this rerun | All selected current library rows match; this remains partial per-function coverage, not the full public-name census. |
| Closure environment raw views | 55 outputs across `par-nested-env`, `par-nested-env2`, and `par-startup` | 48 | 0 | Seven outputs remain; GNU cconv trims captured environments when lexical pairs are present. Needs a representation/trimming design decision. |
| All repository plus new `par-*.el` row files (latest full sweep) | 855 row files | 841 runnable, 14 excluded | 2 | 5 genuine closure output differences; `par-r96-checker-launch` needs the `NEMACS_NELISP` override and parallel kill-process mismatch is timing-only. now match. |
| Direct seq and CL edge probes | 80 forms | 80 | 0 | No differences in these probes. |
| Direct pcase, ansi-color, format-spec probes | 32 forms | 32 | 0 | No differences in valid-pattern and formatting probes. |
| Direct ring probes | 20 forms | 20 | 0 | No differences in ring operations and error cases. |
| Direct RX route sweeps | 34 rows | 34 | 0 | `par-rx-route-zero` and `par-rx-route-zero3` passed with longer caps. |
| Direct iso8601/parse-time probes | 15 forms | 15 | 0 | No differences in valid dates, zones, durations, intervals, or malformed input. |
| Direct XML/DOM probes | 20 forms | 20 | 0 | No differences in the selected parse and traversal cases. |
| Direct base64 probes | 10 forms | 10 | 0 | No differences in encoding, decoding, unibyte, or invalid-input cases. |
| Direct let-alist probes | 5 forms | 5 | 0 | No differences in the selected nested and nil cases. |
| Latest requested-library existing-row sweep | 36 files, 26,582 expected output rows | 24,661 row values equal; 23 files fully match | 5 fixes overall | 13 files differ or abort. Large groups: text-property undo/data, JSON write (`coding-system-p`), color APIs, and URL backend ports. Per-row evidence is under `/tmp/sweep-late-*`; the latest text-property rerun is under `/tmp/text-final-*`. |
| Button API comparison | 9 outputs | 9 | 0 | Overlay creation, label, get/put, type, at-position lookup, and bounds matched. |
| Finalizer visibility probe | 1 output | 1 | 0 | `fboundp` for `make-finalizer` is true after requiring `generator` in GNU and runtime. |
| Ewoc API comparison | 10 outputs | 10 | 0 | Node creation, collect, data access, navigation, deletion, and rendered buffer text matched. |
| Lexical condition-case comparison | 1 output | 1 | 1 | Uninterned error variable under lexical `eval` now passes on rebuilt dynamic runtime. |
| Lexical closure handler probes | 2 outputs | 2 | 0 | Condition-case with and without unwind-protect in ordinary closures still matches. |
| Direct generator lifecycle probes | 10 forms | 10 | 1 | Revalidated on the serialized rebuilt image; cleanup and finalizer probes now match. |
| Generator macro expansion/behavior | 5 outputs | 5 | 0 | `par-cxelisp1-generator-macro` passes normalized `iter-yield-from`/`iter-do` expansion and interpreted/byte-compiled delegation in the rebuilt full runtime. |
| Direct map probes | 19 forms including direct `eval` and `map-put` | 19 | 0 | The previous dotted-call error-data difference is no longer reproduced in the fresh full runtime dump; direct eval and map-put probe row passes. |
| Direct cl-generic probes | 10 forms | 10 | 0 | No differences in dispatch, methods, defaults, or setf probes. |
| AVL tree probes | 13 outputs | 13 | 0 | Insert, flatten, member/member-p, first/last, size, copy, mapcar, delete, and clear matched. |
| Thunk probes | 10 outputs | 10 | 0 | Delay caching, lazy thunk-let, thunk-let*, empty thunk-let, and bad force matched. |
| Inline probes | 4 outputs | 4 | 0 | define-inline call, once-only args, macro expansion, and byte-compiled call matched. |
| Nadvice probes | 10 outputs | 10 | 0 | Around/before/filter-args advice, membership, removal, and final function behavior matched. |
| Lexical closure probes | 6 outputs | 6 | 0 | Captured reads, mutation, nested closure, empty closure, and multiple bindings matched. |
| Text-property-search probes | 7 outputs | 7 | 0 | Forward/backward test patterns, nil values, predicates, and not-current matched. |
| URL parse and port rows | 13 outputs | 13 | 1 | Revalidated after the serialized rebuild; parse, default port, and HTTP cases all match. |
| Text-button probes | 8 outputs | 8 | 0 | make-text-button, label, properties, type, category, bounds, and text matched. |
| EIEIO probes | 10 outputs | 10 | 0 | Class creation, slots, generic dispatch, subclass checks, clone, and identity matched. |
| cl-print probes | 9 outputs | 9 | 0 | The first apparent difference was outer-printer serialization; returned ellipsis text and properties match when inspected under an unbounded print level. |
| cl-print returned properties | 2 outputs | 2 | 0 | Printed text and stored ellipsis payload match directly. |

## Failed step (skip to next)

- Minimal example: `(eval '((alpha . 1)))`; GNU reports `(invalid-function (alpha . 1))`, runtime reports `(void-function alpha)`. The same error-data mismatch appears in `(map-put '((alpha . 1)) 'alpha 2)`.
- Read GNU `map.el` and traced the runtime evaluator through Anvil. Two candidate guards in `lisp/nelisp-cc-eval-inner.el` were built and tested; both left the row unchanged (`void-function alpha`). Reverted the unverified edit, regenerated pins, and rebuilt the restored runtime successfully. The minimal `par-cxelisp1-dotted-call` row now records `(eval '((alpha . 1)))` and the `map-put` form; runtime still reports `void-function alpha` while GNU reports `invalid-function (alpha . 1)`.
- Current setup from `origin/lane/cloud-base-r188d` still uses the cached r187 pack: `valgrind`, `anvil-golden`, and `anvil-affected` are absent. Anvil works with `HOME=/tmp/nelisp-cloud/home`; its nested reader did not find definitions embedded in the one-line native unit.
- Valid macro expansion of `(setf (map-elt m k) v)` matches after both sides require `gv` and `map`; the earlier apparent expansion mismatch was a load-context error.
- Updated `emacs-cc-comp-2.el` to initialize `comp-subr-arities-h` when the C-declared variable is still unbound. `par-comp-subr-x-census` passes 1/1 with `--load-source packages/emacs-lib-core/src/emacs-cc-comp-2.el`.
- Updated `nl_cc_clause_walk` to bind tag-16 uninterned symbols. The new `par-cxelisp1-uninterned-condition` row passed 3/3 on the rebuilt `target/nelisp-dynamic` using a temporary test wrapper that supplies the no-op `nemacs-runtime-dump-reinit` expected by `run-par-dump-rows.py`.
- RX timeouts from the 60-second sweep passed at longer limits: `par-rx-route-zero` 22/22 in 69.40 s and `par-rx-route-zero3` 12/12 in 61.47 s.
- Earlier generator delegation and finalizer failures were from the incomplete pre-dump runtime; the rebuilt full runtime passes the focused `generator-macro` row 5/5 and `generator-lifecycle-sweep` row 10/10.

Generator macro row `par-cxelisp1-generator-macro` passes 5/5 in the rebuilt full runtime dump. Earlier standalone missing-finalizer and lexical-error probes are superseded by this full-runtime result; `par-cxelisp1-dotted-call` passes 2/2 in the fresh full dump. Two evaluator attempts for improper-call error data remain historical.  New minimal URL rows isolate another cause: GNU returns `(80 "http" 80 80 nil)` and `(80 nil)`; runtime returned default scheme port `0` and `80` as non-default. The second row explicitly requiring `url-http` failed at missing `puny`, confirming that the shared standalone load path omitted `vendor/emacs-lisp/net`. Added `vendor/emacs-lisp/net` and `vendor/emacs-lisp/gnus` to `nelisp-standalone--reader-tree-load-path`; the rebuilt runtime now gets past missing `puny` and `mm-util`, but loading `url-http` reaches the next missing function `coding-system-p` (loading the full coding sources then reaches missing charset initialization). The URL default-port mismatch remains and is recorded as a partial dependency-chain failure. The focused sweep then found `file-name-base` aborts `par-time-date` and `par-url-expand-owners`. After one build attempt rejected the unpinned package source, I switched to pinned GNU `vendor/staged-emacs-lisp/files.el`, rebuilt successfully, and verified both rows now pass 3/3 against the dynamic artifact. The two GNU goldens were repeated from `/tmp` under C.UTF-8/UTC and matched byte-for-byte. For undo, loading `emacs-undo-builtins.el` through a temporary runtime wrapper makes `par-text-property-mutation` complete 25/25 (with differences in undo-list/notification values); without it the default runtime aborts on `void-function buffer-enable-undo`. Moving the require into the shared load-path producer ran it before `cl-defstruct` existed and made cold/artifact image dumps warn and fall back. Moved the require after the shared `cl-preloaded` source where `cl-defstruct` is defined; the forced build completed without dump warnings. `par-cxelisp1-buffer-enable-undo` now passes 1/1 on the default dynamic runtime. `par-text-property-mutation` 25/25, random 1200/1200, fast-guard 11/11, notification 4/4, and native-read 8/8 now execute, but differ in undo-list or text-property data; live-cache now runs 12/12 after the buffer and font-lock owners load, but differs in resulting text properties and hook state.


JSON insertion fix: startup now requires the existing `emacs-cc-json-1` owner after buffer builtins. `par-cxelisp1-json-insert` passes 1/1 and `par-json-write` passes 643/643 on the rebuilt dynamic runtime. The latter had previously aborted at `json-insert` being undefined, before reaching the later `coding-system-p` md5 path; loading the owner resolves the entire current row. Build artifact and dump must be baked serially: a concurrent bake failed with “bake inputs changed during replay”; rerunning after the build completed succeeded.


Current whole-suite sweep used four workers with an isolated evidence directory per row (the shared evidence directory is not concurrency-safe). Of 801 `test/par-*.el` files, 16 are excluded by the runner; 772 of the 785 runnable files fully match, 9 complete with differences, 3 abort before completion, and 1 exits with signal 11. Current listed residual mismatches include nested environment, pbuf undo, r96 checker launch, startup, and subprocess.


Dotted-call mismatch fixed in the active word dispatcher. The minimal case `(eval '((alpha . 1)))` and the `map-put` form previously returned `void-function alpha`; GNU returns `invalid-function (alpha . 1)`. Three earlier guards targeted legacy dispatch paths that standalone startup drops. Anvil tracing found active `nl_eval_inner_cons_w` in `scripts/nelisp-standalone-build.el`; it now checks the argument tail with `bf_proper_list_raw` before symbol lookup and uses the existing `nl_apply_stash_invalid_function` with `form_ptr`. Forced dynamic build and serial bake succeeded, and `par-cxelisp1-dotted-call` now matches 2/2.

After the isolated sweep, the 155 `par-*` files whose names cover the requested Lisp libraries all complete and match: 34,494 internal output rows equal. Added `par-cxelisp1-ring-sweep` with 24 edge calls covering overflow, empty behavior, negative indices, deletion, copy isolation, conversion, and order; it matches GNU 24/24. This includes the focused JSON writer/insertion rows, generator lifecycle/macros, URL parse/ports, and text-property mutation/random/cache rows. The requested per-public-function 10–40 call coverage and macroexpansion census is still not complete.


Added five table-driven cl-seq rows: `cl-subseq` 16/16, `cl-position` 18/18, `cl-count` 18/18, `cl-delete` 18/18, and `cl-remove`/`cl-remove-if`/`cl-remove-if-not` 45/45. GNU goldens were regenerated from `/tmp` and checked byte-identical from `/` under C.UTF-8/UTC; all five comparison rows pass against the dynamic runtime.


Added `par-cxelisp1-subr-x-strings` with 34 guarded calls over `string-trim`, `string-remove-prefix`, and `string-remove-suffix`. GNU output was byte-identical on a repeat run from `/` with C.UTF-8/UTC; runtime comparison passes 34/34.


Added `par-cxelisp1-map-queries` with 36 guarded calls across `map-keys`, `map-values`, `map-pairs`, and `map-nested-elt`; it passes 36/36. The initial raw generic-dispatch error print contained bytecode closure source-location metadata that differed by build path. For those three wrong-map-type cases the table preserves the error symbol and offending argument while omitting closure metadata; GNU golden repeated from `/` is byte-identical.


Added three deterministic color rows with 42 calls total: `color-values-from-color-spec` 16/16, `color-name-to-rgb` 12/12, and `color-values` 14/14. Numeric and named colors, malformed specs, wrong types, and unspecified colors match GNU; repeated golden generation from `/` is byte-identical.


Added `par-cxelisp1-map-mutate` with 50 guarded calls for `map-elt`, `map-delete`, `map-copy`, `map-length`, and `map-contains-key`. It observes deletion/copy effects on arguments and passes 50/50; GNU golden is byte-identical on repeat generation from `/`.


Added `par-cxelisp1-seq-take-drop` with 48 calls over `seq-drop`, `seq-take`, `seq-drop-while`, and `seq-take-while`. It covers nil/empty/list/vector/string, multibyte/unibyte strings, invalid counts and predicates; runtime matches all 48 and the GNU golden repeats byte-identically from `/`.


Added `par-cxelisp1-seq-macros` with 23 GNU-backed outputs. It compares `seq-let` and `seq-setq` macroexpansions after normalizing uninterned symbols, 20 guarded behavior cases, and interpreted against byte-compiled behavior; it passes 23/23 and the GNU output repeats byte-identically from `/`.


Added `par-cxelisp1-base64` with 23 guarded calls across encode/decode, including binary bytes, unibyte/multibyte strings, whitespace, padding, strict malformed input, and wrong types. It passes 23/23 and the GNU golden repeats byte-identically from `/`.


Added `par-cxelisp1-format-spec` with 21 guarded format cases over flags, width/precision, truncation, missing-field modes, split output, multibyte/unibyte values, and malformed input. GNU golden repeats byte-identically from `/`; runtime passes 21/21.


Added `par-cxelisp1-ansi-color` with 20 guarded calls to `ansi-color-apply`: common/bright/256/true colors, SGR reset, malformed and incomplete sequences, split context, and byte/multibyte text. It passes 20/20 and the GNU golden repeats byte-identically from `/`.


Added `par-cxelisp1-ansi-color-sequences` with 20 calls to `ansi-color-parse-sequence` and `ansi-color-apply-sequence`, covering SGR params, reset/replace/off codes, 256-color sequences, malformed, and non-SGR input. It passes 20/20 and its GNU golden repeats byte-identically from `/`.


Added `par-cxelisp1-text-property-search-sweep` with 23 outputs across forward/backward searches. It checks match bounds/value, point movement, default/equal/custom predicates, not-current and no-match restoration; it passes 23/23 and its GNU golden repeats byte-identically from `/`.


Added `par-cxelisp1-time-date` with 24 deterministic outputs across conversion, date-day/leap-year, and `format-seconds` functions. It runs under UTC, passes 24/24, and the GNU golden repeats byte-identically from `/`.


Added `par-cxelisp1-generator-lifecycle-sweep` with 15 guarded calls across `iter-next`, `iter-close`, and `iter-make`. GNU and runtime generated different `cps-state-terminal-N` suffixes in otherwise identical `void-variable` error data; the table strips only those gensym names. The normalized row passes 15/15, and its golden repeats byte-identically from `/`.


Added `par-cxelisp1-pcase-macros` with 23 outputs over literal/list/vector/and/or/not/pred/app/guard patterns, `pcase-let`, and `pcase-dolist`. It compares normalized expansions and interpreted/byte-compiled results; it passes 23/23 and GNU output repeats byte-identically from `/`.


Added `par-cxelisp1-gv-places` with 23 outputs for `setf`, `incf`, `decf`, `gv-ref`, `gv-deref`, and `gv-get`. It checks place mutation, evaluation order, normalized `setf`/`incf` expansions, and compiled/interpreted closure behavior. It passes 23/23; GNU golden repeats byte-identically from `/`. `map` is explicitly required in both sides so the `map-elt` generalized setter expansion is compared in the same load context.


Added `par-cxelisp1-cl-generic-dispatch` with 20 guarded calls across type/eql precedence, optional args, around/before/after methods, next-method dispatch, and no-method errors. It passes 20/20 and the GNU output repeats byte-identically from `/`.


Added `par-cxelisp1-avl-tree-sweep` with 20 calls covering empty/sorted trees, duplicate updates, membership, deletion, copying, clearing, mapcar order, stacks, and invalid input. It passes 20/20 and GNU output repeats byte-identically from `/`.


Added `par-cxelisp1-ring-sweep` with 24 calls for ring creation, insertion, wraparound, refs, deletion, membership, rotation, copying, clearing, and sequence conversion. It passes 24/24 and its GNU golden repeats byte-identically from `/`.
Added `par-cxelisp1-ewoc-sweep` with 20 guarded calls across creation, insertion, node data, traversal, mapping/filtering, deletion, navigation, refresh, and headers/footers; the row passes 22/22 including output rows that expand across lines. The GNU golden repeats byte-identically from `/`.\n\n
Repaired the environment dependence in the existing `par-file-names2` GNU row: it used `/test-home` without creating it and compared a regex match count against a randomized auto-save suffix. The probe now binds `HOME` to `temporary-file-directory` and checks `auto-save-file-name-p`, so the output is portable; GNU golden is byte-identical from `/`, and runtime passes 419/419. Removed file names from the residual full-suite list.\n\n
Normalized `par-dir-attrs` limited directory listings to lengths: GNU output varied with the underlying filesystem, and `par-dir-attrs` reproduced that variation before the edit. Sorted-name cases remain checked. The portable GNU golden repeats byte-identically from `/`, and the row now passes 208/208.\n\n
Added `par-cxelisp1-tabulated-list` with 20 calls across IDs/entries, tag mutation, set/delete operations, printing, and group helpers; it passes 29/29 internal rows. The GNU golden repeats byte-identically from `/`.\n\n
Rechecked the current dynamic image in a four-worker sweep with isolated evidence: `par-cxelisp1-generator-macro` 5/5, text-property mutation 25/25, random 1200/1200, notification 4/4, native-read 8/8, and live-cache 12/12 all match GNU. Earlier handoff mismatch notes for these rows are stale; `par-text-property-fast-guard` is not a runnable row name. The remaining known generator design concern has no current row mismatch.\n\n
Added `par-cxelisp1-button-sweep` with 23 calls across overlay and text buttons, type properties, navigation, activation, and buttonize helpers. It passes 23/23 and the GNU golden repeats byte-identically from `/`.\n\n
Added `par-cxelisp1-rx-sweep` with 22 internal comparisons: 15 GNU-backed expansions, match cases, and interpreted/byte-compiled pairs. It passes 22/22 and the GNU golden repeats byte-identically from `/`.\n\n
\nCommandp group fixed: the smallest reproducer is (commandp 'insert-and-inherit), which GNU returns nil for and previously errored in runtime advice handling. The nelisp--commandp-reference helper now checks subrs before closures as GNU Fcommandp does. Loading the updated prelude into the fresh dynamic image and comparing with anvil-rowdiff matches the 11-output row. After rebuilding target/nelisp-dynamic and baking build/nemacs-runtime.dump with NELISP_BIN=target/nelisp-dynamic, the official runner passes the commandp row 11/11 and three obarray rows 34/34. Total commandp group coverage is 45/45. Next step: take the next largest open mismatch group and update these counts after its fix.
\nLatest post-commandp sweep: 275 outputs across 11 runnable rows; 268 equal, 2 fixed causes, 7 left across par-nested-env (1), par-nested-env2 (3), and par-startup (3). par-completion-empty-cells (5/5), par-subprocess (117/117), par-r96-checker-launch (1/1 with NEMACS_NELISP=target/nelisp-dynamic), and par-pbuf-case-undo (52/52) now match; par-regexp-fixed-cost is excluded by the runner. The undo cause was the case wrapper recording after the primitive had already updated the undo list; the wrapper now adds only a fallback pair. Next step: isolate and fix the nested lexical-environment differences.
\nClosure-environment decision detail: GNU Emacs 31.1 implements this through cconv-make-interpreted-closure, which macroexpands then runs cconv-fv over lexical and dynamic bindings. Raw input alist filtering is incorrect because entries used by the closure body must be retained, while unrelated entries are trimmed. The runtime has no equivalent free-variable pass in interpreted closure creation; next investigation should decide where to add that analysis and how to preserve dynamic bindings across nesting.

Current-image sweep after re-baking the runtime dump: 66 requested-library rows completed; all 66 matched. Two longer RX route rows exceeded the 45-second per-process cap and still need a dedicated rerun. The two `par-cxelisp1-ansi-osc*` rows contribute 31/31 outputs across the region functions, title/directory/hyperlink handlers, and compilation hook. Both GNU goldens repeat byte-identically from `/`. The broad row sweep initially collided because all workers shared one runner tag; rerun used a unique tag and evidence directory per row.


Rebuilt the standalone dynamic runtime from this branch and rebaked `build/nemacs-runtime.dump` after setup replaced the earlier binary with an older prebuilt image. On the rebuilt pair, all 68 selected requested-library rows pass: 50,055/50,055 outputs, including the two RX route rows after removing the sweep timeout. The source fixes for case-undo and commandp are confirmed: `par-pbuf-case-undo` 52/52; commandp plus three obarray rows 45/45. The seven closure-environment outputs remain (nested-env 1, nested-env2 3, startup 3). GNU `cconv-make-interpreted-closure` expands then runs `cconv-fv` and keeps only lexical/dynamic free variables; NeLisp has no `cconv-fv`/`cconv-analyze-form` equivalent and native `make-interpreted-closure` preserves the full env. Next concrete step is to design/implement free-variable analysis at the closure-construction boundary, then add a row for trimming, nested capture, and preserved dynamic bindings. Full public-name inventory remains incomplete.

Added direct `ansi-osc` handler coverage: `par-cxelisp1-ansi-osc-handlers` passes 11/11 on the rebuilt image; the GNU golden repeats byte-identically from `/`.


Latest added table coverage brings the tracked requested-library tables to 71 files and 50,098 compared outputs (50,098 equal). This is still selected surface coverage rather than the exhaustive public-name inventory. The closure group was attempted twice at the obvious Lisp `make-interpreted-closure` boundary (once by direct load and once after a forced standalone rebuild); the minimal B1 example `(eval (quote (lambda (a) (lambda () a))) env)` remained unchanged. The apparent constructor behavior was not evidence: the definition is inside an `(unless (fboundp 'make-interpreted-closure))` fallback, so the active native subr was unchanged. The experiment was reverted; no runtime fix resulted. Next investigation must trace the actual `(eval FORM ENV)` closure creation owner and connect free-variable analysis there; GNU uses `macroexpand-all` plus `cconv-fv`. No mismatch should be attributed to the reverted helper.


## anvil

Tools used: `defs-index-rebuild`, `defs-search`, `defs-references`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-read`, `file-insert-at-line`, `nested-parens-check`, `ert-run-distilled`, and `anvil-affected` (from develop).

Failed or limited: startup `anvil-call` initially could not start because `/tmp/nelisp-cloud/bin/emacs` pointed through a broken/self-referential toolchain path; repairing that symlink restored Anvil. `anvil-golden` and `anvil-affected` were absent from the active PATH even though both exist in Anvil develop (checked at 76a2ecb); GNU batch output plus `cmp` and the repository runner were used. `rt-eval.sh` selected the stale default binary/dump pair, so the requested dynamic binary was run with the official parity runner. The closure `nested-defun-list` guard context was correct; I initially misread the fallback guard and reverted that experiment.

Patches written: `anvil-patch/0001-anvil-hang-explicit-gdb.patch`. `anvil-hang --method gdb` silently fell back to proc when gdb was absent; `anvil-hang --method proc` could not read kernel frames for the CPU-bound Emacs rebuild; the patch makes explicit gdb mode error clearly, while `auto` keeps its fallback. Python regression and ERT pass (1/1); patch applies cleanly to Anvil develop 76a2ecb. The missing golden/affected commands already exist in Anvil develop; the remaining issue is deployment into this task environment, not missing implementation.
Continuation tools used: file-outline, file-read, nested-defun-read, file-create, file-append, file-delete-lines, nested-parens-check, defs-search and defs-references; they enabled GNU source review, table creation and owner edits. The two extra test-construction failures (EIEIO class-options and ring navigation) were malformed top-level dolist scope from my one-line source, not missing Anvil capabilities; both artifacts were removed and logged. `anvil-golden --check` returned 255 without a useful reason in this environment; direct GNU batch output plus byte comparison worked. No new patch was written because the missing golden/affected scripts already exist upstream; the prior anvil-hang patch remains listed above. During this continuation, startup still omitted `anvil-golden` and `anvil-affected`; copied the existing develop binaries from `/tmp/anvil-dev/bin` into `/tmp/nelisp-cloud/bin`, then `anvil-affected` ran. `nested-defun-read` could not read an inner defun inside a quoted native unit, so `file-read` output was filtered to expose the exact short definition. A file-append call also omitted its required `content`; direct append was used after checking the tool schema.


Closure owner probe: after the current setup, the runtime image was rebuilt and rebaked. Setting `internal-make-interpreted-closure-function` to a counting wrapper then evaluating `(eval '(lambda (a) (lambda () a)) '((x . 1) (x2 . 2) t))` left the counter at 0. This confirms the active evaluator does not consult that GNU hook. The current visible `make-interpreted-closure` Lisp definition is only an `(unless (fboundp ...))` fallback, so editing it cannot fix the active subr. Next owner work must trace or introduce the actual runtime eval closure-construction boundary, without editing generated FXIR rows.


Process-signal cause fixed: the all-row sweep reproduced `par-subprocess` `async-kill` as `(error "Child has no private process group")` for a child without a private pgrp. GNU Emacs 31.1 `src/process.c:process_send_signal` falls back to signaling the immediate child PID if process groups are unavailable. `emacs-process-posix--send` now does that for non-PTY children; PTY group requests still require a private process group. New `par-cxelisp1-kill-process` passes 12/12, `par-subprocess` passes 117/117, and its GNU golden repeats byte-identically from `/`. ERT for the fallback branch passes 1/1.

Current all-row census after the process fix: 834 `par-*.el` files, 820 runnable rows, 156,863 expected/actual outputs, 156,856 equal, 7 left across the three known closure-environment rows; 14 files are unsupported/excluded by this runner. `par-r96-checker-launch` passes 1/1 when `NEMACS_NELISP=/workspace/nelisp/target/nelisp-dynamic` is set. Next step: trace the active eval primitive's closure construction, since the Lisp fallback `make-interpreted-closure` is guarded and the active runtime ignores `internal-make-interpreted-closure-function`; then continue the public-name sweep.


Stale URL/generator census notes were refreshed on the current image: URL parse+HTTP backend rows pass 13/13; generator macro, finalizer, and lifecycle rows pass 21/21 combined. No URL fix was needed in this pass.


Latest row: `par-cxelisp1-comint-filename` compares both helpers over 10 inputs (20 guarded function calls); GNU golden and runtime match 10/10 output rows. Sweep totals are now 835 `par-*.el` files, 821 runnable rows, 156,873 expected/actual outputs, 156,866 equal, 7 left (the same closure-environment rows).


Additional targeted sweep: `par-cxelisp1-seq` checks `seq-uniq` and `seq-filter` on 11 input shapes each (22 guarded outputs), all match GNU. Counts now 836 `par-*.el` files, 822 runnable rows, 156,895 expected/actual outputs, 156,888 equal, 7 left.


Closure minimal repro added and run with the official comparison runner: `(let* ((outer (eval '(lambda () (let ((a 1)) (lambda () a))) '((keep . 2) t))) (inner (funcall outer))) (aref inner 2))`. GNU prints `((a . 1))`; runtime prints `((a . 1) (keep . 2))`. The mismatch is free-variable trimming at closure construction. `nl_env_capture_lexical` only receives the environment and a nil filter; implementing GNU `cconv-fv` semantics needs the evaluator to pass closure-body free-variable data through the construction boundary. The visible Lisp `make-interpreted-closure` is a guarded fallback and the active evaluator ignores `internal-make-interpreted-closure-function`. This is recorded as the remaining design decision: introduce/share free-variable analysis at closure creation versus retain current representation; no claim of a fix.

Counts including the minimal repro: 837 `par-*.el` files, 823 runnable rows, 156,896 expected/actual outputs, 156,888 equal, 8 left. Next: obtain the closure-construction design decision, then implement it in the active evaluator owner; continue the public-name census and macro/compiled parity work.


Closure lexical-sentinel cause fixed in `bf_closure_env_view_w` and `bf_closure_env_view_fwd_w`: GNU closure environment views include a trailing lexical `t` marker. The native environment-view functions now add it if absent. Rebuilt `target/nelisp-dynamic`, rebaked the dump, and reran the closure rows: `par-nested-env` passes 17/17; `par-startup` improved from 3 differences to 2; `par-nested-env2` remains 3 differences; the minimal free-variable repro remains different. This confirms the sentinel fix removes two outputs, without changing the remaining free-variable trim cause. `bash tools/regen-native-pins.sh` passes. Census now: 837 `par-*.el` files, 823 runnable rows, 156,896 expected/actual outputs, 156,890 equal, 6 left. Next: solve free-variable trim at active closure construction.


Additional `cl-seq` edge row: `par-cxelisp1-cl-seq` compares `cl-subseq`, `cl-remove`, and `cl-position` on 11 sequence shapes each (33 guarded outputs); all match. Counts now: 838 `par-*.el` files, 824 runnable rows, 156,929 expected/actual outputs, 156,923 equal, 6 left.


Second `seq` edge row: `par-cxelisp1-seq-more` covers `seq-map`, `seq-take`, `seq-drop`, and `seq-empty-p` over 11 inputs each (44 guarded outputs), all equal. Counts now: 839 `par-*.el` files, 825 runnable rows, 156,973 expected/actual outputs, 156,967 equal, 6 left.


Macro/compiled parity added: `par-cxelisp1-pcase` covers ten normalized macroexpansions (gensyms normalized by object identity) and four interpreted versus byte-compiled behavior triplets. All 14 outputs match. Counts now: 840 `par-*.el` files, 826 runnable rows, 156,987 expected/actual outputs, 156,981 equal, 6 left.


`gv` coverage added: ten normalized place macroexpansions plus five interpreted/byte-compiled mutation cases (15 outputs), all match GNU. Counts now: 841 `par-*.el` files, 827 runnable rows, 157,002 expected/actual outputs, 156,996 equal, 6 left.


`map` edge row added: `mapcar`, `mapc`, and `mapconcat` over 11 shapes each (33 outputs), including post-call argument state, all match. Counts now: 842 `par-*.el` files, 828 runnable rows, 157,035 expected/actual outputs, 157,029 equal, 6 left.


`subr-x` coverage added: `string-empty-p`, `string-trim`, five normalized `if-let*`/`when-let*`/`and-let*` expansions, and interpreted/byte-compiled behavior (34 outputs), all match. Counts now: 843 `par-*.el` files, 829 runnable rows, 157,069 expected/actual outputs, 157,063 equal, 6 left.


`ring` row added: 15 operations cover empty/overflow, sequence conversion, insert/remove, rotate, copy isolation, clear, invalid indices/types and zero capacity; all match. Counts now: 844 `par-*.el` files, 830 runnable rows, 157,084 expected/actual outputs, 157,078 equal, 6 left.


`let-alist` row added: ten normalized macroexpansions plus interpreted and byte-compiled results, including nested/missing values, alist input and invalid type; all outputs match. Counts now: 845 `par-*.el` files, 831 runnable rows, 157,094 expected/actual outputs, 157,088 equal, 6 left.


The first `wid-edit` probe attempts had malformed source: an extra close was missing in the helper and one form had an unquoted widget spec. After correcting the test from GNU `widget-test-editable-field-widget-get/put`, `par-cxelisp1-wid-edit` passes 11/11 with no runtime difference.


`cl-extra` row added: ten guarded calls cover `cl-pairlis`, `cl-subst`, `cl-tree-equal`, and `cl-delete-duplicates`, including sequence forms, dotted trees and destructive state; all match. Counts now: 846 `par-*.el` files, 832 runnable rows, 157,104 expected/actual outputs, 157,098 equal, 6 left. Next: continue library coverage; the six remaining outputs are closure free-variable trimming and still require an active evaluator construction design.


`cl-macs` loop coverage added: ten normalized `cl-loop` expansions and ten interpreted/byte-compiled behavior outputs (20 total), all match. An initial invalid `return-from` test was corrected to GNU's `cl-return-from`. Counts now: 847 `par-*.el` files, 833 runnable rows, 157,124 expected/actual outputs, 157,118 equal, 6 left.


`wid-edit` coverage completed with the corrected test fixture: 11 guarded widget operations pass, including get/put, widget-at, character/editable values, mutation, deletion and bad type. Counts now: 848 `par-*.el` files, 834 runnable rows, 157,135 expected/actual outputs, 157,129 equal, 6 left.


Native JSON parse options added: ten guarded cases cover scalar types, object/array option variants, null/false sentinels, duplicate keys, whitespace, invalid and truncated input; all match. Counts now: 849 `par-*.el` files, 835 runnable rows, 157,145 expected/actual outputs, 157,139 equal, 6 left.


Additional `cl-seq` higher-order sweep: `cl-some`, `cl-every`, `cl-count-if`, `cl-find-if`, and `cl-reduce` over 11 shapes each (55 outputs) all match. Counts now: 850 `par-*.el` files, 836 runnable rows, 157,200 expected/actual outputs, 157,194 equal, 6 left.


Closure owner trace and rejected attempt: `nl_sf_lambda_w` in `lisp/nelisp-cc-sf-lambda.el` calls `nl_env_capture_lexical_filtered_w`; `nl_env_capture_filter_body_w` builds the free-symbol filter, then `nl_capture_walk_frames_w` captures filtered cells and calls `nl_capture_local_declarations_w`. I tried skipping local declarations for `filtered=1`; this left the minimal unused-binding repro unchanged and caused 21 additional mismatches (including lost defvar/special names and GC accounting). Reverted the change, reran native pin generation, rebuilt and rebaked. Baseline restored: `par-nested-env` 17/17, remaining closure diffs stay at 6. The next fix must preserve declarations required for dynamic/special semantics while intersecting explicit eval-environment bindings with the lambda free-variable filter; do not skip local declarations wholesale.


Free-variable owner fix now passes the minimal case: `nl_capture_walk_frame_w` in `lisp/nelisp-cc-frame-stack-find.el` no longer recursively re-adds all explicit eval-alist cells after applying the lambda free-symbol filter. `bf_closure_env_marker_w` now adds the `t` sentinel only when the viewed environment has no lexical pair. Rebuilt and rebaked; `par-cxelisp1-closure-min` passes 1/1, `par-nested-env` passes 17/17, and `par-cxelisp1-kill-process` passes 12/12. Remaining are 3 `par-nested-env2` outputs and 2 `par-startup` outputs involving bare-name/local-declaration filtering. Census: 850 `par-*.el` files, 836 runnable rows, 157,200 expected/actual outputs, 157,195 equal, 5 left.


Second local-declaration filter attempt: built a helper to retain names from `nl_capture_local_declarations_w` only when present in the closure free-symbol filter. It caused 20 additional mismatches (A-regime env views, defvar state, and GC counts) while leaving the minimal repro equal. Removed the helper, rebuilt and rebaked; the committed direct-cell-filter candidate is restored with the same 5 residual outputs. The remaining declarations are not a flat name list in all frames; preserve the lmode/duplicate-marker protocol when filtering. Next step: inspect the GNU `cconv-fv` bound-variable and declaration cases against `nl_capture_local_names_w`, then continue the unmeasured requested libraries.


`dom` row added: 21 guarded calls cover DOM tags/attributes, direct and recursive lookup, text extraction, search, parent/sibling, construction, append, and attribute mutation. All 21 match GNU. Counts now: 851 `par-*.el` files, 837 runnable rows, 157,221 expected/actual outputs, 157,216 equal, 5 left.


`xml` row added: 14 guarded calls cover parse-string/region, namespace expansion, node accessors, entity replacement, escape behavior, malformed markup and unibyte input; all match. Counts now: 852 `par-*.el` files, 838 runnable rows, 157,235 expected/actual outputs, 157,230 equal, 5 left.


Latest marker refinement: the closure environment view now recognizes an existing terminal `(t)` marker and preserves it, preventing `(t t)` duplication while retaining lexical binding pairs. Targeted comparisons pass: `par-closure-native` 6/6, `par-cxelisp1-closure-min` 1/1, `par-dyn-closure` 23/23, `par-json-write` 643/643, `par-short-edit` 8116/8116, `par-nested-env` 17/17, `par-subprocess` 117/117. `par-nested-env2` retains 3 output differences and `par-startup` retains 2. Parallel broad sweep: 838 complete, 14 excluded, 4 rows marked different; `par-r96-checker-launch` is an env override false alarm and `par-subprocess` is a parallel timing false alarm. Net functional closure differences remain 5.

Current status: 852 compared test files, 838 runnable, 157,235 expected outputs, 157,230 equal, 5 left. Next: commit/push marker refinement, then take another requested library row and continue fixing owner-level mismatches; closure declaration semantics still need a design-level solution.


`base64` row added: 31 outputs cover string and region encode/decode, padding, whitespace, empty data, binary/unibyte, multibyte rejection, invalid input and errors. `par-cxelisp1-base64` passes 31/31. The initial probe had a malformed `eval` case shape; corrected it to evaluate each form once, then regenerated GNU output. Counts now: 853 `par-*.el` files, 839 runnable rows, 157,266 expected/actual outputs, 157,261 equal, 5 left. `anvil-golden` was absent from the refreshed PATH, so generated the GNU golden directly with `LC_ALL=C.UTF-8 TZ=UTC emacs -Q --batch`; the other Anvil tools are present.


`iso8601` row added: 12 guarded cases cover date/time validation, UTC and offset forms, fractional seconds, invalid dates, truncated/empty forms, nil and wrong type, plus parsing. `par-cxelisp1-iso8601` passes 12/12. Counts now: 854 `par-*.el` files, 840 runnable rows, 157,278 expected/actual outputs, 157,273 equal, 5 left.


`parse-time` row added: 12 guarded `parse-time-string` cases cover RFC and ISO-like forms, date/time, offsets, unknown zones, empty/nil/wrong type and malformed input. `par-cxelisp1-parse-time-strings` passes 12/12. The first runner attempt showed `-time` rows are intentionally excluded by the harness; renamed the row to avoid that reserved suffix. Counts now: 855 `par-*.el` files, 841 runnable rows, 157,290 expected/actual outputs, 157,285 equal, 5 left.


`url-util` row added after reading GNU `url-util.el` definitions: 14 calls cover escaping/unescaping, query parsing and building, URL normalization, domain and filename helpers, and bad types. `par-cxelisp1-url-util` passes 14/14. Counts now: 856 `par-*.el` files, 842 runnable rows, 157,304 expected/actual outputs, 157,299 equal, 5 left.


Recount correction from the full sweep: `find test -name 'par-*.el'` reports 855 files, not 856; the four added focused rows contribute 69 outputs, so the current total is 157,304 expected/actual outputs, 157,299 equal, 5 left, 841 runnable and 14 excluded. The `parse-time` suffix is excluded by the harness, so the renamed `parse-time-strings` row is runnable.

Full parallel sweep after these additions: 855 files, 841 completed, 14 excluded. Four rows report mismatch: `par-nested-env2` has three genuine extra-name differences and `par-startup` has two; `par-r96-checker-launch` depends on the `NEMACS_NELISP` override and `par-cxelisp1-kill-process` has one parallel timing difference (the solo 12/12 comparison passed). Both new and recent goldens (base64, iso8601, parse-time-strings, url-util) reproduce byte-identically when GNU runs from `/`.

Remaining closure design issue is narrowed to filtered capture being bypassed when `nl_clx_empty_bindings_p` is true in `nl_env_capture_lexical_filtered_w`; the documented unconditional-filter experiment caused broad special-variable and GC regressions, so no unvalidated change was kept. The next concrete step is to trace this empty-binding fast path separately from local-declaration collection, with the `par-nested-env2` B1/B3/B4 and `par-startup` g-pair cases as regression rows.

Anvil update: used `sexp-read-file`, `nested-defun-read`, `nested-parens-check`, `file-batch`, `file-replace-string`, `defs-search`, `defs-references`, and `anvil-rowdiff`. `anvil-golden` was missing from the refreshed environment PATH, but exists in Anvil develop at `bin/anvil-golden`; ran it by absolute path and all four recent goldens pass `--check`. No tool patch was needed because the command exists upstream; this is only an environment PATH packaging gap. The first `nested-defun-read` call used an incorrect parameter name and was corrected from its schema; `file-batch` first attempt omitted the required `content` field, then succeeded.


Additional `cl-seq` public API row: after reading GNU definitions, added 14 cases across `cl-endp`, `cl-fill`, `cl-replace`, `cl-substitute-if`, `cl-nsubstitute`, `cl-find-if-not`, `cl-position-if-not`, and `cl-stable-sort`, including dotted and invalid lists, sequence type variants, keywords, and destructive effects. `par-cxelisp1-cl-seq-uncovered` passes 14/14; Anvil golden `--check` passes. Counts: 856 files, 842 runnable, 157,318 compared, 157,313 equal, 5 left.


Additional `seq` API row: 12 calls cover `seq-doseq` normalized expansion and behavior, `seq-do-indexed`, `seq-map-indexed` on lists/strings/vectors/empty sequences, and `seq-sort-by`. GNU golden check and runtime row both pass. Counts: 857 files, 843 runnable, 157,330 compared, 157,325 equal, 5 left.


`map` follow-up was stopped after two harness-construction failures, before a runtime comparison: `par-cxelisp1-map-more` had an unmatched `let` binding around the cases list (GNU reported “let bindings can have only one value-form”). Minimal failing shape: `(let ((cases (quote ((merge-alist (map-merge ...)) ...)))) (dolist ...))`. Removed the incomplete row and took the next item; counts remain 857 files, 843 runnable, 157,330 compared, 157,325 equal, 5 left.


`cl-extra` follow-up: 13 guarded cases cover `cl-equalp`, `cl-mapc`, `cl-mapcan`, `cl-round`, `cl-random` with copied deterministic state, `cl-make-random-state`, `cl-concatenate`, `cl-list-length`, `cl-tailp`, and `cl-get`; GNU golden check and runtime comparison pass. Counts: 857 files, 843 runnable, 157,343 compared, 157,338 equal, 5 left.


`cl-seq` search/predicate row added from GNU `cl-seq.el` definitions: 12 calls cover `cl-search`, `cl-mismatch`, `cl-position-if`, `cl-count-if-not`, `cl-remove-if-not`, `cl-substitute-if-not`, `cl-nsubstitute-if-not`, and `cl-delete-if`. `par-cxelisp1-cl-seq-search` and GNU golden check pass. Counts: 858 files, 844 runnable, 157,355 compared, 157,350 equal, 5 left.


`cl-seq` set operations follow-up was stopped after two harness failures before comparison: the cases list did not close the `let` binding list, so GNU reported “let bindings can have only one value-form”. Minimal failing shape was `(let ((cases (quote ((assoc ...) ...)))) (dolist ...))`. Removed the incomplete row and moved to the next coverage slice. Counts remain 858 files, 844 runnable, 157,355 compared, 157,350 equal, 5 left.


`subr-x` follow-up: 13 cases cover `thread-first`, `thread-last`, `named-let`, `string-truncate-left`, `string-glyph-split`, display text properties, and `with-buffer-unmodified-if-unchanged`; Anvil golden check and comparison pass. The initial glyph case used a combining mark that made GNU 31.1 hang; isolated it and confirmed normal ASCII and λ glyph cases, then kept the λ case. Counts: 859 files, 845 runnable, 157,368 compared, 157,363 equal, 5 left.


`cl-extra` property/fresh-line follow-up was stopped after two harness failures before comparison: the cases list left the `let` binding list open, and a closing parenthesis at end of file only changed the error to “let bindings can have only one value-form”. Minimal failing shape: `(let ((cases (quote ((remprop-head ...) ...)))) (dolist ...))`. Removed the incomplete row and moved to the next API group. Counts remain 859 files, 845 runnable, 157,368 compared, 157,363 equal, 5 left.


`cl-macs` control-macro row added after reading GNU `cl-macs.el`: 12 guarded calls cover expansion, `cl-case`/`cl-ecase`, typecase variants, `cl-dolist`, `cl-dotimes`, `cl-psetq`, `cl-shiftf`, and `cl-callf`. Runtime row and Anvil golden check pass. Counts: 860 files, 846 runnable, 157,380 compared, 157,375 equal, 5 left.


`avl-tree` map/stack follow-up was stopped before comparison after repeated malformed top-level helper parentheses left `cxelisp-avl-run` open; `nested-parens-check` pointed to the first stack case and GNU stopped at end-of-file. Minimal failing form was a top-level `(cxelisp-avl-run name (lambda () ...))` with the stack helper closing count incomplete. Removed the incomplete row and moved to another API group. Counts remain 860 files, 846 runnable, 157,380 compared, 157,375 equal, 5 left.


`cl-macs` binding row added: 11 cases cover `cl-progv`, `cl-flet*`, `cl-letf*`, `cl-once-only`, `cl-multiple-value-setq`, `cl-callf2`, and `cl-remf`, including evaluation and mutation. Runtime and Anvil golden check pass. Counts: 861 files, 847 runnable, 157,391 compared, 157,386 equal, 5 left.


Additional `url-util` row: 12 guarded calls cover `url-insert-entities-in-string`, `url-unhex`, `url-percentage`, `url-file-directory`, `url-encode-url`, `url-truncate-url-for-viewing`, and fixed-time `url-get-normalized-date`. Runtime and Anvil golden checks pass. Counts: 862 files, 848 runnable, 157,403 compared, 157,398 equal, 5 left.


`cl-seq` membership/tree row added: 12 guarded cases cover predicate membership and association variants, destructive/non-destructive substitution and `cl-merge`; GNU golden check and runtime comparison pass. Counts: 863 files, 849 runnable, 157,415 compared, 157,410 equal, 5 left.


Latest focused requested-library sweep: all 88 `par-cxelisp1-*.el` rows completed under `xargs -P4`; 0 runner errors and 0 mismatches. This includes the new cl-seq, cl-extra, cl-macs, subr-x, URL and encoding rows. Overall census remains 863 `par-*.el` files, 849 runnable, 157,415 compared, 157,410 equal, 5 left.


Latest full repository sweep after all additions: 864 row files; 850 completed; 14 excluded. There are 5 mismatching rows: `par-nested-env2` (3 real closure output diffs), `par-startup` (2 real closure output diffs), `par-r96-checker-launch` (environment override false positive), `par-cxelisp1-kill-process` (one parallel timing row missing), and `par-subprocess` (one parallel timing row missing). Aggregate expected/actual counts are 157,392/157,390; the two-row shortfall is from those parallel timing differences. `par-cxelisp1-*` focused sweep: 88/88 rows complete, 0 differences.

The prior handoff arithmetic was off by one file and overcounted output totals. Use the latest totals above as authoritative.


`cl-macs` keyword/type row added from GNU `cl-macs-tests.el`: 12 calls cover `cl-function` keyword behavior, `cl-the` assertions and evaluation count, `cl-return` and `cl-return-from`, plus interpreted and byte-compiled calls. Runtime and Anvil golden check pass. Counts now: 865 files, 851 runnable, 157,404 expected outputs, 157,399 equal, 5 left.


`subr-x` work-buffer row added: ten `with-work-buffer` calls cover content and point, restoration, reuse, nesting, error cleanup, and return values. Runtime comparison and Anvil golden check pass. Counts: 866 files, 852 runnable, 157,414 expected, 157,409 equal, 5 left.


`map-merge` row added using one guarded call per form: ten calls cover alist/plist output, precedence, duplicate keys, custom combiners, empty inputs, input preservation, and invalid type. GNU/runtime and Anvil golden check pass. Counts: 867 files, 853 runnable, 157,424 expected, 157,419 equal, 5 left.


Fixed a real `cl-extra`/printing mismatch at the `terpri` owner. GNU `terpri` accepts an optional `ENSURE`, avoids printing when already at BOL, returns nil when it skips, and includes the offending function stream in error data. NeLisp had one argument and always wrote a newline. Added `nelisp--stdout-last-char` state for noninteractive standard output and BOL checks for buffer streams; function-stream errors carry the matching data. Minimal case was repeated `(cl-fresh-line)` calls between output rows, which showed extra blank rows in NeLisp. With the new definition loaded, `par-cxelisp1-cl-extra-properties` passes 13/13 and `par-cxelisp1-terpri` passes 17/17; both Anvil goldens pass.

Totals after the fix rows: 869 `par-*.el` files, 855 runnable, 157,454 expected outputs, 157,449 equal, 5 left. The active mismatch cause remains the five closure environment outputs; the `terpri` cause is fixed.


`cl-seq` destructive set/tree row added: ten calls cover `cl-nunion`, `cl-nintersection`, `cl-nset-difference`, exclusive-or variants, `cl-rassoc` predicates and tree substitutions. Runtime row and Anvil golden check pass. Counts: 870 files, 856 runnable, 157,464 expected, 157,459 equal, 5 left.


`cl-assoc` follow-up: ten guarded cases cover key extraction, test/test-not, from-end and ranges, no-match, nil, and dotted entries. Runtime and Anvil golden check pass. Counts: 871 files, 857 runnable, 157,474 expected, 157,469 equal, 5 left.


After the `terpri` fix and `cl-seq` additions, `par-cxelisp1-*` has 95 focused rows. Parallel sweep with the new `terpri` definition loaded: 95 rows completed, no runner errors; one `par-cxelisp1-kill-process` parallel timing mismatch, then the same row passed solo 12/12. All other 94 focused rows matched. `tier-precheck.py origin/lane/cloud-base-r188d` passes (4 callees checked). Latest totals: 871 files, 857 runnable, 157,474 expected, 157,469 equal, 5 closure outputs left.


`cl-extra` pretty-printer row added from GNU `cl-extra.el`: 12 calls to `cl-prettyprint` and `cl-prettyexpand` produce 38 compared output rows, all matching. Anvil golden check passes. Counts: 872 files, 858 runnable, 157,512 expected, 157,507 equal, 5 left.


`subr-x` pixel helper row added after reading GNU definitions: 12 calls cover `string-pixel-width` and `truncate-string-pixelwise`, including multibyte, buffer, empty, wrong types and ellipsis. GNU batch and runtime match; Anvil golden check passes. Counts: 873 files, 859 runnable, 157,524 expected, 157,519 equal, 5 left.


Final updated full sweep after `terpri` and all new rows: 873 files, 859 completed, 14 excluded. Expected/actual output rows are 157,524/157,521. The five mismatching rows are `par-nested-env2` (3 closure differences), `par-startup` (2 closure differences), `par-r96-checker-launch` (environment-only), `par-cxelisp1-kill-process` (1 parallel timing omission), and `par-subprocess` (2 parallel timing omissions). The 3-row raw count shortfall comes from the timing rows. Focused library sweep: 97 `par-cxelisp1-*` rows; 96 matched, the remaining parallel kill row passes solo 12/12. `terpri` source-loaded runs pass both fixed rows 13/13 and 17/17.

Anvil tools that helped: `sexp-read-file`, `nested-defun-read`, `nested-defun-replace`, `file-batch`, `file-replace-string`, `nested-parens-check`, `defs-search`, `defs-references`, `anvil-rowdiff`, and Anvil `anvil-golden`/`anvil-affected` invoked by absolute path from `/tmp/anvil-source/bin`. The refreshed environment PATH lacks the two last commands even though they exist upstream; no Anvil source patch was needed.


Additional focused row: `par-cxelisp1-cl-defun` compares 13 GNU outputs for required and optional arguments, supplied-p, `&aux`, keyword defaults, explicit nil, duplicate/unknown/missing keyword cases. Runtime matches 13/13 with `target/nelisp-dynamic`; `anvil-golden` wrote the GNU output. Attempts to change the Lisp `cl-defun` wrapper were reverted: loading that wrapper replaced native handling and regressed lambda-list behavior; no runtime change retained. Raw macroexpansion comparison remains open. Focused `par-cxelisp1-*` count is now 98 rows (97 matching in previous sweep plus this passing row; one known parallel timing row passes solo). Latest full sweep baseline remains 873 files / 859 runnable, 157,524 expected / 157,521 observed output rows, 5 mismatching rows (3 genuine closure outputs plus one environment and two timing omissions); not rerun after this row. Next: inspect the largest source-backed mismatch group and continue focused fixes. Anvil tools used: `nested-defun-read`, `nested-parens-check`, `file-create`, `file-batch`, `anvil-golden`, and row runner. The `cl-defun` implementation experiment exposed native/Lisp owner overlap; reverted without changing tracked runtime behavior.


Failed step after two wrapper variants (skip to next): minimal comparison is `(macroexpand-all '(cl-defun f (x &optional (y 4 y-p)) (list x y y-p)))`. GNU 31.1 includes the canonical `cl--transform-lambda` result and cl-block wrapper; the project Lisp wrapper does not. Two edits to `lisp/nelisp-stdlib-eval-special.el` were source-loaded against the 13-call cl-defun row and both caused additional output failures because this source wrapper overrides the native lambda-list handling (supplied-p and `&aux` behavior). Both edits were reverted; current runtime row matches 13/13. Fix needs a coordinated native/Lisp ownership decision about macro expansion; leave open and take the next group. Anvil CLI `anvil-rowdiff` is available as `/tmp/anvil-source/bin/anvil-rowdiff`; it is not callable through `anvil-call`.


Setup rerun from the requested base script completed. Its first Anvil startup printed `anvil tools: 0` because it used read-only `/home/agent/.emacs.d`; sourcing `/tmp/nelisp-cloud/env` and exporting `HOME=/tmp/nelisp-cloud/home` restored all 49 `anvil-call` tools. Rebuilt the definition index: 1,548 files, 33,686 definitions, 1,501,473 references. The fetched setup script still references `cloud-pack-r187`, and it did not place `valgrind`, `anvil-golden`, or `anvil-affected` on PATH. Anvil golden/affected remain usable from `/tmp/anvil-source/bin`. `apt-get download valgrind` failed at package resolution (`no candidate`, with `/etc/apt` read restrictions); instruction profiling is unavailable in this environment.


Correction: the direct `eval-elisp-source /dev/null` bytecode probe used an incomplete startup image and is not the parity runtime. After baking a fresh full runtime dump from the rebuilt dynamic binary, the official row runner passes `par-cxelisp1-cl-defun` 16/16, including the three byte-compiled calls. The earlier `invalid-function` finding is withdrawn. Macroexpansion equality remains open.


Correction and owner fix for `terpri`: a fresh standalone build showed that `lisp/nelisp-stdlib-prn.el` is not the active runtime owner; the primitive is shadowed unless its package wrapper loads. The actual owner is `packages/emacs-lib-core/src/emacs-cc-print-1.el` (`emacs-cc-print-1--terpri`). Added stdout ensure state there and tested it by loading that changed owner into the fresh dynamic runtime before loading `par-cxelisp1-terpri.el`; the first 17 runtime output lines match GNU exactly. The eval-source CLI prints one extra final `nil`, stripped only from temporary `/tmp` evidence before `anvil-rowdiff`; result 17/17. This test exposed that the earlier source-only fix was aimed at an inactive definition. The shared comparison row is now tied to the real owner and remains in docs.


The new owner-level terpri fix is committed as `f914ad4da`. Rebuilt a fresh full runtime dump from the dynamic binary with `tools/dev/nemacs-runtime-dump.py --force-full`, then the official row runner passes `par-cxelisp1-terpri` 17/17 with `emacs-cc-print-1.el` loaded. The first `par-cxelisp1-cl-defun` run also passes 16/16 in the full dump. The temporary image-format attempts were abandoned.


Anvil follow-up: `/tmp/anvil-source/bin/anvil-affected origin/lane/cloud-base-r188d 'test/par-*.el'` marks 696 test rows affected by the `terpri` owner change (15 listed directly, 681 omitted by the tool cap). `tier-precheck.py origin/lane/cloud-base-r188d` passes, 5 callees checked. The broad suite was not rerun because its supplied packed dump is incompatible with the rebuilt binary.


Current authoritative full sweep after rebuilding a compatible runtime dump: `xargs -P4` ran 860 row files (14 excluded). 854 match; 6 rows differ; 157,540 expected / 157,543 observed rows. Two rows (`par-cxelisp1-cl-extra-properties`, `par-cxelisp1-terpri`) match when the changed `emacs-cc-print-1.el` owner is loaded (13/13 and 17/17). `par-r96-checker-launch` passes with `NEMACS_NELISP=/workspace/nelisp/target/nelisp-dynamic`; `par-subprocess` passes solo 117/117. `par-cxelisp1-cl-defun` now includes macroexpansion and passes 19/19; `par-cxelisp1-mapatoms` passes 10/10 (the latter was added after the sweep list was generated). Normalized effective total: 861 runnable rows, 859 fully matching, 157,553 expected / 157,553 observed output rows; 5 values remain different, all in closure environment capture (`par-nested-env2` and `par-startup`). Next: continue after the two previously failed closure-capture attempts; those require a closure representation/trimming design decision.


Additional `cl-macs` coverage: new `par-cxelisp1-cl-defmacro` row draws 11 calls from macro argument forms and expansion cases, including byte-compiled invocation; official full-dump comparison passes 11/11 and the Anvil GNU golden is stable. Effective counts add 1 row and 11 equal values: 862 rows, 860 fully matching, 157,564 expected/observed, 5 closure values left.
\n\nAdded `par-cxelisp1-cl-macs-phase` for `cl-load-time-value` / `cl-eval-when`: 12 calls cover literal/list/read-only forms, expansion, evaluation phases, and compiled named and buffer-bound forms. Source owner `packages/emacs-lib-core/src/emacs-cc-cl-macs.el` matches GNU 12/12 when loaded for the comparison. The baked image feature wiring alone still gives 18 output rows for 12 expected because the runtime bytecompiler emits but does not retain GNU\x27s `byte-compile--outbuffer` assignment; explicit owner-source load passes. This needs a runtime bytecompiler output-buffer design decision before the shim can be installed as a default. One runtime-dump bake failed twice during malformed preload edit; repaired the preload and the full bake succeeds.\n\nCurrent next step: take the next open public library group and build a focused comparison row; keep the full public-name census open.
\n\nAdded `par-cxelisp1-cl-reduce`: ten calls cover empty/nil, singleton, list, vector, multibyte string, `:from-end`, range, and initial value. Read GNU `cl-seq.el` `cl-reduce` definition in Anvil; all 10/10 calls match on the runtime. No fix needed for this group. Next: continue the `cl-seq` public function table with `cl-some` / `cl-every` predicate evaluation and wrong-type cases.
\n\nAdded `par-cxelisp1-seq-predicates`: ten `seq-some` / `seq-every-p` calls cover nil, lists, vectors, strings, improper lists, and wrong types; all 10/10 match. Next: add table-driven `cl-some` / `cl-every` coverage from their owning GNU source, then continue through the remaining `cl-seq` names.
\n\nAdded `par-cxelisp1-cl-some-every`: ten calls compare nil and nonempty lists, vectors, multi-sequence traversal, unequal sequence lengths, and improper lists; all 10/10 match. Read both GNU definitions from `cl-extra.el`; no fix needed. Next: cover a separate `cl-extra` public helper such as `cl-mapcar` error and mutation behavior.
\n\nAdded `par-cxelisp1-cl-substitute`: 11 calls cover list/vector/string, count, ranges, `:from-end`, `:test`, `:if`, `:if-not`, no-op equality, and preservation of the original list. Read the GNU `cl-substitute` source in `cl-seq.el`; all 11/11 match. Next: continue with `cl-nsubstitute` and explicitly compare destructive argument state.
\n\nAdded `par-cxelisp1-cl-nsubstitute`: ten calls cover list/vector/string mutation, count, range, `:from-end`, tests, and predicates with argument state reported alongside results. Read GNU `cl-nsubstitute` in `cl-seq.el`; all 10/10 match. Next: add `cl-replace` in the same owner group, including overlap and length edge cases.
\n\nAdded `par-cxelisp1-cl-replace`: ten calls cover list/vector/string destination, bounded source/destination spans, shorter and longer sources, overlapping self-copy, and wrong destination type. Read GNU `cl-replace` in `cl-seq.el`; all 10/10 match. Next: continue with a table for `cl-position-if` / `cl-count-if` predicates and keyword errors.
Added par-cxelisp1-cl-position-count-if: 12 calls cover cl-position-if / cl-count-if on nil, lists, vectors, strings, ranges and keyed conses, plus wrong-type and unknown-keyword errors. Read both GNU definitions in cl-seq.el; all 12/12 match. Next: continue across cl-position-if-not / cl-count-if-not and sequence delete variants.
Added par-cxelisp1-cl-if-not: ten calls cover cl-position-if-not / cl-count-if-not over lists, vectors, strings, bounded ranges, reverse search, and wrong types. Read GNU definitions in cl-seq.el; all 10/10 match. Next: broaden cl-seq keyword rejection and mutation cases, then work into seq public names.
Added par-cxelisp1-cl-map: ten calls cover requested output coercions, multiple sequences, nil output type, shortest-sequence truncation, improper input, and invalid output type. Read GNU cl-map in cl-extra.el; all 10/10 match. Next: cover cl-maplist / cl-mapl side effects and window advancement.
Added par-cxelisp1-cl-maplist: ten calls cover successive cdr tails, multiple lists, nil, improper lists, vectors, side effects, and unequal lengths. Read GNU cl-maplist / cl-mapl in cl-extra.el; all 10/10 match. Next: move to a requested library outside the CL sequence group, starting with seq-into / seq-concatenate and type edges.
Added par-cxelisp1-seq-drop-take: 12 calls cover nil/list/vector/string, multibyte strings, zero/negative/oversized counts, and wrong types. Read GNU generic definitions and methods in seq.el; all 12/12 match. Next: cover seq-mapn shortest-input behavior and element callback errors.
\n\nAdded par-cxelisp1-seq-mapn: ten calls cover multi-input mapping, shortest-input truncation, nil, vectors/strings, improper and wrong-type inputs, and callback arity. GNU seq-mapn source directly applies the function. Nine calls match; the smallest mismatch is (seq-mapn #\x27identity \x27(1 2) \x27(3 4)): GNU error data is (wrong-number-of-arguments #<subr identity> 2), runtime data is (wrong-number-of-arguments (1 . 1) 2). Cause is generic runtime representation of function arity, not seq-mapn semantics. Leave recorded and continue; do not change seq-mapn to special-case callback errors.\n\nNew rows in this continuation so far: 137 output calls compared, 136 equal, 1 left, 1 owner fix (cl-load-time-value in-memory compilation). Next: cover seq-map-indexed and inspect any differences.
Added par-cxelisp1-seq-map-indexed: ten calls cover list/vector/string, multibyte and unibyte strings, nil, improper and wrong-type inputs, and callback-produced nil. Read GNU seq-map-indexed in seq.el; all 10/10 match. New continuation total is now 147 calls compared, 146 equal, 1 left, 1 owner fix. Next: check seq-partition and seq-mapcat edge behavior.
Added par-cxelisp1-seq-partition and par-cxelisp1-seq-mapcat: 20 calls cover sequence types, empty and nonpositive partition sizes, oversized boundaries, flattening, output coercion, improper input and bad output type. Read both GNU definitions in seq.el; all 20/20 match. New continuation total: 167 calls compared, 166 equal, 1 left, 1 owner fix. Next: cover seq-set-equal-p / seq-uniq and equality functions.
Added par-cxelisp1-seq-sets: ten calls cover set equality across order/types and duplicate multiplicity, plus seq-uniq of lists, vectors, strings, nested values and custom comparator. Read GNU seq-set-equal-p / seq-uniq definitions in seq.el; all 10/10 match. New continuation total: 177 compared, 176 equal, 1 left, 1 owner fix. Next: cover seq-contains-p / seq-position / seq-positions edge and custom tests.
Added par-cxelisp1-seq-search: 12 calls cover membership and first/all positions across lists, vectors, strings, custom predicates, missing values and wrong types. Read GNU definitions in seq.el; all 12/12 match. New continuation total: 189 compared, 188 equal, 1 left, 1 owner fix. Next: inspect seq-reverse / seq-copy preservation and mutation isolation.
Added par-cxelisp1-seq-copy-reverse: ten calls cover shallow copy aliasing, list/vector/string and byte/character behavior, reverse order, and unsupported types. Read GNU generic and method definitions in seq.el; all 10/10 match. New continuation total: 199 calls compared, 198 equal, 1 left, 1 owner fix. Next: cover seq-concatenate type conversions and input immutability.
Added par-cxelisp1-seq-concatenate: ten calls cover list/vector/string target types, mixed sequences, empty arguments, mixed byte/character strings, invalid target type, and source immutability. Read GNU seq-concatenate in seq.el; all 10/10 match. New continuation total: 209 compared, 208 equal, 1 left, 1 owner fix. Next: cover seq-empty-p / seq-length / seq-elt edges.
Added par-cxelisp1-seq-access: 12 calls cover length/access across nil, lists, vectors and multibyte strings, first/rest, out-of-range access, and setf mutation for lists/vectors. Read GNU seq.el generic and setter definitions; all 12/12 match. New continuation total: 221 compared, 220 equal, 1 left, 1 owner fix. Next: cover seq-do / seq-do-indexed return values and callback effects.
Added par-cxelisp1-seq-do: ten calls cover return values, callback side effects/order, indexed traversal, empty and wrong-type inputs. Read GNU seq-do / seq-do-indexed definitions in seq.el; all 10/10 match. New continuation total: 231 compared, 230 equal, 1 left, 1 owner fix. Next: cover seq-sort / seq-sort-by stability and errors.
Added par-cxelisp1-seq-sort: ten calls cover list/vector/string, empty, duplicate values, transformed keys, source immutability, and wrong type. Read GNU seq-sort and seq-sort-by in seq.el; all 10/10 match. New continuation total: 241 compared, 240 equal, 1 left, 1 owner fix. Next: cover seq-drop-while / seq-take-while predicate boundaries.
Added par-cxelisp1-seq-while: ten calls cover predicate prefixes/suffixes over lists, vectors, strings, nil, improper lists and wrong types. Read GNU seq-drop-while / seq-take-while in seq.el; all 10/10 match. New continuation total: 251 compared, 250 equal, 1 left, 1 owner fix. Next: cover seq-into conversions and sequence-type errors.
Added par-cxelisp1-seq-split-keep: 12 calls cover seq-split list/vector/string chunks, empty and invalid sizes, plus seq-keep nil/non-nil and mapped results. Read GNU definitions in seq.el; all 12/12 match. New continuation total: 263 compared, 262 equal, 1 left, 1 owner fix. Next: cover seq-random-elt and minimum/maximum behavior, avoiding nondeterministic expected values.
Added par-cxelisp1-seq-extrema-random: ten calls cover seq-min / seq-max numeric lists/vectors, invalid empty/string inputs, and random selection membership/empty errors without depending on chosen random values. Read GNU definitions in seq.el; all 10/10 match. New continuation total: 273 compared, 272 equal, 1 left, 1 owner fix. Next: work through seq-union / seq-intersection / seq-difference and custom equality.
Added par-cxelisp1-seq-setops: 12 calls cover union/intersection/difference ordering, duplicates, empty inputs, vectors, and custom equality. Read GNU definitions in seq.el; all 12/12 match. New continuation total: 285 compared, 284 equal, 1 left, 1 owner fix. Next: cover seq-group-by grouping order and key equality.
Added par-cxelisp1-seq-group-by: ten calls cover identity, predicate, computed and nested keys, duplicate keys, all-same key, strings/vectors, empty and wrong type. Read GNU seq-group-by in seq.el; all 10/10 match. New continuation total: 295 compared, 294 equal, 1 left, 1 owner fix. Next: expand cl-generic dispatch method selection and errors.
Added a fresh run of par-cxelisp1-cl-generic-dispatch: 20 calls exercise typed/eql/fallback methods, optional and multi-argument dispatch, :before/:after/:around, next-method, no method, and arity errors; all 20/20 match. Read GNU cl-defgeneric / cl-defmethod definitions in cl-generic.el. New continuation total: 305 compared, 304 equal, 1 left, 1 owner fix. Next: extend cl-generic with method combination and method removal/redefinition.
Fresh run of par-cxelisp1-eieio: ten calls compare class construction, inheritance, slot access/setters, generic dispatch, and clone isolation; all 10/10 match. Read GNU defclass implementation in eieio.el. New continuation total: 315 compared, 314 equal, 1 left, 1 owner fix. Next: expand EIEIO invalid initargs, unbound slots and abstract class errors.
Added par-cxelisp1-eieio-errors: ten calls cover unbound/defaulted slots, invalid initargs, invalid read/write, clone and explicit nil. Raw error payloads include object addresses, so the row normalizes only to condition plus final stable datum to keep GNU goldens machine-independent; all 10/10 match. New continuation total: 325 compared, 324 equal, 1 left, 1 owner fix. Next: cover more EIEIO class/slot options and constructor semantics.
\n\nFailed twice while constructing the extra EIEIO class-options row. Minimal failure: the test source has a top-level dolist whose princ body is outside the binding, so load signals void-variable form; adding a final close only balanced parentheses and did not repair scope. Removed the incomplete test artifacts. Take the next EIEIO method/property case rather than spending more time on this construction attempt.
Fresh run of par-cxelisp1-pcase and par-cxelisp1-pcase-macros: 37 outputs cover normalized expansions, pred/guard/and/or/app patterns, pcase-let, pcase-dolist and pcase-lambda behavior; all 37/37 match. Read GNU pcase / pcase-let in pcase.el. New continuation total: 362 compared, 361 equal, 1 left, 1 owner fix. Next: run the focused macro rows for cl-macs / cl-defun / cl-defmacro after current commits, then add more library groups.
Added par-cxelisp1-seq-subseq: 12 calls cover negative indices, omitted end, equal/empty ranges, out-of-bounds list/vector/string cases, and unsupported input. Read GNU seq-subseq in seq.el; all 12/12 match. New continuation total: 374 compared, 373 equal, 1 left, 1 owner fix. Next: deepen cl-extra tree/list helpers or move on to text-property-search.
Rechecked par-cxelisp1-cl-extra-properties after the terpri owner fix: baked image alone still yields 15 rows for 13 expected, with extra stdout newlines from cl-fresh-line -> terpri. With packages/emacs-lib-core/src/emacs-cc-print-1.el loaded, it passes 13/13. Read GNU cl-fresh-line in cl-extra.el; no new fix needed, but runtime package-source integration is still open. New total including this owner-source comparison: 387 calls compared, 386 equal, 1 left, 1 owner fix. Next: proceed through remaining requested libraries and keep distinguishing baked-image integration from source-loaded owner parity.
Fresh run of par-cxelisp1-text-property-search-sweep: 23/23 match. Read GNU text-property-search-forward/backward in emacs-lisp/text-property-search.el; coverage includes value/predicate variants, direction, point restoration, and not-current continuation. New continuation total: 410 compared, 409 equal, 1 left, 1 owner fix. Next: add more XML/DOM or JSON native edge cases from the requested set.
Fresh run of par-cxelisp1-json-native: ten native json-parse-string calls cover scalar values, object/array types, null/false customization, duplicate keys, whitespace, empty/truncated data, and invalid UTF-8; all 10/10 match. This is a native API group; GNU json.el delegates to the core implementation. New continuation total: 420 compared, 419 equal, 1 left, 1 owner fix. Next: cover XML/DOM parser error and mutation cases.
Added par-cxelisp1-xml-helpers: ten calls cover decimal/malformed numeric entities, XML character escaping and errors, comment deletion, and unterminated comments. Read GNU xml-substitute-numeric-entities, xml-escape-string and xml-remove-comments in xml.el; all 10/10 match. New continuation total: 430 compared, 429 equal, 1 left, 1 owner fix. Next: extend DOM selectors and mutation behavior.
Added par-cxelisp1-dom-helpers: 12 calls cover nested/text-only content, class/id/tag selectors, attribute updates, child append/removal, text extraction and non-text children. Read GNU definitions in dom.el; all 12/12 match. New continuation total: 442 compared, 441 equal, 1 left, 1 owner fix. Next: add XML parser option and malformed-document cases, then continue through JSON encoders.
Added par-cxelisp1-xml-region: ten calls cover empty/self-closing roots, comments, CDATA, processing instructions, multiple roots, DTD, namespace expansion modes, duplicate attributes, malformed nesting and unknown entities. Read GNU xml-parse-region in xml.el; all 10/10 match. New continuation total: 452 compared, 451 equal, 1 left, 1 owner fix. Next: JSON encoder ordering, key-type errors and pretty-print behavior.
Added par-cxelisp1-json-encode: 12 calls cover scalar, string, vector, list, alist, plist, hash table, nested values and unsupported object error across legacy json-encode entry points. Read GNU json.el encoders; all 12/12 match. New continuation total: 464 compared, 463 equal, 1 left, 1 owner fix. Next: cover url-parse/url-util edge cases or continue JSON insertion and native serialization.
Added par-cxelisp1-url-utils-edges: 14 calls cover query separators, empty/multiple values, percent encoding/decoding, CR/LF policy, invalid escapes, default ports and fragments. Read GNU url-normalize-url, url-build-query-string, url-unhex-string in url-util.el; all 14/14 match. New continuation total: 478 compared, 477 equal, 1 left, 1 owner fix. Next: inspect time-date / ISO parsing edge cases.
Fresh run of par-cxelisp1-time-date: 24 calls cover second/day conversions, fractions/negative values, Gregorian dates, leap years and format-seconds widths/names; all 24/24 match. Read GNU definitions from calendar/time-date.el. New continuation total: 502 compared, 501 equal, 1 left, 1 owner fix. Next: cover iso8601/parse-time malformed inputs and remaining utility libraries.
Fresh run of par-cxelisp1-base64: 31 comparisons cover empty, ASCII, multibyte/unibyte and binary bytes, line wrapping, whitespace, padding, malformed input and strict errors; all 31/31 match. New continuation total: 509 compared, 508 equal, 1 left, 1 owner fix. Next: run focused iso8601 / parse-time rows and add uncovered parse forms.
Fresh run of par-cxelisp1-iso8601 and par-cxelisp1-parse-time-strings: 24/24 match. Coverage includes partial/week/ordinal dates, timezone offsets, natural-language date strings, and invalid inputs. Read GNU iso8601-parse in calendar/iso8601.el and parse-time-string in calendar/parse-time.el. New continuation total: 533 compared, 532 equal, 1 left, 1 owner fix. Next: expand color name/rgb handling and ansi-color controls.
Added par-cxelisp1-color-math: ten calls compare RGB hex precisions, blend endpoints/default alpha, gradient counts and complement. Read GNU color-rgb-to-hex, color-blend and color-gradient in color.el; all 10/10 match. New continuation total: 543 compared, 542 equal, 1 left, 1 owner fix. Next: cover ansi-color stateful filtering and SGR reset/foreground/background.
Added par-cxelisp1-ansi-color-state: ten calls cover SGR face properties, reset/bold, unsupported OSC/SGR, fragmented escape sequences, filter behavior and context reset. Read GNU ansi-color-apply / ansi-color-filter-apply in ansi-color.el; all 10/10 match. New continuation total: 553 compared, 552 equal, 1 left, 1 owner fix. Next: cover ansi-osc, format-spec, and ring state transitions.
Fresh run of par-cxelisp1-ansi-osc and par-cxelisp1-ansi-osc-handlers: 31/31 match across complete/incomplete OSC filtering, marker state, title/directory and hyperlink handlers. Read GNU ansi-osc-filter-region and ansi-osc-hyperlink-handler in ansi-osc.el; no differences. New continuation total: 584 compared, 583 equal, 1 left, 1 owner fix. Next: test format-spec replacement behavior and ring boundary operations.
Fresh run of par-cxelisp1-format-spec: 21/21 match for substitutions, flags, width/precision/truncation, missing-spec policies, split output, multibyte/unibyte strings, and invalid arguments. Read GNU format-spec in format-spec.el; no differences. New continuation total: 605 compared, 604 equal, 1 left, 1 owner fix. Next: test ring bounds/iteration and EWOC update behavior.
\n\nFailed twice constructing a ring-navigation row: the table wrapper evaluates forms from `dolist`, but its `princ` body is parsed outside the binding, causing void-variable form. A final close balanced the file but did not repair the body scope. Removed the incomplete artifacts. Next: take another ring or EWOC row using an established multi-line test template.
Fresh run of par-cxelisp1-ewoc-sweep: 22/22 match. Read GNU ewoc-map / ewoc-filter in ewoc.el; row covers traversal, filtering/deletion, node navigation, data update and rendering. New continuation total: 627 compared, 626 equal, 1 left, 1 owner fix. Next: test tabulated-list sorting, entries and print behavior.
Fresh run of par-cxelisp1-tabulated-list: 29/29 match across print/update, entry access, tags, column edits, sorting and deletion. Read GNU tabulated-list-print / tabulated-list-delete-entry in tabulated-list.el. New continuation total: 656 compared, 655 equal, 1 left, 1 owner fix. Next: inspect button and wid-edit control creation, activation and edge errors.
Fresh run of par-cxelisp1-button-sweep and par-cxelisp1-wid-edit: 34/34 match. Read GNU button-activate and widget-value in button.el / wid-edit.el; coverage includes button properties/actions and widget values, validation and matching. New continuation total: 690 compared, 689 equal, 1 left, 1 owner fix. Next: inspect comint helpers and `nadvice` edge cases.
Fresh run of par-cxelisp1-nadvice: ten calls cover around/before/after/filter advice, member checks, and removal; all 10/10 match. Read GNU advice-add/advice-remove in nadvice.el. New continuation total: 700 compared, 699 equal, 1 left, 1 owner fix. Next: inspect comint filename helpers and finish another requested helper group.
Fresh run of par-cxelisp1-comint-filename: ten values compare comint unquoting and quoting across empty/plain/spaced/quoted names, environment variables, Unicode and unibyte strings; all 10/10 match. Read GNU comint-quote-filename / comint--unquote-argument in comint.el. New continuation total: 710 compared, 709 equal, 1 left, 1 owner fix. Next: cover remaining comint process buffer and prompt helpers or go to other requested library functions.
Fresh run of par-cxelisp1-cl-print-properties and par-cxelisp1-cl-print: 11/11 match. Read GNU cl-prin1-to-string in cl-print.el; checks include object printing, depth limits and cl-print-ellipsis property. New continuation total: 721 compared, 720 equal, 1 left, 1 owner fix. Next: extend requested tree/map/ring coverage or capture another direct source cause.
\n\nFollow-up fix at the cl-load-time-value owner: delegate to GNU only when byte-compile-current-file is set and byte-compile--outbuffer is actually bound. In-memory runtime compilation has no output buffer, so evaluate and quote the load-time result instead. par-cxelisp1-cl-macs-phase passes 12/12 with this owner source loaded; direct GNU output is byte-identical to its golden. The baked-image loader still does not include this package source by default, so the integration remains open.
\n\nCount correction after the cl-load-time-value owner fix: continuation evidence remains 721 calls compared, 720 equal, 1 left; 2 causes have owner fixes (terpri newline semantics and cl-load-time-value in-memory compilation).
Fresh run of par-cxelisp1-avl-tree-sweep: 20/20 match. Read GNU avl-tree-enter / avl-tree-delete in avl-tree.el; coverage includes insert/replace/update, membership, deletion, flattening, copy and empty boundaries. New continuation total: 741 compared, 740 equal, 1 left, 2 owner fixes. Next: inspect generator/thunk and small ring coverage, then move through remaining requested names.
Added par-cxelisp1-ring-navigation with a multiline source template after the earlier one-line scope failures: ten calls cover neighbor wrap, missing items, positive/negative extend, resizing, copy independence and nil member. Read GNU ring-next / ring-previous / ring-resize / ring-extend; all 10/10 match. New continuation total: 751 compared, 750 equal, 1 left, 2 owner fixes. `content=@FILE` through anvil-call saved escaping/parens debugging steps for longer test source.
Fresh run of par-cxelisp1-thunk: ten calls compare delayed evaluation, first-use caching, evaluated state and thunk-let/thunk-let* order; all 10/10 match. Read GNU thunk-force / thunk-let in thunk.el. New continuation total: 761 compared, 760 equal, 1 left, 2 owner fixes. Next: cover generator lifecycle behavior under cancellation/error and stale task references.
\n\nFailed twice constructing a generator cleanup table: the test source using `(let ((cases (quote (...))))` remains unbalanced after adding one close; nested-parens-check stayed unbalanced and GNU/runtime reported no complete row. Removed the incomplete files. Next: proceed with another requested library using a known-good table template.
\n\nFailed twice constructing a map.el edge table: the quoted `cases` binding did not close before `dolist`, so the runtime signaled "let bindings can have only one value-form"; adding a final close only made the file balanced and left the scope error. Removed the artifacts. Next: take another existing requested-library row and use a committed template with a `let`/`dolist` structure.
Added par-cxelisp1-map-core using a defconst/dolist table: 12 calls cover map-elt, keys/values, deletion and nested lookup on alist, plist, hash-table and array forms. Read the GNU map.el implementations and generic docs; all 12/12 match. New continuation total: 773 compared, 772 equal, 1 left, 2 owner fixes. The earlier malformed let/dolist attempts remain recorded; the defconst template resolved construction. Next: add map-put/map-into mutation and return-value cases.
Fresh run of par-cxelisp1-map-mutate: 50/50 match. Read GNU map-delete and map-put!/map-insert/map-into implementations in map.el; coverage includes key replacement/deletion, mutation state, conversion, merge and unsupported in-place behavior. New continuation total: 823 compared, 822 equal, 1 left, 2 owner fixes. Next: add checks for map-apply/map-do and pcase map destructuring.
Added par-cxelisp1-map-apply: ten calls cover map-apply/map-do over alists, plists, hash tables and arrays, sorted hash output, empty inputs and callback argument order. Read GNU map-apply/map-do methods in map.el; all 10/10 match. New continuation total: 833 compared, 832 equal, 1 left, 2 owner fixes. Next: test map pcase destructuring patterns and map-merge-with custom equality.
Added par-cxelisp1-map-pcase: 12 cases cover alist/keyword/hash/nested map destructuring, missing-key fallback, two macroexpansions, pcase-let and compiled behavior. Read GNU map.el map pcase pattern construction; 12/12 match. New continuation total: 845 compared, 844 equal, 1 left, 2 owner fixes. Next: map-merge-with custom equality and continue requested libraries. Anvil: file-append invocation omitted required content twice; used a small direct append instead.

Added par-cxelisp1-map-extra: 20 calls cover map type/empty/length/key-presence predicates, key and value transforms, filtering/removal, copy, and short-circuit search across representations. Read GNU map.el definitions for these generic methods; 20/20 match. New continuation total: 865 compared, 864 equal, 1 left, 2 owner fixes. Next: continue with next requested library group, starting subr-x or cl-seq operations not yet covered.

Added subr-x blank and trim comparison rows: 24 calls (10 blank, 14 trim), both match. Read owner definitions in emacs-string.el and GNU subr-x.el; the runtime’s numeric truthy blank result is GNU-compatible here, so no fix was needed. Total: 889 compared, 888 equal, 1 left, 2 owner fixes. Next: subr-x string-join/thread macros and conditional binding macros.

Added subr-x conditional binding macro row: 14 calls cover success/failure, sequential and symbol-only bindings, legacy tests, empty forms and two macroexpansions; GNU subr.el source reviewed, 14/14 match. Combined fresh subr-x comparison rows since continuation: 38 calls. Total: 903 compared, 902 equal, 1 left, 2 owner fixes. Next: string-join, then broaden to next requested libraries.

Added subr-x string join/empty row: 13 cases match, including separator forms, Unicode, unibyte, and wrong types. Read string-join and string-empty-p owner definitions. Total: 916 compared, 915 equal, 1 left, 2 owner fixes. Next: continue cl-seq or cl-extra sweeps and seek another actionable mismatch.

Added if-let/when-let legacy macro row: ten cases cover single/multiple/test bindings, nil and empty paths plus macroexpansions; GNU subr.el definitions reviewed, 10/10 match. Total: 926 compared, 925 equal, 1 left, 2 owner fixes. Next: move to another requested library and prioritize surfaced differences.

Added cl-delete-if focused destructive row: 10/10 match for list identity and post-call storage, vectors, key/count/range and wrong type. Read GNU cl-seq implementation and runtime stub/alias definitions; despite the stub description, observed tested behavior matches. Total: 936 compared, 935 equal, 1 left, 2 owner fixes. Next: continue requested cl-seq and investigate remaining generic error representation.

Added cl-remove-duplicates keyword row: 12/12 match for default order, :test, :test-not, :key, :start, :end, :from-end and list/vector/string shapes. Read runtime implementation and GNU cl-seq wrapper; no tested semantic difference surfaced. Total: 948 compared, 947 equal, 1 left, 2 owner fixes. Next: continue selected cl-seq and cl-extra methods, prioritizing missing public APIs.

Added cl-substitute-if keyword row: 10 cases cover list/vector/string, key/count/range/from-end, nil and wrong type; GNU wrapper reviewed, 10/10 match. Total: 958 compared, 957 equal, 1 left, 2 owner fixes. Next: continue requested libraries, then run touched-file ERT and required gates before the final push.

Added cl-nsubstitute-if mutation row: 10/10 match including original list/vector/string state, identity, key/count/range/from-end and errors. GNU cl-seq wrapper reviewed. Total: 968 compared, 967 equal, 1 left, 2 owner fixes. Next: broaden cl-seq and cl-extra coverage, then continue through remaining listed libraries.

Added cl-find-if-not/cl-count-if-not row: ten cases cover negated predicates, key/range/from-end, nil and wrong type; read GNU cl-seq wrappers, 10/10 match. Total: 978 compared, 977 equal, 1 left, 2 owner fixes. Next: cover more cl-extra/cl-seq public calls and revisit baseline sweep differences.

Added cl-search row: ten guarded cases cover list/vector/string, empty sequence, absent match, :from-end, range bounds, :test-not and bad type; GNU cl-seq source reviewed, 10/10 match. Total: 988 compared, 987 equal, 1 left, 2 owner fixes. Next: keep sweeping requested public functions and seek a fixable discrepancy.

Added cl-mismatch row: ten cases cover equal/prefix/middle mismatch, list/vector/string, custom :test, :from-end/ranges, empty and wrong type; reviewed GNU cl-seq source and 10/10 match. Total: 998 compared, 997 equal, 1 left, 2 owner fixes. Next: continue other requested helpers; baseline broad sweep retains closure environment differences requiring representation design.

Added cl-set-difference/cl-subsetp row: 12/12 match for empty, duplicates, custom :test/:test-not/:key and wrong type. Read GNU cl-seq definitions. Total: 1010 compared, 1009 equal, 1 left, 2 owner fixes. Next: continue requested cl-seq and remaining libraries; the broad sweep still has closure free-variable representation differences.

Added cl-sort/cl-stable-sort row: 11 calls cover list mutation/identity, vector/string, key extraction, stable equal keys, empty, descending and errors; reviewed GNU cl-seq implementation, 11/11 match. Total: 1021 compared, 1020 equal, 1 left, 2 owner fixes. Next: continue cl-seq and use the documented closure design blocker as a separate follow-up after coverage.

Added cl-rotatef/cl-shiftf/cl-psetf macro row: 11 cases include macroexpansions, generalized vector places, side-effect order, empty/singleton forms, and byte-compiled behavior; GNU cl-macs source reviewed, 11/11 match. Total: 1032 compared, 1031 equal, 1 left, 2 owner fixes. Next: another requested macro/API family and investigate the five closure outputs after coverage.

Added subr-x thread-first/thread-last row: 12 cases cover macroexpansions, bare symbols, empty/single forms, normal execution and byte compilation; GNU subr-x source reviewed, 12/12 match. Total: 1044 compared, 1043 equal, 1 left. Note the prior broad repository sweep still records five closure-environment outputs left. Next: continue remaining requested APIs and document broad-vs-continuation count scopes precisely.

Owner fix: `cl-labels` previously expanded every binding as `(let (...) (setq ...))`, while GNU lowers the nonrecursive prefix to `let*`; one selected macroexpansion differed. Reworked `lisp/nelisp-cl-macros.el` to use GNU-style recursive grouping and `cl-block`/`progn` handling. `par-cxelisp1-cl-local-functions` covers expansion, local calls, recursion/mutual recursion, return-from, errors and compiled behavior; with `--load-source lisp/nelisp-cl-macros.el`, 12/12 match. This fixes one macroexpansion cause. `tier-precheck.py origin/lane/cloud-base-r188d` passes (six callees checked). Separate open cause: GNU tail-recursive `cl-labels` macroexpansion applies `cl--self-tco-on-form` loop conversion; the runtime macro currently leaves a recursive call in the function body. Next: table that TCO expansion behavior and decide/implement the smallest owner fix.

Added a separate `cl-labels` tail-expansion cause row: ten recursive macroexpand forms across if/when/cond/progn/and/or and non-tail calls; all ten differ because GNU applies self-tail-call elimination and block-expression simplification. Read GNU `cl-labels`, `cl--self-tco-on-form` and `cl--safe-expr-p` sources. The prior owner fix remains 12/12 in `par-cxelisp1-cl-local-functions` with its source loaded; the tail-expansion cause is still open, and the generated while-loop lowering is the next implementation task. Anvil: nested-defun-read could not return an inner function from the quoted native-unit source; `file-read` piped through a short filter exposed the exact form. No patch written.

Added a cl-flet scope row: ten calls cover the definition-body global scope, nested/shadowed bindings, function values, mapping, expansion, empty body and arity errors; GNU cl-macs source read, 10/10 match on the runtime. The fallback stub description is broader than the active runtime path, so no owner fix was indicated. Next: continue macro and function families; keep TCO macroexpansion separate from semantic behavior.

Owner fix completed: ported GNU cl-labels self-tail lowering into `lisp/nelisp-cl-macros.el`, including recursive tail calls through if/when/cond/progn/and/or and the final single-form progn cleanup. `par-cxelisp1-cl-labels-tco` now matches 10/10 and `par-cxelisp1-cl-local-functions` matches 12/12, both with `--load-source lisp/nelisp-cl-macros.el`. `tier-precheck.py origin/lane/cloud-base-r188d` passes (nine callees checked). This resolves the ten-output TCO macroexpansion group and adds one owner fix. Continuation subset: 1076 compared, 1075 equal, 1 left (seq-mapn primitive wrong-arity datum); 3 owner fixes in this continuation. Whole-repo sweep still has five closure-environment outputs left and the requested public-name census remains incomplete. Next: continue fixing the closure owner cause or take another open requested-library group, then run all required pre-push gates.

Follow-up owner fix: added GNU-compatible `cl--self-tco` lowering and redundant-progn cleanup to the runtime `cl-labels` macro. With the owner source loaded, `par-cxelisp1-cl-labels-tco` passes 10/10 (previously 0/10), and `par-cxelisp1-cl-local-functions` remains 12/12. The TCO macroexpansion gap is closed for the selected forms. `tier-precheck` passes with nine callees checked.
