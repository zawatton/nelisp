# cxman2 handoff

## Progress

- Inventory: 97 marked example blocks and 316 documented definitions. `manual-examples.py` extracted and GNU-reader-validated 178 Lisp inputs; two prompt inputs are replayed, for 180 executions before the two timing examples are omitted.
- Manual chapter comparisons: 222 assertions, 221 equal. Eval 50/50, control 55/55, functions 31/31, macros 11/11, compile 14/14 after omitting two wall-clock outputs, loading 1/1 after canonicalizing an autoload DOC offset, variables 59/60.
- Total serial parity assertions: 882 compared, 872 equal, 4 runtime source fixes, 10 remaining mismatch assertions across five causes. This turn added 255 assertions: 250 matched; rows were run serially with per-row timeouts.
- `pcase-let` adds destructuring, empty binding, and malformed binding checks; all 3 match. `if` and `or` add six special-form checks, including empty `or` and invalid `if` arity; all 6 match. Added three-call batches for control macros and functions, including `and-let*`, `if-let*`, `when-let*`, `pcase` forms, static conditionals, `while-let`, handlers, iterators, `function`, advice APIs, OClosures, generic methods, inline helpers, compiler declarations, and safety checks. `load-path-filter-cache-directory-files` adds matching, missing, and wrong-type cases; all 3 match. `byte-compile-file` adds compiling a nonempty file, an empty file, and wrong-type input; all 3 match. `byte-recompile-directory` adds an empty-directory pass, forced pass, and wrong-type input; all 3 match. `batch-byte-compile` adds empty command-line, no-force, and wrong-type file arguments while intercepting its documented exit; all 3 match. `disassemble` checks a normal lambda, an empty lambda, and invalid input while capturing output in a buffer; all 12 output/error assertions match. Loading and customization batches cover `load-file`, `load-library`, `require-with-check`, `unload-feature`, `with-eval-after-load`, `custom-variable-p`, `customize-set-variable`, and `custom-set-variables`.
- Four runtime fixes are committed: function documentation, `ignore-error` invalid-handler validation, GNU `with-demoted-errors` fallback-format behavior, and obsolete-function alias documentation / required `make-obsolete` arity. `with-demoted-errors` passes its focused 9/9 row with its owner loaded and the manual control row passes 55/55.

## Remaining differences

1. `default-toplevel-value` in a dynamic `let` returns the local binding instead of GNU's saved top-level value (two assertions). The runtime has no accessor for the saved binding; an evaluator primitive appears necessary.
2. Generic wrong-arity error data differs for `special-form-p`, `xor`, and missing-argument `make-obsolete` (three assertions). GNU reports arity pairs; the Lisp fallback includes a function object. This appears to need an apply/arity design change.
3. GNU `cond` returns nil for a non-list clause; the native runtime signals `wrong-type-argument` (one assertion).
4. `inline-const-val` on a quoted symbol returns the symbol in the runtime; GNU signals `void-variable` (one assertion). Loading GNU `inline.el` did not change it.
5. `iter-do` normal and empty iteration both signal `void-variable` for generated `iter-do-condition-*` bindings (two assertions); loading GNU `generator.el` as a second attempt does not help. This is the same CPS/lexical binding issue as `iter-yield-from`. Its row has three calls and is complete. `iter-yield-from` on a subiterator that ends without yielding should signal `iter-end-of-sequence` with result 9; runtime signals `void-variable` for a generated `cps-lexical-error-*` (one assertion). Loading GNU `generator.el` did not change it.

## Open work and limits

- The three-call coverage sweep for all documented functions/macros is still incomplete. Next cover remaining control coverage and remaining noninteractive loading/compile definitions; inspect customize APIs that do not need a window system.
- The obsolete-function row verifies the documentation fix using the two edited owner forms extracted with anvil. Loading all of `lisp/nelisp-stdlib-misc.el` failed twice due baseline dependencies (`nelisp--hash-pairs` unavailable, then an `arrayp` error on a hash table); the owner file passes nested-parens-check.
- Loading large system libraries through runtime `load-file` hit a buffer text-property error. The committed row uses a minimal adjacent feature fixture and passes 6/6.
- Required ERT and final gates have not run. Before the last push run ERT for touched files, `make -s unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory`, `bash tools/ai/preflight.sh`, and `python3 tools/ai/selfgate/tier-precheck.py origin/lane/cloud-base-r188c`.
- `anvil` helped with source reads, owner edits, def indexing, and balanced-parenthesis checks. Index rebuild stalled twice; full obsolete-file source loading failed as above. Valgrind callgrind could not start because its `memcheck` tool is missing.
- Current setup source for each shell: `. /tmp/nelisp-cloud/env`. Branch is `cloud/cxman2`; latest commits are pushed.
