# cxman2 handoff

## Progress

- Manual inventory: 97 marked example blocks and 236 definition headings. Manual example forms actually executed: 0/101; full per-definition three-call coverage: not done.
- Comparison assertions run serially: 401; equal: 395; resolved by loading current owner source: 12 assertions (no source edit needed); source fixes in this turn: 1 (dynamic closure documentation); left: 1 reproducible error-data difference plus 97 manual forms and 236 documented definitions still needing full coverage.
- Added `function-documentation` support for the runtime closure layout that keeps `(:documentation FORM)` at the head of the body. The focused row passed 3/3 and the functions manual chapter passed 31/31 with the updated owner source loaded.
- Manual chapter checks: eval 50/50; control 55/55 with the transcript inputs replayed; functions 31/31 with the documentation fix; macros 11/11. Variables has the `default-toplevel-value` mismatch; compile has two wall-clock timing outputs; loading has a machine-specific autoload DOC representation mismatch.
- The existing `par-pbuf-kbd-macro` row was 10/12 against the old prebuilt runtime. Loading the current owner definition from `packages/emacs-lib-core/src/emacs-cc-macros-1.el` made it 12/12, resolving all 12 assertions on the source-overlay path. The new `par-cxman2-execute-kbd-macro` row is 4/4 with the same source loaded. This is a stale prebuilt runtime difference, not a source change in this turn.
- Handler checks: new `par-cxman2-find-file-name-handler` is 8/8; existing `par-regexp-entry-controls` is 9/9 on a serial rerun. Initial runtime failure could not be reproduced.
- The new eval introspection row adds one reproducible mismatch: zero-argument `special-form-p` signals data `(special-form-p 0)` in the runtime, while GNU 31.1 reports `((1 . 1) 0)`; the other 10 assertions match. GNU source is `lisp/subr.el`, lines 4781-4785. GNU source defines `special-form-p` as Lisp bytecode (`subr.el` lines 4781-4785), and both paths report `subrp` nil. Overlaying that GNU definition still gives a wrong signal payload containing the function object, confirming the generic Lisp function application path is the owner. A per-name wrapper would change exposed arity; fixing that generic path is in the evaluator written in Rust, which this task forbids editing. I left this one for a design decision.
- Four concurrent sweeps are invalid evidence: runtime processes sharing the same dump produced load-time errors. Do not count them. Serial row runs pass reliably.

## Tool notes

- `defs-index-rebuild` stalled twice. After restarting the cloud package, `defs-search`, `nested-defun-read`, and `file-read` worked; indexed source inspection is available without another full rebuild.
- Bootstrap requires `HOME=/tmp/nelisp-home` because `/home/agent` is read only. Source `/tmp/nelisp-home/.nelisp-cloud/env` in each shell.

## Next

Generate a per-file runner for the 101 marked manual examples, execute GNU 31.1 first and the runtime serially with per-file timeouts, then record actual mismatches. Continue definition coverage by chapter. First determine whether generic Lisp-function arity errors can preserve GNU arity data without changing introspection; then continue chapter coverage. A four-row serial follow-up (macro lexical binding, macro expansion, eval entry, and load) matched 22/22. Three compile/customization rows matched 37/37. Two variable rows matched 25/25. The generic wrong-arity payload remains the one known difference; it is outside this task’s permitted implementation languages. Next, decide how to cover generic dynamic-binding/default-value semantics (the runtime lacks an exposed saved top-level binding accessor), then continue per-definition calls. Keep wall-clock and autoload DOC metadata out of byte-stable goldens unless normalized through a semantic assertion. For each fixable difference, isolate a minimal row, read GNU and runtime owners, fix, verify, and push separately.
