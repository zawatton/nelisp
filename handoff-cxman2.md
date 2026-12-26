# cxman2 handoff

## Progress

- Manual inventory: 101 marked example blocks and 236 definition headings.
- Comparison assertions run serially: 86; equal: 85; fixed in source this turn: 0; left: 1 reproducible error-data difference plus 101 manual forms and 236 documented definitions still needing full coverage.
- The existing `par-pbuf-kbd-macro` row was 10/12 against the old prebuilt runtime. Loading the current owner definition from `packages/emacs-lib-core/src/emacs-cc-macros-1.el` made it 12/12. The new `par-cxman2-execute-kbd-macro` row is 4/4 with the same source loaded. This is a stale prebuilt runtime difference, not a source change in this turn.
- Handler checks: new `par-cxman2-find-file-name-handler` is 8/8; existing `par-regexp-entry-controls` is 9/9 on a serial rerun. Initial runtime failure could not be reproduced.
- The new eval introspection row adds one reproducible mismatch: zero-argument `special-form-p` signals data `(special-form-p 0)` in the runtime, while GNU 31.1 reports `((1 . 1) 0)`; the other 10 assertions match. GNU source is `lisp/subr.el`, lines 4781-4785. The error comes from generic Lisp function application. A per-name wrapper would change exposed arity and `subrp`, so I left the runtime unchanged pending an evaluator design decision.
- Four concurrent sweeps are invalid evidence: runtime processes sharing the same dump produced load-time errors. Do not count them. Serial row runs pass reliably.

## Tool notes

- `defs-index-rebuild` stalled twice. After restarting the cloud package, `defs-search`, `nested-defun-read`, and `file-read` worked; indexed source inspection is available without another full rebuild.
- Bootstrap requires `HOME=/tmp/nelisp-home` because `/home/agent` is read only. Source `/tmp/nelisp-home/.nelisp-cloud/env` in each shell.

## Next

Generate a per-file runner for the 101 marked manual examples, execute GNU 31.1 first and the runtime serially with per-file timeouts, then record actual mismatches. Continue definition coverage by chapter. First determine whether generic Lisp-function arity errors can preserve GNU arity data without changing introspection; then continue chapter coverage. For each reproducible difference, isolate a minimal row, read GNU and runtime owners, fix, verify, and push separately.
