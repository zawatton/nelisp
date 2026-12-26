# cxman2 handoff

## Progress

- Inventory: 97 marked example blocks and 316 documented definitions. Extracted and GNU-reader-validated 178 Lisp inputs; two prompt inputs are replayed, giving 180 executions before the two timing examples are omitted.
- Manual chapter comparisons: 222 expected assertions, 221 equal. Eval 50/50, control 55/55, functions 31/31, macros 11/11, compile 14/14 after omitting two wall-clock outputs, loading 1/1 after canonicalizing its machine-specific autoload DOC offset, variables 59/60.
- Total serial parity assertions: 486 compared, 481 equal, 1 runtime source fix, 5 remaining mismatch assertions across three causes. The new control form row covers `prog1`, `prog2`, `when`, `unless`, and `cond` with three calls each; 14/15 assertions match. `cond` with a non-list clause returns nil in GNU (`src/eval.c` loops only while the clause list is cons), while the runtime signals `wrong-type-argument`; this is in the native special-form evaluator. The function documentation fix was verified 3/3 in its focused row and 31/31 in the manual functions row with the current owner source loaded. Five control/error names (`not`, `xor`, `catch`, `error-message-string`, `signal`) and five symbol-function names (`functionp`, `fboundp`, `symbol-function`, `boundp`, `symbol-value`) now have three added calls each; their rows match 14/15 and 15/15 respectively. `xor` wrong-arity data joins the generic evaluator issue.
- `default-toplevel-value` remains wrong inside a dynamic `let`: minimal case `(defvar x 'global) (let ((x 'local)) (default-toplevel-value 'x))` returns `local`, GNU returns `global`. Replacing the alias with `nelisp--env-globals-get-value` also returned `local`; the runtime has no exposed accessor for the saved top-level binding. Fixing it appears to need a new evaluator primitive, and Rust edits are prohibited here. The focused row and variables manual row each retain this mismatch.
- `special-form-p` zero-argument call still has wrong error data: runtime `(special-form-p 0)`, GNU `((1 . 1) 0)`. Both runtime and GNU report `subrp` nil; this is the generic Lisp-function apply path. Changing only this function would alter its public arity. This and the `xor` wrong-arity result are two assertions from one generic arity cause; the two `default-toplevel-value` rows are the other cause.
- The prebuilt macro runtime differed on 12 pbuf assertions; loading its current owner source made them 12/12. No source edit was needed there.
- The two `silly-loop 50000000` timing outputs are omitted because wall-clock values cannot produce a portable `.gnu`. The `run-prolog` autoload value is reduced to the documented `autoloadp` behavior so DOC offsets do not enter goldens.

- Error introspection adds three calls each for `error-type`, `error-slot-value`, `error-type-p`, `error-has-type-p`, and `define-error`; all 15 assertions match. Wrong-type inputs were used where wrong arity would only repeat the already tracked evaluator error-data mismatch. Eval coverage adds three calls each for `indirect-function`, `eval`, `thunk-delay`, and `thunk-force`; all 12 assertions match. GNU `thunk` is required for the thunk definitions. Buffer variable coverage adds three calls each for `default-value`, `local-variable-p`, `buffer-local-value`, `buffer-local-boundp`, and `buffer-local-variables`; the row passes 15/15.

- `manual-examples.py --emit-dir test` writes one chapter test file, and `.gnu` is generated with GNU Emacs 31.1 from `/tmp`, `LC_ALL=C.UTF-8`, `TZ=UTC`. Runtime comparisons run serially with per-row timeouts. Parallel runtime sweeps shared a dump and produced invalid failures; do not count those results.
- `defs-index-rebuild` stalled twice. After restarting the package, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `file-read`, and `file-replace-string` worked.
- Bootstrap requires `HOME=/tmp/nelisp-home` because `/home/agent` is read only. Source `/tmp/nelisp-home/.nelisp-cloud/env` in every shell.

## Next

- Continue three-call coverage by chapter batches, starting with simple eval/control definitions not yet covered; 316 definitions remain incompletely covered.
- Decide whether to add a native accessor for saved top-level dynamic bindings and whether generic wrong-arity data should match GNU bytecode functions. These are the only known behavior mismatches; both likely need evaluator support.
- Run the required ERT and final gates before the last push. Preflight and tier-precheck have not been run.
