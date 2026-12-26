# cxsym1 handoff

Branch: `cloud/cxsym1`, based on `origin/lane/cloud-base-r188d`; setup env is `/tmp/nelisp-cloud/env`.

## Census

GNU names: 18,045. Runtime names: 44,802. Before -> after mismatch counts:

- Missing definitions: 518 -> 513
- Wrong arity: 2,490 -> 2,487
- Wrong default: 338 -> 304
- Missing custom data: 4,392 -> 4,147
- Wrong interactive form: 2,514 -> 2,512
- Total entries: 10,252 -> 9,963

Count is monotonic in `tools/ai/symbol-census-compare.py`. The latest full run included current owner definitions and reasoned ignores.

## Completed and verified

- Fixed GNU defaults and C/loadup metadata for `values`, `features`, `buffer-string`, `mode-name`, coding defaults, `inhibit-point-motion-hooks`, `standard-display-table`, and `text-property-default-nonsticky`.
- Fixed `princ`, `ert-deftest`, and `getenv` arity or interactive metadata; improved `throw` error data.
- Added source-owner comparison rows for syntax-table behavior, mode-line and abbrev behavior, and `hash-table-contains-p`.
- Focused rows pass: current hash membership 1/1; syntax 1/1; mode-line 4/4; ctl-x maps 4/4. Hash ERT suite: 19/19.
- Full census current totals are 513, 2487, 304, 4147, 2512 (9963 entries). `tier-precheck` passes; unsafe inventory, byte compile, emacs-compat, reader-surface-audit, and native-inventory pass.
- AOT bench targeted rerun passed at 1.004x (0.95 threshold). Full preflight still fails only at `ns-inventory`.

## Design decisions still needed

- Arity metadata needs a runtime design for native subr bounds and autoload arglists. Examples: `defalias` is `(2 . many)` vs GNU `(2 . 3)`; `throw` is variadic vs `(2 . 2)` and its error must retain the GNU symbol; `info` autoload arity currently errors.
- Runtime `return` is bound to `cl-return`; GNU leaves it unbound. Remove or preserve the alias only after the compiler and all internal callers have a defined replacement.
- Button navigation is an explicit reduced surface: `button-buffer-map` is empty and `forward-button` / `backward-button` are absent. Expanding it requires GNU `button.el` plus its navigation dependencies.
- Optional package definitions remain (for example Org agenda and Eshell). Decide which complete GNU Lisp modules belong in the runtime.
- `ns-gate` fails on 6 stale accepted entries and 713 accepted entries without per-entry notes. `ns-inventory` and preflight report 5 unpinned collisions: `null`, `buffer-string`, `getenv`, `text-property-default-nonsticky`, `throw`. Resolve owners or approve reviewed inventory pins; do not raise baselines silently.

## Anvil

Used `defs-search`, `nested-defun-read`, `file-batch`, `nested-parens-check`, `anvil-golden`, `ert-run-distilled`, `anvil-gates`, and `anvil-log`. Missteps: the defaults row name is `par-cxsym1-defaults`, and `ns-gate` needs inventory updates beyond source fixes. Useful additions: a single-symbol census dump option; anvil-gates output with complete per-gate failure summaries; a source-owner resolver that distinguishes deliberate bootstrap fallbacks from duplicate definitions.
