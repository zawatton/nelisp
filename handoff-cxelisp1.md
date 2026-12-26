# cxelisp1 handoff

Counts so far (unique comparison coverage; avoid summing overlapping probes):

| Scope | Compared | Equal | Fixed | Left |
|---|---:|---:|---:|---:|
| Focused existing par rows (map, JSON, RX, time/date, URL, color, EIEIO, subr, text-property, widget) | 50,123 internal rows | 50,123 | 0 | No differences in this selection. |
| `par-comp-subr-x-census` with changed Lisp owner loaded | 1 row | 1 | 1 | Compiler bridge initialization regression fixed. |
| All repository `par-*.el` row files | 776 row files | 692 row files matched | 1 | 67 mismatch, 3 timed out, 14 excluded/unknown to runner; most failures are outside requested libraries. |
| Direct seq and CL edge probes | 80 forms | 80 | 0 | No differences in these probes. |
| Direct pcase, ansi-color, format-spec probes | 32 forms | 32 | 0 | No differences in valid-pattern and formatting probes. |
| Direct map probes | 17 core forms plus dotted-map variants | 15 core forms | 0 | `map-put` on quoted dotted alist returns GNU `invalid-function (a . 1)`, runtime `void-function a`. Requiring both `gv` and `map` makes macroexpansion comparisons equal. |

## Failed step (skip to next)

- Minimal example: `(eval '((alpha . 1)))`; GNU reports `(invalid-function (alpha . 1))`, runtime reports `(void-function alpha)`. The same error-data mismatch appears in `(map-put '((alpha . 1)) 'alpha 2)`.
- Read GNU `map.el` and runtime `lisp/nelisp-cc-evalport-combiner-cons.el`. Tried an AOT guard plus an invalid-function signal helper, regenerated native pins, and rebuilt `target/nelisp-dynamic` twice. The new binary still reported `void-function alpha`; attempts to run the parity-row runner against the dynamic binary also failed because that binary does not provide `nemacs-runtime-dump-reinit`. Reverted the unverified native edit and removed the temporary failing row.
- Current setup from `origin/lane/cloud-base-r188d` still uses the cached r187 pack: `valgrind`, `anvil-golden`, and `anvil-affected` are absent. Anvil works with `HOME=/tmp/nelisp-cloud/home`; its nested reader did not find definitions embedded in the one-line native unit.
- Valid macro expansion of `(setf (map-elt m k) v)` matches after both sides require `gv` and `map`; the earlier apparent expansion mismatch was a load-context error.
- Updated `emacs-cc-comp-2.el` to initialize `comp-subr-arities-h` when the C-declared variable is still unbound. `par-comp-subr-x-census` passes 1/1 with `--load-source packages/emacs-lib-core/src/emacs-cc-comp-2.el`.

Next step: continue target-library behavior sweeps. Prioritize `cl-lib`/`seq` destructive mutation and macros, then `pcase` and `gv`; add at least one regression row for each real mismatch and keep the measured census distinct from untested functions.
