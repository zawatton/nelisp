# cxelisp1 handoff

Counts so far (unique comparison coverage; avoid summing overlapping probes):

| Scope | Compared | Equal | Fixed | Left |
|---|---:|---:|---:|---:|
| Focused existing par rows (map, JSON, RX, time/date, URL, color, EIEIO, subr, text-property, widget) | 50,123 internal rows | 50,123 | 0 | No differences in this selection. |
| All repository `par-*.el` row files | 776 row files | 691 row files matched | 0 | 68 mismatch, 3 timed out, 14 excluded/unknown to runner; most failures are outside requested libraries. |
| Direct sequence and CL edge probes | 25 forms | 25 | 0 | No differences in these probes. |
| Direct map probes | 17 forms | 15 | 0 | `map-put` on quoted dotted alist returns GNU `invalid-function (a . 1)`, runtime `void-function a`; macroexpansion of `setf (map-elt ...)` also differs. |

## Failed step (skip to next)

- Minimal example: `(eval '((alpha . 1)))`; GNU reports `(invalid-function (alpha . 1))`, runtime reports `(void-function alpha)`. The same error-data mismatch appears in `(map-put '((alpha . 1)) 'alpha 2)`.
- Read GNU `map.el` and runtime `lisp/nelisp-cc-evalport-combiner-cons.el`. Tried an AOT guard plus an invalid-function signal helper, regenerated native pins, and rebuilt `target/nelisp-dynamic` twice. The new binary still reported `void-function alpha`; attempts to run the parity-row runner against the dynamic binary also failed because that binary does not provide `nemacs-runtime-dump-reinit`. Reverted the unverified native edit and removed the temporary failing row.
- Current setup from `origin/lane/cloud-base-r188d` still uses the cached r187 pack: `valgrind`, `anvil-golden`, and `anvil-affected` are absent. Anvil works with `HOME=/tmp/nelisp-cloud/home`; its nested reader did not find definitions embedded in the one-line native unit.

Next step: inspect the `cl-defgeneric`/`gv` ownership of `(setf map-elt)` expansion, add a small macroexpansion/runtime row for `map-put` on an ordinary variable alist, then continue through the next target-library mismatch. Keep one comparison row per fixed cause and update these counts after each sweep.
