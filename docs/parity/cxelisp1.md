# Lisp library parity census (cxelisp1)

GNU Emacs 31.1 is the specification. Calls must be evaluated once per side under guards; results, error data, and argument mutation are compared. Macro rows also record normalized expansion and interpreted versus byte-compiled behavior.

## Measured rows

| Library | Functions | Calls | Equal | Fixed | Left with reason |
|---|---:|---:|---:|---:|---|
| json (`json.el`, native) | `json-parse-string` and row-covered parser surface | 19 | 19 | 0 | No differences in `par-json-parse`; this row does not cover every public function or native entry. |
| subr-x / compiler bridge | `comp-subr-arities-h` initialization via `nelisp-comp` | 1 | 1 | 1 | Fixed: initialize the C-declared unbound variable when its `defvar` initializer was skipped. `par-comp-subr-x-census` passes with the changed owner loaded. |
| generator / condition-case | Uninterned error-variable binding used by `iter-do` | 3 | 3 | 1 | Fixed: native condition matching now binds uninterned symbols. `par-cxelisp1-uninterned-condition` passes on the rebuilt dynamic runtime. |

## Requested library inventory

The requested scope spans `cl-lib` (`cl-seq`, `cl-extra`, `cl-macs`), `seq`, `map`, `subr-x`, `pcase`, `gv`, `generator`, `thunk`, `ring`, `avl-tree`, `rx`, `let-alist`, `inline`, `nadvice`, `eieio`, `cl-generic`, `cl-print`, `text-property-search`, `time-date`, `iso8601`, `parse-time`, `json`, `xml`, `dom`, `url-parse`, `url-util`, `base64`, `color`, `format-spec`, `ansi-color`, `ansi-osc`, comint helpers, `tabulated-list`, `ewoc`, `wid-edit`, and `button`. No exhaustive per-function census was completed in this session; the 19 rows above are the only measured coverage claimed here.

## Difference grouping and decisions

| Cause | Comparison rows | Fixed | Left with reason |
|---|---|---:|---|
| Unobserved mismatch | `par-json-parse` (19 rows) | 0 | No repair needed for these inputs. |
| Uninitialized compiler variable | `par-comp-subr-x-census` (1 row) | 1 | Fixed in `emacs-cc-comp-2.el`: a host-declared uninitialized variable can make `defvar` skip its initializer, so the owner now initializes it unless it is already a hash table. |
| Uninterned condition variable not bound | `par-cxelisp1-uninterned-condition` (3 rows) | 1 | Fixed in `nelisp-cc-evalport-env-leaves-logic.el`: the condition matcher now accepts tag 16 uninterned symbols as binding targets. This makes generator `iter-do` resume and terminate correctly. |
| Unmeasured library surface | All listed libraries beyond the rows above | 0 | Per-function docstring/test/edge sweeps, argument mutation, macroexpansion, and compiled/interpreted comparisons remain incomplete. |

## Method and session notes

- Ran `python3 tools/ai/selfgate/run-par-dump-rows.py --tag x --root . --binary target/nelisp --dump build/nemacs-runtime.dump --row par-json-parse --evidence /tmp/ev`: `complete=True`, `rows=19/19`, `match=True`.
- Rebuilt the anvil definition index over `lisp`, `packages`, and `scripts`: 1,547 files, 33,684 definitions, 1,501,267 references.
- Anvil initially failed because its batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/nelisp-cloud/home` resolved it.
- Decision: leave runtime definitions unchanged because no failing case was established. This artifact is a partial report, not a completion claim for the requested breadth.
