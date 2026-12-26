# Lisp library parity census (cxelisp1)

GNU Emacs 31.1 is the specification. Calls must be evaluated once per side under guards; results, error data, and argument mutation are compared. Macro rows also record normalized expansion and interpreted versus byte-compiled behavior.

## Measured rows

| Library | Functions | Calls | Equal | Fixed | Left with reason |
|---|---:|---:|---:|---:|---|
| json (`json.el`, native) | `json-parse-string` and row-covered parser surface | 19 | 19 | 0 | No differences in `par-json-parse`; this row does not cover every public function or native entry. |

## Requested library inventory

The requested scope spans `cl-lib` (`cl-seq`, `cl-extra`, `cl-macs`), `seq`, `map`, `subr-x`, `pcase`, `gv`, `generator`, `thunk`, `ring`, `avl-tree`, `rx`, `let-alist`, `inline`, `nadvice`, `eieio`, `cl-generic`, `cl-print`, `text-property-search`, `time-date`, `iso8601`, `parse-time`, `json`, `xml`, `dom`, `url-parse`, `url-util`, `base64`, `color`, `format-spec`, `ansi-color`, `ansi-osc`, comint helpers, `tabulated-list`, `ewoc`, `wid-edit`, and `button`. No exhaustive per-function census was completed in this session; the 19 rows above are the only measured coverage claimed here.

## Difference grouping and decisions

| Cause | Comparison rows | Fixed | Left with reason |
|---|---|---:|---|
| No observed mismatch | `par-json-parse` (19 rows) | 0 | No repair needed for these inputs. |
| Unmeasured library surface | All listed libraries beyond the row above | 0 | Needs generated per-function cases from GNU docstrings, GNU tests, and edge cases; behavior, mutation, macroexpansion, and compiled/interpreted comparisons remain unmeasured. |

## Method and session notes

- Ran `python3 tools/ai/selfgate/run-par-dump-rows.py --tag x --root . --binary target/nelisp --dump build/nemacs-runtime.dump --row par-json-parse --evidence /tmp/ev`: `complete=True`, `rows=19/19`, `match=True`.
- Rebuilt the anvil definition index over `lisp`, `packages`, and `scripts`: 1,547 files, 33,684 definitions, 1,501,267 references.
- Anvil initially failed because its batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/nelisp-cloud/home` resolved it.
- Decision: leave runtime definitions unchanged because no failing case was established. This artifact is a partial report, not a completion claim for the requested breadth.
