# cxdef3 handoff

Counts: compared 11, equal 1, fixed 1, design dispositions 9, left 0. Item 3 is equal after loading current source; item 6 is fixed. Items 1, 2, 4, 5, 7, 8, 9, 10, and 11 are documented design dispositions; item 9 now fixes the raw captured-name filter, with the separate trailing-marker case retained as a design note. Both removed entries have comparison rows.

Setup: checked out `cloud/cxdef3`; r188d startup script fetched explicitly because the first `git show` lacked its remote-tracking ref. Its generated `/tmp/nelisp-cloud/bin/emacs` symlink was self-referential, repaired to the existing GNU Emacs 31.1 binary in `/workspace/nelisp-toolchain`. Set `HOME=/tmp/nelisp-cloud/home` for anvil because the default HOME is read-only.

## anvil

Used defs-index-rebuild, defs-search, nested-defun-read, nested-defun-replace, nested-parens-check, and anvil-golden.

## State and next step

Committed and pushed through `ce3b1b103`: `cbdc77ac1`, `81b949d5f`, `86e35bd07`, `5b24e342f`, `220ca2e77`, `4bdbbeb92`, `66584d0ae`, `c2a673aca`, `63ecbb801`, `794437bda`, `ce3b1b103`. Item 9 native frame capture filtering was regenerated and force-built; its focused 4-row output matched GNU, and `par-nested-env2` matched 12/12. `par-nested-env` remains 16/17, with only `big call twice` differing `(t t nil)` vs `(t t t)`; retained as an explicit design item. Item 10's 4-row example test reproduces the difference. Existing prebuilt binary reports 4/4 rows complete but mismatched for each of those two expected-difference tests.

Next: run ERT on all changed tests and required final gates, tier-precheck and preflight; fix any regressions and push the final state. No item remains without either a fix/equality proof or a named owner/function/proposed design in the defect entry.

## anvil (continued)

`anvil-rowdiff` was unavailable; fallback used `rt-eval.sh` and `run-par-dump-rows.py`. `run-par-dump-rows.py` cannot compare `target/nelisp-dynamic` against the older dump, so native verification used direct batch execution and byte comparisons to `.gnu`. A first defs-search call lacked its required `name=` parameter; corrected. No anvil patch was needed. Used `nested-defun-read` for `nl_sf_lambda_captured_w`, `nl_sf_lambda_w`, and `nl_eval_inner`.

## Final verification

`make divergence-ledger`: PASS, findings=0. Required combined gates: PASS (`unsafe-inventory`, `ns-gate`, `lisp-byte-compile`, `emacs-compat`, `reader-surface-audit`, `native-inventory`, `ns-inventory`). `tools/ai/preflight.sh`: PASS, 12/12 gates. `tier-precheck.py origin/lane/cloud-base-r192`: PASS, callees checked=0. Focused ERT invocation completed with 0 ERT tests because the changed `par-*` files are output-comparison scripts, not ERT definitions. Nine par rows each completed 4/4; the two proven equalities match and the six documented design differences remain. Current native-image checks: item 6 4/4, item 9 focused 4/4, `par-nested-env2` 12/12; `par-nested-env` 16/17 with only the documented sentinel case.

The `declare` warning now lives in the existing bootstrap owner `scripts/nelisp-stdlib-prelude.el`; removed the two dead conditional package polyfills to leave one definition. Removed their now-stale collision entries from `scripts/nl-ns-accepted.el` and `tools/ns-inventory-baseline.txt`; no baseline was raised. Rebuilt `target/nelisp-dynamic` after native and prelude edits.

Anvil tools used: `defs-index-rebuild`, `defs-search`, `nested-defun-list`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `nested-parens-check`, `ert-run-distilled`, `anvil-golden`. `anvil-rowdiff` remains unavailable; direct runtime output and GNU golden byte comparison were used where the dynamic image cannot consume the older dump.
