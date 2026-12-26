# cloud/cxanvil2 handoff

## Census
- Fresh parallel sweep: 772 `par-*.el` files, 14 excluded, 758 eligible. Against the prebuilt dump: 733 rows match, 22 differ, 3 time out/incomplete. With the updated encoder and minor-map definitions loaded: 735 match, 20 differ, 3 time out/incomplete.
- Remaining mismatches: `par-excursion`, `par-file-names2`, `par-nested-env`, `par-nested-env2`, `par-pt1-read`, `par-r96-checker-launch`, `par-regexp-category-program`, `par-regexp-class-word-entry`, `par-regexp-unicode-vm`, `par-rx-case-wide`, `par-rxall1`, `par-rx-route-zero2`, `par-rx-start-wide`, `par-save-backup` is resolved, `par-selfinsert`, `par-selfinsert-hooks`, `par-startup`, `par-subprocess`, `par-syntax-family`, `par-vendor-c`, `par-watcher-safe`, `par-watcher-set`.
- Incomplete rows: `par-regexp-unicode-vm`, `par-rx-route-zero`, `par-rx-route-zero3`. Route-zero2 completes but has 19 differing rows.

## Completed this turn
- `par-dir-attrs`: normalized directory result order and set fixture permissions; GNU/runtime comparison passes 208/208.
- `par-save-backup`: normalized lock owner user/host fields and regenerated the GNU oracle; passes 50/50.
- `par-mule-encode`: excluded Emacs Mule from the raw-byte pass-through; loading the updated definition gives 14/14. The intentional namespace divergence is pinned with an explicit reason.
- `par-keymap-modes`: current minor maps include emulation maps in GNU order; loading the updated definition gives 22/22.
- `emacs-keymap-key-valid-p`: standalone wrapper now follows GNU's accepted key-description grammar while retaining permissive parser behavior; keymap and coding ERT suite passes 87/87.
- Earlier completed fixes remain: `func-arity` nil errors, syntax-property regexp fallback, and case-folded POSIX classes; their focused comparisons pass.

## Checks
- `make -s unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory`: exit 0.
- `tools/ai/preflight.sh`: all 12 gates clear. `tier-precheck.py origin/lane/cloud-base-r188c`: pass, 5 callees checked.
- The current prebuilt dump predates the two loaded-definition fixes; those two rows were explicitly verified with `--load-source`.

## Design decision recorded
- `par-regexp-unicode-vm` has 515 differences in a completed run. Row 488, pattern `\(\w\)\1` on `ああいう xyz`, declines in direct native execution; GNU returns `(0 2 0 1)`. The corpus specifically exercises the native VM, so a Lisp fallback would change its contract. `nelisp--rx-exec` is a runtime native primitive with no editable source definition in this checkout, and generated native rows are out of scope.
- The remaining 20 mismatch groups span syntax-sensitive native regex behavior, evaluator/closure representation, native compilation, and file/process/watcher integration. The class-word row alone still has 5 wrong boundary cases. These need an owner/design choice for native semantics and supported host features before safe implementation; next step is to expose the editable native primitive source and then split those groups by owner.
