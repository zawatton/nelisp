# cxhelp1 handoff

## Current counts

- Smoke comparisons: 8 compared, 2 equal, 1 fixed, 5 left.
- Required 200-function / 200-variable census: 3 individual names covered, 1 equal, 0 fixed, 399 left.
- Menu row `par-cxhelp1-menu`: GNU/runtime equal after fix, 107 recursive menu items and no unresolved commands/keymaps.
- The other observed differences are function implementation metadata (`forward-char`, `describe-key`), variable/face source attribution (`major-mode`, `default` face), and startup messages around `describe-key-briefly`. `fill-column` and the `where-is-internal` key result matched.

## Fixed item

`nemacs-init` now calls `nemacs-loadup--ensure-global-menu-items` after GNU startup. The helper loads GNU `loaddefs` and `ediff-hook`, then attaches the GNU `vc-menu-entry` if startup loaded `vc-hooks` before its parent menu existed. The comparison row invokes the helper only in NeLisp. `run-par-dump-rows.py` reports `rows=1/1 match=True`.

The source fix is in `packages/emacs-lib-core/src/nemacs-loadup.el`; GNU source was read from `vendor/emacs-lisp/vc/vc-hooks.el`, `vendor/emacs-lisp/vc/ediff-hook.el`, and `vendor/emacs-lisp/loaddefs.el`. A forced dynamic build completed, but `target/nelisp-dynamic` rejects the existing `build/nemacs-runtime.dump` version, so verification used the prescribed prebuilt runtime with the changed Lisp file loaded.

## Next step

ERT passed: 1/1 `cxhelp1-global-menu-items-are-complete`. Commit/push this item. Next compare the source-attribution issue with `find-lisp-object-file-name` and GNU `help-fns.el`; continue through the 200+200 census and remaining help/customization/theme families.
