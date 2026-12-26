# Help and customization parity: cxhelp1

Base: `origin/lane/cloud-base-r188d` (`f9c2f525`). GNU reference is Emacs 31.1,
with `LC_ALL=C.UTF-8`, `TZ=UTC`; runtime binary is `target/nelisp`.

## Comparison ledger

“Cases” describes the required case family. `Equal`, `Fixed`, and `Left` count
observed cases. No comparison cases have been run yet; counts below are explicit
zeros rather than assumed parity.

| Command / family | Cases | Equal | Fixed | Left | Reason / next action |
|---|---|---:|---:|---:|---|
| describe-function, describe-variable | 200 functions and 200 variables, mixed kinds | 0 | 0 | 400 | Not yet scripted or compared. |
| describe-key, describe-key-briefly, where-is | bound, unbound, prefix, remapped keys | 0 | 0 | 4+ | Not yet scripted or compared. |
| describe-mode, describe-bindings, describe-keymap | major/minor/global maps | 0 | 0 | 3+ | Not yet scripted or compared. |
| describe-face, describe-symbol, describe-char, describe-text-properties | representative symbols, faces, chars and property spans | 0 | 0 | 4+ | Not yet scripted or compared. |
| apropos and variants | symbol/function/variable/command searches | 0 | 0 | 1+ | Not yet scripted or compared. |
| info | generated manual from GNU Texinfo sources, if `makeinfo` exists | 0 | 0 | 1 | Not yet checked or scripted. |
| help-go-back, view-lossage, C-h C-h | navigations and key history | 0 | 0 | 3 | Not yet scripted or compared. |
| menu bar, tmm-menubar, easy-menu, widget-insert | all global menu items and command definitions | 0 | 0 | 4+ | Not yet enumerated or exercised. |
| customize-variable, customize-group, customize-face, customize-save-variable | variable/group/face, scratch save | 0 | 0 | 4 | Not yet scripted or compared. |
| custom-theme-load, load-theme | each shipped theme | 0 | 0 | 2+ | Not yet enumerated or exercised. |

## Runtime findings

`packages/emacs-lib-core/src/emacs-help.el` contains a short `describe-key`
wrapper that renders through `emacs-help--render-key`. Candidate GNU sources are
available under `vendor/emacs-lisp/` (`help.el`, `apropos.el`, `info.el`,
`custom.el`, `cus-edit.el`, `widget.el`, `faces.el`, `keymap.el`, and
`emacs-lisp/easymenu.el`). Whether each source loads in this runtime has not
been established. No stand-in was replaced because no successful load/parity
check was completed.

## Decisions and outstanding work

Keep help output sourced from GNU Lisp and use runtime wrappers only where needed
for supported primitives. The requested GNU/runtime scripted buffer, point,
button, face and local-map comparisons, causal grouping/fixes, full 200+200
census, menu/theme coverage, comparison row, gates, and final push remain undone.
Do not treat this ledger as evidence of parity.
