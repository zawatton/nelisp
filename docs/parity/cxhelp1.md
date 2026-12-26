# Help and customization parity: cxhelp1

Base: `origin/lane/cloud-base-r188d` (`f9c2f525`). GNU reference is Emacs 31.1,
with `LC_ALL=C.UTF-8`, `TZ=UTC`; runtime binary is `target/nelisp`.

## Comparison ledger

“Cases” describes the required case family. `Equal`, `Fixed`, and `Left` count
observed cases. Current smoke ledger: 8 observations, 2 equal, 1 fixed, 5 left. The observations
include `describe-function forward-char`, three `describe-variable`/key/face
checks, `where-is-internal`, and the menu-bar census row.

| Command / family | Cases | Equal | Fixed | Left | Reason / next action |
|---|---|---:|---:|---:|---|
| describe-function, describe-variable | 200 functions and 200 variables, mixed kinds | 1 | 0 | 399 | Only `forward-char`, `fill-column`, and `major-mode` were compared; fill-column matched. The other two differ in implementation/source metadata. |
| describe-key, describe-key-briefly, where-is | bound, unbound, prefix, remapped keys | 0 | 0 | 4+ | Not yet scripted or compared. |
| describe-mode, describe-bindings, describe-keymap | major/minor/global maps | 0 | 0 | 3+ | Not yet scripted or compared. |
| describe-face, describe-symbol, describe-char, describe-text-properties | representative symbols, faces, chars and property spans | 0 | 0 | 4+ | Not yet scripted or compared. |
| apropos and variants | symbol/function/variable/command searches | 0 | 0 | 1+ | Not yet scripted or compared. |
| info | generated manual from GNU Texinfo sources, if `makeinfo` exists | 0 | 0 | 1 | Not yet checked or scripted. |
| help-go-back, view-lossage, C-h C-h | navigations and key history | 0 | 0 | 3 | Not yet scripted or compared. |
| menu bar, tmm-menubar, easy-menu, widget-insert | global menu item/keymap census | 0 | 1 | 0 | Fixed startup ordering in `nemacs-init`: load GNU loaddefs and Ediff hooks after startup and reattach the VC menu entry if its parent map was created too late. `par-cxhelp1-menu` now passes with 107 items and no unresolved commands/keymaps. |
| customize-variable, customize-group, customize-face, customize-save-variable | variable/group/face, scratch save | 0 | 0 | 4 | Not yet scripted or compared. |
| custom-theme-load, load-theme | each shipped theme | 0 | 0 | 2+ | Not yet enumerated or exercised. |

## Runtime findings

`packages/emacs-lib-core/src/emacs-help.el` contains a short `describe-key`
wrapper that renders through `emacs-help--render-key`. Candidate GNU sources are
available under `vendor/emacs-lisp/` (`help.el`, `apropos.el`, `info.el`,
`custom.el`, `cus-edit.el`, `widget.el`, `faces.el`, `keymap.el`, and
`emacs-lisp/easymenu.el`). Whether each source loads in this runtime has not
been established. GNU `help-fns.el` is already active in the runtime (`symbol-file` resolves to
`vendor/emacs-lisp/help-fns.elc`), so the source of help text is GNU code.
The forced dynamic rebuild completed, but that binary rejected the old runtime
dump format. The corrected Lisp definition was loaded into the prebuilt runtime
for the comparison row.

## Decisions and outstanding work

Keep help output sourced from GNU Lisp and use runtime wrappers only where needed
for supported primitives. The 200+200 census, full buffer/point/button/face/local-map captures, help
command families, Info, customization and theme coverage remain outstanding.
Next: finish the dynamic build, rerun the menu row, then fix the first confirmed
startup-load difference and continue with describe-variable output mismatches.
Current counts: 8 smoke observations (2 equal, 1 fixed, 5 left). Required census
and most requested families remain unmeasured.
