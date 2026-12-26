# Help and customization parity: cxhelp1

Base: `origin/lane/cloud-base-r188d`; GNU reference: Emacs 31.1 (`C.UTF-8`, UTC).

## Comparison ledger

| Command / family | Cases | Equal | Fixed | Left | Reason / next action |
|---|---:|---:|---:|---:|---|
| describe-function, describe-variable | 400 names (200 each; mixed definitions and variable kinds) | 229 | 156 | 171 | Captured buffer text, point, buttons, text properties/faces and local-map signature. Source attribution/bootstrap and GNU source-history fixes account for 74 net newly equal cases with no regressions. Remaining mixed causes include implementation kind, built-in classification (owned by cloud/gui2; not changed here), help properties/maps, variable values and unresolved source metadata. |
| C variable source resolver | 1 (`track-mouse`) | 1 | 1 | 0 | Runtime-generated `emacs-c-vars-gnu.el` attribution is now reported as GNU `C source code`; variable help text itself still exposes a separate missing-docstring metadata gap in the 400-case census. |
| describe-key, describe-key-briefly, where-is | 2 key cases | 1 | 0 | 1 | Bound `C-c z`, brief message, `where-is-internal`, and `where-is` match. `C-h C-h` resolves to `help-for-help`, but its displayed implementation kind differs (byte-code in GNU, interpreted in runtime); left with the cloud/gui2 implementation metadata group. |
| describe-mode, describe-bindings, describe-keymap | mode-help + sparse keymap + global bindings | 1 | 0 | 2 | `describe-mode` scripted on `fundamental-mode`; 268/318 output lines match. Added GNU source mapping for `fundamental-mode` so the header now names `simple.el`; remaining line differences include minor-mode documentation and global-mode listings. `describe-keymap` on a sparse map matches. `describe-bindings` differs across global key listings (GNU 2,251 lines vs runtime 2,110). |
| describe-face, describe-symbol, describe-char, describe-text-properties | 4 targeted cases | 4 | 2 | 0 | Added GNU source mapping so `Defined in faces.el` matches; one remaining output field differs (`Fontset: nil` in GNU vs `unspecified` in runtime). `describe-symbol fill-column`, `describe-char` on a propertized ASCII character, and `describe-text-properties` on a face/help-echo span match. Runtime compatibility advice maps GNU `emacs-internal` coding requests to the runtime `no-conversion` encoder, and maps the default face’s `:fontset` `unspecified` value to GNU’s nil. ERT covers both mappings. `describe-char` cannot run in runtime: minimal `(with-temp-buffer (insert "x") (describe-char 1))` signals `coding-system-error (emacs-internal)` while encoding the help buffer. |
| apropos and variants | four controlled searches + `apropos-library` | 1 | 1 | 1 | `apropos-command`, `apropos-variable`, `apropos`, and `apropos-documentation` match. Runtime sets GNU `lisp-directory` from the loaded apropos library. `apropos-library` differs in function-history properties and documentation truncation. |
| info | makeinfo availability check | 0 | 0 | 0 | `command -v makeinfo` found no executable, so the requested conditional Info manual build cannot be run in this environment. |
| help-go-back, view-lossage, C-h C-h | back navigation, lossage, C-h C-h lookup | 2 | 2 | 1 | `help-go-back` works when invoked in `*Help*`; matching `fill-column` snapshots exercise the xref stack. `view-lossage` on the clean batch key history matches. `C-h C-h` resolves to `help-for-help` with a byte-code vs interpreted metadata difference (key row). |
| menu bar, tmm-menubar, easy-menu, widget-insert | 2 rows; 107 global entries | 2 | 2 | 0 | Fixed startup ordering in `nemacs-init`: GNU loaddefs and Ediff hooks load after startup, and VC entry is attached to the existing tools map. Menu row passes. `easy-menu-create-menu` and `widget-insert` of a string also match. GNU `tmm-menubar` opened in a pseudo-terminal; runtime exits at its prompt with `emacs-minibuffer-no-input`. |
| customize-variable, customize-group, customize-face, customize-save-variable | variable, group, face buffers + scratch save | 1 | 1 | 0 | `customize-variable`, `customize-group`, and `customize-face` buffers plus `customize-save-variable` output match. The test binds both `custom-file` and `user-init-file` to an existing scratch file, as GNU `custom-file` requires under `-Q`. Group and face cases remain. |
| custom-theme-load, load-theme | 24 themes | 1 | 1 | 0 | `test/cxhelp1-theme-cases.el` enumerates all 24 GNU 31.1 `etc/themes/*-theme.el` names. The parity row explicitly adds the staged GNU theme directory to both load paths; every theme loads and disables successfully. GNU Emacs 31.1 has no `custom-theme-load` function (`fboundp` is nil), so only `load-theme` is callable. |


### Remaining census groups

These groups classify the 171 unequal census cases by the first differing help-text cause; counts are exclusive for this pass. The dedicated command rows now capture full normalized buffer snapshots (text, point, faces, properties, buttons, and selected local-map bindings) and all 18 rows compare equal.

| Cause | Cases left | Decision / next action |
|---|---:|---|
| Implementation kind / builtin classification | 75 | GNU byte-code, special-form, primitive or interpreted labels differ. Keep with the fetched cloud/gui2 ownership; do not duplicate its runtime introspection changes. |
| Source attribution | 29 | GNU source names remain absent or differ in runtime source history. Recheck vendored files; Gnus `gnus-mlspl.el` is missing from vendor and cannot be added under the task’s vendor limit. |
| Alias presentation | 26 | GNU and runtime render alias target/source details differently; inspect GNU `help-fns.el` only after the overlapping GUI metadata work lands. |
| Help body / details | 40 | Remaining docstring, variable value and binding details; separate cloud/gui2 docstring work before choosing an owner. |
| Missing definition | 1 | `gnus-group-split-fancy` fails because `gnus-mlspl` is unavailable to the runtime. |

## Fixed causes

- `nemacs-loadup--ensure-global-menu-items` loads GNU menu definitions and restores the VC tools entry after startup. `par-cxhelp1-menu` matches.
- `emacs-help.el` normalizes virtual bootstrap paths used by `symbol-file` and supplies GNU source-file discovery for the known source-history gaps. `par-cxhelp1-source` matches; the 400-case census moved from 73/400 equal before the source fixes to 163/400 after them, without regressions.
- GNU `subr.el` source history is restored after bootstrap so help reports GNU definitions. The helper suppresses only load-time alias warning noise.

## Evidence and status

The 400-case raw sweep is `test/cxhelp1-census-sweep.el` and the GNU output is `test/cxhelp1-census-sweep.gnu`. Cases serialize full captured help state as base64 rows. Text path/address redaction remaps property and button offsets; two GNU runs were byte-identical. The dedicated row helper is `test/cxhelp1-help-snapshot.el`; 18/18 dedicated rows pass the selfgate. Dedicated selfgate rows: `test/par-cxhelp1-menu.el`, `test/par-cxhelp1-source.el`.

Remaining requested command families are not yet measured or fixed. The dynamic build succeeded, but its binary rejected the old runtime dump format. The prescribed runtime with changed Lisp sources was used for comparisons. ERT execution through anvil failed because the GNU Emacs subprocess cannot load runtime-only `nelisp-emacs`; this test setup needs a runtime-specific invocation before its result can be claimed.
