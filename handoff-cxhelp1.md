# cxhelp1 handoff

## Counts

- describe-function / describe-variable census: 400 compared, 162 equal, 89 newly equal after source fixes, 238 left; 0 regressions in before/after output comparison.
- Menu/easy-menu/widget rows: 2 compared, 2 equal; census inspected 107 global menu entries with no unresolved commands/keymaps. `tmm-menubar` interactive selection remains untested in batch.
- Key family row: bound user command matches across `describe-key`, `describe-key-briefly`, and `where-is-internal`; `C-h C-h` resolves correctly but its help differs in implementation kind (GNU byte-code, runtime interpreted). This is recorded as the gui2-owned metadata group.
- Dedicated source attribution row: 1 compared, 1 equal.
- `describe-mode` fundamental-mode buffer row: 1 compared, 0 equal (268/318 lines match); GNU source header attribution fixed, remaining minor-mode listing and text differences remain.
- Apropos row: 1 compared, 1 equal for `apropos-command` and `apropos-variable` on controlled symbols; other variants not covered.
- Face row: `default` source attribution fixed, one `Fontset` value mismatch remains. Symbol and text-property rows match (1/1 each). `describe-char` failed twice in runtime; minimal `(with-temp-buffer (insert "x") (describe-char 1))` signals `coding-system-error (emacs-internal)` during help-buffer encoding.
- Other numbered command families: not yet compared (0/0/0); see parity ledger.

## Commits

- `35687b2ab` initial help parity ledger.
- `9f6a68d1e` fix GNU global menu initialization (pushed).
- `500e3dc4c` source attribution and GNU source-history restoration; `9ad6276ad` source path normalization; `df847023c` key help row; `16a25bf4e` fundamental-mode source mapping and mode-help row (all pushed).

## Current fixes

GNU help remains the source for help text. `emacs-help.el` normalizes virtual bootstrap paths and adds source-file resolution based on GNU-observed definitions. `nemacs-loadup.el` restores the vendored GNU `subr.el` source history before menu initialization. Source and menu selfgate rows both pass on the prebuilt runtime.

## Blockers / next work

- A dedicated source-map row now passes after the source-map helper resolves the GNU `.el` source file next to its loaded `.elc`; census moved to 162 equal with no regressions.
- Customization: `customize-save-variable` was attempted twice under GNU `emacs -Q --batch`; both runs left the scratch custom file empty and emitted the temporary-only warning. Minimal case is `customize-save-variable 'cxhelp1-custom-value 9` with a dynamic `custom-file` pointing at an existing `/tmp` file. Inspect GNU `custom-file` resolution before designing a supported scratch flow.
- `ert-run-distilled` under GNU Emacs fails loading `nelisp-emacs`, a runtime-only library; runtime `target/nelisp -Q --batch -l test/cxhelp1-menu-helper-test.el -f ert-run-tests-batch-and-exit` passes 2/2.
- Theme paths: GNU sources include 24 themes under `$GNU_SRC/etc/themes`; both clean GNU and runtime default `custom-theme-load-path` fail to resolve `tango-theme`. Set a stable explicit test load path before exercising every theme.
- Dynamic runtime build succeeded, but its binary cannot consume the pre-existing dump format. A runtime-dump regeneration attempt failed because `build/nemacs-bootstrap.el` was missing.
- Next, isolate the remaining `describe-mode` output causes, then add `describe-bindings` and `describe-keymap` rows. Script remaining Info, customization, theme, menu-command and navigation families; expand key help with unbound and prefix cases. Do not overlap cloud/gui2 built-in/consp/docstring fixes.
- Before final push, run required ERTs, gates, preflight and tier-precheck; record any inability to run with exact cause.

## anvil

- Used: `defs-index-rebuild`, `file-read`, `file-create`, `nested-parens-check`, `ert-run-distilled`.
- `anvil-call --list` intermittently returned no server answer; ERT was misleading for a runtime-only test file because it launched GNU Emacs without `nelisp-emacs`.
- Useful additions: a runtime-aware distilled ERT mode and a selfgate option to normalize/check `.el` versus `.elc` source paths.
