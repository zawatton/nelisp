# cxhelp1 handoff

## Counts

- describe-function / describe-variable census: 400 compared, 162 equal, 89 newly equal after source fixes, 238 left; 0 regressions in before/after output comparison.
- Menu/easy-menu/widget rows: 2 compared, 2 equal; census inspected 107 global menu entries with no unresolved commands/keymaps. `tmm-menubar` interactive selection remains untested in batch.
- Key family row: bound user command matches across `describe-key`, `describe-key-briefly`, and `where-is-internal`; `C-h C-h` resolves correctly but its help differs in implementation kind (GNU byte-code, runtime interpreted). This is recorded as the gui2-owned metadata group.
- Dedicated source attribution row: 1 compared, 1 equal.
- `describe-mode` fundamental-mode buffer row: 1 compared, 0 equal (268/318 lines match); GNU source header attribution fixed, remaining minor-mode listing and text differences remain.
- Sparse `describe-keymap` row matches (1/1). Global `describe-bindings` differs: GNU 2,251 help lines, runtime 2,110; first difference is key listing alignment/bindings.
- Apropos row: `apropos-command`, `apropos-variable`, and `apropos` match for controlled symbols. `apropos-documentation` is left: runtime signals `wrong-type-argument (stringp nil)` in `apropos--map-preloaded-atoms` at `regexp-quote`; likely tied to missing documentation metadata, avoid duplicating cloud/gui2 without checking ownership.
- Face row: `default` source attribution fixed, one `Fontset` value mismatch remains. Symbol, text-property and `describe-char` rows match (1/1 each). Runtime `emacs-internal` encoding is fixed with a narrow `encode-coding-string` advice to `no-conversion`, covered by ERT.
- Customize variable/group/face/save row: 1 compared, 1 equal; GNU `custom-file` also needs non-nil `user-init-file` under `-Q`.
- Themes: all 24 staged GNU Emacs 31.1 themes load in both runtimes, 1 sweep row equal.
- Info: `makeinfo` absent, conditional manual build unavailable.
- Remaining: `apropos-documentation` runtime nil-string error; `describe-bindings` line differences; mode help differences; tmm-menubar, view-lossage, help-go-back batch simulation, other `describe-*` cases and non-covered apropos variants remain.

## Commits

- `35687b2ab` initial help parity ledger.
- `9f6a68d1e` fix GNU global menu initialization (pushed).
- `500e3dc4c` source attribution and GNU source-history restoration; `9ad6276ad` source path normalization; `df847023c` key help row; `16a25bf4e` fundamental-mode source mapping and mode-help row (all pushed).

## Current fixes

GNU help remains the source for help text. `emacs-help.el` normalizes virtual bootstrap paths and adds source-file resolution based on GNU-observed definitions. `nemacs-loadup.el` restores the vendored GNU `subr.el` source history before menu initialization. Source and menu selfgate rows both pass on the prebuilt runtime.

## Blockers / next work

- A dedicated source-map row now passes after the source-map helper resolves the GNU `.el` source file next to its loaded `.elc`; census moved to 162 equal with no regressions.
- Custom variable/group/face/save row: 1 compared, 1 equal. GNU `custom-file` requires `user-init-file` to be non-nil; binding both to the existing scratch path makes the requested save behave as expected.
- `ert-run-distilled` under GNU Emacs fails loading `nelisp-emacs`, a runtime-only library; runtime `target/nelisp -Q --batch -l test/cxhelp1-menu-helper-test.el -f ert-run-tests-batch-and-exit` passes 2/2.
- Theme sweep: 24/24 GNU Emacs 31.1 shipped themes load in GNU and runtime when the staged GNU `etc/themes` directory is explicitly added. Output records theme names/statuses only, no path.
- Info: `makeinfo` is not installed (`command -v makeinfo` returns no path), so the conditional Info manual generation is unavailable here.
- `help-go-back` batch attempt: GNU `help-xref-stack` was populated after function/variable descriptions, but `help-go-back` still raised `user-error: No previous help buffer` under noninteractive invocation. Need an interactive command-context simulation. `view-lossage` not yet scripted.
- Dynamic runtime build succeeded, but its binary cannot consume the pre-existing dump format. A runtime-dump regeneration attempt failed because `build/nemacs-bootstrap.el` was missing.
- Next, isolate the remaining `describe-mode` output causes, then add `describe-bindings` and `describe-keymap` rows. Script remaining Info, customization, theme, menu-command and navigation families; expand key help with unbound and prefix cases. Do not overlap cloud/gui2 built-in/consp/docstring fixes.
- Before final push, run required ERTs, gates, preflight and tier-precheck; record any inability to run with exact cause.

## anvil

- Used: `defs-index-rebuild`, `file-read`, `file-create`, `nested-parens-check`, `ert-run-distilled`.
- `anvil-call --list` intermittently returned no server answer; ERT was misleading for a runtime-only test file because it launched GNU Emacs without `nelisp-emacs`.
- Useful additions: a runtime-aware distilled ERT mode and a selfgate option to normalize/check `.el` versus `.elc` source paths.
