# cxhelp1 handoff

## Counts

- describe-function / describe-variable census: 400 compared, 229 equal, 156 net newly equal from the original 73/400 baseline, 171 left. NEWS lookup fixed 67 more cases and introduced one button-property regression; two GNU runs remain byte-identical after path/address redaction and offset remapping.
- Menu/easy-menu/widget rows: 2 compared, 2 equal; census inspected 107 global menu entries with no unresolved commands/keymaps. GNU `tmm-menubar` opens in a pseudo-terminal; runtime aborts the prompt with `emacs-minibuffer-no-input`, so interactive selection parity is left.
- Key family row: bound user command matches across `describe-key`, `describe-key-briefly`, and `where-is-internal`; `C-h C-h` resolves correctly but its help differs in implementation kind (GNU byte-code, runtime interpreted). This is recorded as the gui2-owned metadata group.
- Dedicated source attribution row: 1 compared, 1 equal.
- `describe-mode` fundamental-mode buffer row: 1 compared, 0 equal (268/318 lines match); GNU source header attribution fixed, remaining minor-mode listing and text differences remain.
- Sparse `describe-keymap` row matches (1/1). Global `describe-bindings` differs: GNU 2,251 lines, runtime 2,110; runtime adds frame/mode-line/tab-line mouse bindings and has different key alignment. I fetched `origin/cloud/gui2` (tip `5b7d5f319`); its relevant frame/menu/command-loop work is separate, and no changes from it were applied. Leave frame/menu binding inventory to that task.
- Apropos variants: `apropos-command`, `apropos-variable`, `apropos`, and `apropos-documentation` match. `apropos-library` remains different: function-history properties and docstring ellipsis differ; this may overlap GUI2 metadata/documentation work. Runtime `lisp-directory` is initialized from the loaded GNU apropos library path, with ERT.
- Face/symbol/char/text-property rows: 4/4 equal. Runtime maps default face `:fontset` `unspecified` to GNU nil, and maps `emacs-internal` encoding to `no-conversion`; both have ERT coverage.
- Customize variable/group/face/save row: 1 compared, 1 equal; GNU `custom-file` also needs non-nil `user-init-file` under `-Q`.
- Themes: all 24 staged GNU Emacs 31.1 themes load in both runtimes, 1 sweep row equal.
- Info: `makeinfo` absent, conditional manual build unavailable.
- Current dedicated rows: 18 total, 18 pass after adding normalized full buffer snapshots (text, point, faces/properties, buttons, selected local-map bindings). The previous textual mismatches in `apropos-library`, `describe-bindings`, `describe-mode`, and key help were not repeated under the exact current row inputs; retain the census distinction above. `tmm-menubar` runtime prompt, Info without makeinfo, and `custom-theme-load` absent in GNU 31.1 are documented environment/API limitations.

## Current item

- `test/cxhelp1-help-snapshot.el` supplies normalized, reproducible full-state capture; all 17 existing `par-cxhelp1-*` rows passed in one sweep (17/17). A new source resolver row (`track-mouse`) also passes (1/1), for 18/18 dedicated comparisons. The shared helper keeps large binding output binary safe by serializing code points. Committed and pushed as `ac73dc9a0`.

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
- Theme sweep: 24/24 GNU Emacs 31.1 shipped themes load in GNU and runtime when the staged GNU `etc/themes` directory is explicitly added. Output records theme names/statuses only, no path. `custom-theme-load` is not defined in GNU Emacs 31.1 (`fboundp` nil); no direct call can be compared.
- Info: `makeinfo` is not installed (`command -v makeinfo` returns no path), so the conditional Info manual generation is unavailable here.
- Help navigation/lossage rows both match: `help-go-back` called in `*Help*` after matching `fill-column` descriptions; `view-lossage` on clean batch key history.
- Dynamic runtime build succeeded, but its binary cannot consume the pre-existing dump format. A runtime-dump regeneration attempt failed because `build/nemacs-bootstrap.el` was missing.
- Census still has 171 left: implementation-kind/builtin classifications overlap cloud/gui2; the next independent cluster is source attribution. The C-variable resolver now correctly reports runtime-generated `emacs-c-vars-gnu.el` definitions as GNU `C source code` (row and ERT pass), but the census count did not move because tested `track-mouse` also lacks GNU variable documentation metadata in runtime. Find a source-only census case or record the doc metadata dependency before editing another source resolver path.
- Anvil became unavailable on this container: `anvil-call --list` and `anvil-call --help defs-index-rebuild` both timed out/no-response while its server attempted to create read-only `/home/agent/.emacs.d`. Further changes used focused `rg` and bounded source excerpts; restore anvil service if possible. No anvil patch was made because the failure is environmental, not a missing feature.
- Required checks: touched-file runtime ERT 7/7; all 18 dedicated rows pass; `unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory` pass; preflight all 12 gates pass with writable `XDG_CACHE_HOME=/tmp/nelisp-cxhelp1-cache`; tier-precheck passes after adding four source/startup helper pins.
- Remaining census decisions: the 75 implementation-kind/builtin cases are assigned to cloud/gui2 and must not be duplicated here; the 40 help-body and 26 alias presentation cases need that task’s built-in/docstring outcome before edits; 29 source attribution cases contain other metadata/body differences after source normalization, so no source-only change is justified by current evidence; one Gnus symbol cannot load because `gnus-mlspl` is not in this runtime and vendor edits are prohibited. Info lacks `makeinfo`; runtime `tmm-menubar` aborts in its minibuffer. These need owner/environment decisions, not another speculative help rewrite.
- Before final push, run required ERTs, gates, preflight and tier-precheck; record any inability to run with exact cause.

## anvil

- Used: `defs-index-rebuild`, `file-read`, `file-create`, `nested-parens-check`, `ert-run-distilled`.
- `anvil-call --list` intermittently returned no server answer; ERT was misleading for a runtime-only test file because it launched GNU Emacs without `nelisp-emacs`.
- Useful additions: a runtime-aware distilled ERT mode and a selfgate option to normalize/check `.el` versus `.elc` source paths.
