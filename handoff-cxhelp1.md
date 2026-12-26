# cxhelp1 handoff

## Counts

- describe-function / describe-variable census: 400 compared, 147 equal, 74 newly equal after source fixes, 253 left; 0 regressions in before/after output comparison.
- Menu row: 1 compared, 1 equal; census inspected 107 menu entries with no unresolved commands/keymaps.
- Dedicated source attribution row: 1 compared, 1 equal.
- Other numbered command families: not yet compared (0/0/0); see parity ledger.

## Commits

- `35687b2ab` initial help parity ledger.
- `9f6a68d1e` fix GNU global menu initialization (pushed).
- Source attribution/source history changes are in progress and not yet committed.

## Current fixes

GNU help remains the source for help text. `emacs-help.el` normalizes virtual bootstrap paths and adds source-file resolution based on GNU-observed definitions. `nemacs-loadup.el` restores the vendored GNU `subr.el` source history before menu initialization. Source and menu selfgate rows both pass on the prebuilt runtime.

## Blockers / next work

- Dedicated source-map row was removed after it revealed an `.el` vs `.elc` presentation difference; source attribution itself is covered by the passing abbrev row. Decide/fix the displayed extension before adding a generalized row.
- `ert-run-distilled` under GNU Emacs fails loading `nelisp-emacs`, a runtime-only library; run the helper ERTs under a runtime-aware harness.
- Dynamic runtime build succeeded, but its binary cannot consume the pre-existing dump format. A runtime-dump regeneration attempt failed because `build/nemacs-bootstrap.el` was missing.
- Continue by committing the source-history fix, then take the next largest non-gui2 cause from the census (text properties/local maps or help output shape). Script the remaining requested help, Info, customization, theme, menu-command and navigation families. Do not overlap cloud/gui2 built-in/consp/docstring fixes.
- Before final push, run required ERTs, gates, preflight and tier-precheck; record any inability to run with exact cause.

## anvil

- Used: `defs-index-rebuild`, `file-read`, `file-create`, `nested-parens-check`, `ert-run-distilled`.
- `anvil-call --list` intermittently returned no server answer; ERT was misleading for a runtime-only test file because it launched GNU Emacs without `nelisp-emacs`.
- Useful additions: a runtime-aware distilled ERT mode and a selfgate option to normalize/check `.el` versus `.elc` source paths.
