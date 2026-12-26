# cxcmd2 handoff

Updated: 2026-01-12

## Sweep status

- Resolved autoload library paths before applying excluded-directory filters; eligible inventory is now 1,309 unique commands.
- Latest full recheck: compared=118, equal=69, fixed=8 fully equal sweep commands, left=49 (44 differing and 5 timed out), skipped=32. Seven fully equal commands from earlier runtime fixes are `bovine-grammar-mode`, `canlock-verify`, `apropos-command`, `bubbles`, `benchmark`, `add-change-log-entry`, and `add-change-log-entry-other-window`; `bookmark-set` now also compares equal with a visited file fixture. Bookmark fixtures use unique paths under `/tmp/cxcmd2-sandbox`; `bookmark-jump` and `bookmark-insert` work in both runtimes, and other-frame/window jumps are skipped. `sort-columns` and `hexl-mode` retain match-data differences although their process-region and raw-text rows pass. Added a `customize-mark-as-set` wrapper that preserves match data; its comparison row and ERT pass. `calc-dispatch` and the two Helper commands receive exit keys; Helper's describe-bindings command uses a 30-second limit. The benchmark, raw-text, read-buffer, and search-failure rows pass.
- Earlier sweep was 95 equal, 26 differing, 8 errored/timed out; shared GNU paths and common `apropos-command` query added three matches before the latest harness source-loading change shifted one result.
- Skipped: `ediff-buffers`, `ediff-files`, `ediff-current-file`, `ediff-revision`, `ediff-buffers3`, `ediff-files3`, `ediff-merge-buffers`, `ediff-merge-files`, `Info-index`, `Info-directory`, `Info-goto-emacs-command-node`, `Info-goto-emacs-key-command-node`, `Info-mode`, `Info-on-current-buffer`, `Info-speedbar-browser`, `Info-split`, `Info-tagify`, `Info-validate`, `info-emacs-manual`, `info-lookup-symbol`, `bookmark-jump-other-frame`, `bookmark-jump-other-window`, `man`, `find-grep-dired`, `animate-birthday-present`, `ansi-term`. Reasons: window/manual dependency, external man/grep, display/sound, or terminal interaction.
- Per-command evidence for this environment is in `/tmp/cxcmd2-v7-results.json`.

## Completed fix

- Read-buffer default cause: GNU accepts a buffer object and converts it to its name before calling `read-buffer-function`; runtime rejected the object. Updated `emacs-minibuffer-read-buffer` to normalize buffer defaults and honor the hook. The minimal row `test/par-cxcmd2-read-buffer-default.el` / `.gnu` passes rowdiff, ERT, and GNU byte-stability from `/tmp`. `view-buffer` still differs in match data and remains open.

- Cause: `emacs-command-loop--build-args` used `split-string` on string interactive specs, leaking internal match data. GNU `call-interactively` parses the spec in C and preserves the caller's match data.
- Fix: preserve match data around the internal split.
- Minimal row: `test/par-cxcmd2-interactive-spec.el` / `.gnu`; rowdiff and ERT pass. GNU baseline reproduced byte-identically from `/tmp`.
- Landed and pushed interactive-spec fix as `5c078efc6`.
- Process-region fix: add a directory separator to the runtime input temp path. GNU `sort.el` uses `call-process-region`; its runtime path previously became `/tmpemacs-process-region-*`. Minimal row `test/par-cxcmd2-process-region-temp.el` and ERT pass; `sort-columns` now matches too. Landed as `905c7b810`.
- Harness determinism: override `random` with a fixed local sequence; `5x5-crack` and `bubbles` rows now match in separate processes. ERT and both rows pass; landed as `d9b4f0f68`.

## Next step

- First differing line for `apropos`: runtime inserts `emacs-edit-sort-lines-direct` before GNU's `sort-lines`; this is a wider runtime symbol universe. The `apropos*` group shares that boundary, while `apropos-value` still times out only on runtime. Filtering runtime-private symbols is a design decision because it changes what users can discover.
- The sweep now supplies GNU source `lisp-directory` and installed `doc-directory` paths. `apropos-documentation` now completes instead of failing with `stringp, nil`; its remaining first mismatch is match data. `test/par-cxcmd2-search-failure.el` confirms GNU and runtime both retain match data after a noerror search failure; its ERT and rowdiff pass, so that is not the owner of the mode differences.
- Current first-difference fields: `:match-data` for `sort-lines`, `sort-numeric-fields`, `sort-fields`, `sort-columns`, `align-regexp`, `calc-dispatch`, `apropos-library`, `delete-duplicate-lines`, `hexl-mode`, `list-colors-display`, `Helper-help`, `View-exit-and-edit`, `align`, `align-current`, `align-entire`, `align-highlight-rule`, `align-newline-and-indent`, `align-unhighlight-rule`, `allout-mode`, `allout-widgets-mode`, `apply-macro-to-region-lines`, `apropos-documentation`, `array-mode`, `authinfo-mode`, `auto-image-file-mode`, `auto-insert`, `auto-insert-mode`, `backward-to-word`, `battery`, `bs-cycle-next`, `bs-cycle-previous`, `buffer-face-mode`, `buffer-face-toggle`, `butterfly`, `calculator`, `checkdoc`, `checkdoc-comments`, and `checkdoc-continue`; `:text` for `apropos`, `apropos-variable`, `info`, `Helper-describe-bindings`, `apropos-function`, `apropos-local-value`, `apropos-local-variable`, and `apropos-user-option`; `:messages` for `describe-mode`, `add-file-local-variable`, and `add-file-local-variable-prop-line`; `:mode` for `calc-keypad`. Info manual commands and the two other-frame/window bookmark commands are skipped for display dependencies. The latest 118-command recheck is 69 equal / 44 different / 5 timeouts. Skipped 32 commands for display/window dependence. A minimal sort-lines probe still returns match data (1 2) after call-interactively despite preserving parsing in Lisp call-interactively; source-side fix attempts did not alter the runtime, so this needs investigation of the actual dispatched entry point. Next: investigate apropos output differences.

## Repeated timeout/error cases

With prepared events and command-specific limits, `calc-dispatch` and both Helper commands complete. The remaining repeated timeouts are runtime `apropos-value` and both GNU/runtime `5x5-crack-mutating-best`, `5x5-crack-mutating-current`, `5x5-crack-randomly`, and `5x5-crack-xor-mutate`, including 30-second attempts. `apropos-value` still needs a prompt fixture; the four crack commands need a smaller deterministic fixture before a parity conclusion.
