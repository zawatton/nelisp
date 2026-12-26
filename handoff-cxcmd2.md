# cxcmd2 handoff

Updated: 2026-01-12

## Sweep status

- Resolved autoload library paths before applying excluded-directory filters; eligible inventory is now 1,309 unique commands.
- Latest full sweep plus targeted fixes: compared=115, equal=108, fixed=22 fully equal sweep commands, left=7 (2 differing and 5 timed out), skipped=35. Three commands (`add-file-local-variable`, `add-file-local-variable-prop-line`, and `allout-outlinify-sticky`) now match GNU after preserving GNU's post-`substitute-command-keys` match data. `test/par-cxcmd2-substitute-command-keys-match-data.el` / `.gnu` passes selfgate and ERT. Seven fully equal commands from earlier runtime fixes are `bovine-grammar-mode`, `canlock-verify`, `apropos-command`, `bubbles`, `benchmark`, `add-change-log-entry`, and `add-change-log-entry-other-window`; `bookmark-set` now also compares equal with a visited file fixture. Bookmark fixtures use unique paths under `/tmp/cxcmd2-sandbox`; `bookmark-jump` and `bookmark-insert` work in both runtimes, and other-frame/window jumps are skipped. `sort-columns` and `hexl-mode` now compare equal after correcting command-state capture; add-file message property spans are canonicalized. Added a `customize-mark-as-set` wrapper that preserves match data; its comparison row and ERT pass. `calc-dispatch` and the two Helper commands receive exit keys; Helper's describe-bindings command uses a 30-second limit. The benchmark, raw-text, read-buffer, and search-failure rows pass.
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

- Fixed the bridge's identity stub for `substitute-command-keys` by installing GNU's implementation from `help.el`. The focused row `par-cxcmd2-substitute-command-keys` and ERT pass. A five-command recheck still leaves the same five match-data differences; next investigate the common match-data ownership paths, starting with `add-file-local-variable` and `substitute-command-keys` source loading.
- First differing line for `apropos`: runtime inserts `emacs-edit-sort-lines-direct` before GNU's `sort-lines`; this is a wider runtime symbol universe. The `apropos*` group shares that boundary, while `apropos-value` still times out only on runtime. Filtering runtime-private symbols is a design decision because it changes what users can discover.
- The sweep now supplies GNU source `lisp-directory` and installed `doc-directory` paths. `apropos-documentation` now completes instead of failing with `stringp, nil`; its remaining first mismatch is match data. `test/par-cxcmd2-search-failure.el` confirms GNU and runtime both retain match data after a noerror search failure; its ERT and rowdiff pass, so that is not the owner of the mode differences.
- Current differences: `:match-data` for `apropos-documentation` and populated `authinfo-mode`. The other three prior differences now match. Adjacent identical help-key properties are canonicalized in message capture. The `apropos-local-value` fixture sets `buffer-display-time` to a stable unique value in both runtimes. The 118-command census produced 101 equal / 12 different / 5 timeouts; targeted checks made `apropos`, `apropos-function`, `apropos-local-variable`, and `apropos-local-value` equal. `authinfo-mode` remains different in the populated sweep: entry match data is nil, runtime exits with `(69 70 69 70)` while GNU exits nil; direct mode calls match. The attempted around wrappers did not fix dispatch and were removed. `sort-lines` comparison row and ERT pass after loading the current interactive-call definition. Skip `calc` and `calc-dispatch` because Calc selects calculator windows and dispatches key events; skip `view-buffer` because it selects a display window. Current count: 115 compared, 108 equal, 2 different, 5 timed out, 35 skipped. Next: fix the two remaining differences, then take the timeout group.

## Repeated timeout/error cases

With prepared events and command-specific limits, `calc-dispatch` and both Helper commands complete. The remaining repeated timeouts are runtime `apropos-value` and both GNU/runtime `5x5-crack-mutating-best`, `5x5-crack-mutating-current`, `5x5-crack-randomly`, and `5x5-crack-xor-mutate`, including 30-second attempts. `apropos-value` still needs a prompt fixture; the four crack commands need a smaller deterministic fixture before a parity conclusion.
