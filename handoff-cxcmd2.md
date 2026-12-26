# cxcmd2 handoff

Updated: 2026-01-12

## Sweep status

- Resolved autoload library paths before applying excluded-directory filters; eligible inventory is now 1,309 unique commands.
- Latest recheck: 128 commands run, 22 skipped; 98 equal, 25 differing, 5 errored/timed out. Seven command fixes are reflected in the equal count: `bovine-grammar-mode`, `canlock-verify`, `apropos-command`, `sort-columns`, `bubbles`, `benchmark`, and `hexl-mode`. `benchmark` uses a valid form and fixed timing result; `hexl-mode` now decodes GNU's `raw-text` output coding. `calc-dispatch` and the two Helper commands now receive exit keys; Helper's describe-bindings command uses a 30-second limit. `test/par-cxcmd2-benchmark.el` and `test/par-cxcmd2-raw-text.el` pass rowdiff. The separate `read-buffer` row passes.
- Earlier sweep was 95 equal, 26 differing, 8 errored/timed out; shared GNU paths and common `apropos-command` query added three matches before the latest harness source-loading change shifted one result.
- Skipped: `ediff-buffers`, `ediff-files`, `ediff-current-file`, `ediff-revision`, `ediff-buffers3`, `ediff-files3`, `ediff-merge-buffers`, `ediff-merge-files`, `Info-index`, `Info-directory`, `Info-goto-emacs-command-node`, `Info-goto-emacs-key-command-node`, `Info-mode`, `Info-on-current-buffer`, `Info-speedbar-browser`, `Info-split`, `Info-tagify`, `Info-validate`, `man`, `find-grep-dired`, `animate-birthday-present`, `ansi-term`. Reasons: window/manual dependency, external man/grep, display/sound, or terminal interaction.
- Per-command evidence for this environment is in `/tmp/cxcmd2-v3/results.json`.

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
- Mode and view differences include `view-buffer`, `bookmark-bmenu-list`, `authinfo-mode`, `auto-image-file-mode`, `auto-insert-mode`, and `describe-mode`; their first mismatch is match data. `hexl-mode` was resolved by implementing the `raw-text` decode path. The message capture wrapper now saves match data, but the 128-command recheck remains 98 equal / 25 different / 5 errors, so it did not explain the group. `calc-dispatch`, `Helper-help`, and `Helper-describe-bindings` now finish with `x`/`q` events but remain different. Next: isolate the shared match-data owner with a minimal mode probe, then fix or document the remaining Info/UI boundary.

## Repeated timeout/error cases

With prepared events and command-specific limits, `calc-dispatch` and both Helper commands complete. The remaining repeated timeouts are runtime `apropos-value` and both GNU/runtime `5x5-crack-mutating-best`, `5x5-crack-mutating-current`, `5x5-crack-randomly`, and `5x5-crack-xor-mutate`, including 30-second attempts. `apropos-value` still needs a prompt fixture; the four crack commands need a smaller deterministic fixture before a parity conclusion.
