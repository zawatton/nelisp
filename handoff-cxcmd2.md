# cxcmd2 handoff

Updated: 2026-01-12

## Sweep status

- Resolved autoload library paths before applying excluded-directory filters; eligible inventory is now 1,309 unique commands.
- Previous 150-command sweep included out-of-scope textmodes commands and is provisional; fresh top-150 counts are pending.
- Before interactive-spec fix: 68 equal, 53 differing, 9 errored/timed out.
- Provisional previous sweep: 79 equal, 42 differing, 9 errored/timed out; scope correction requires a fresh comparison before these counts are authoritative.
- Skipped commands and original sweep reasons are in the task report; rerun data is in `/tmp/cxcmd2-v2/results.json` for this environment only.

## Completed fix

- Cause: `emacs-command-loop--build-args` used `split-string` on string interactive specs, leaking internal match data. GNU `call-interactively` parses the spec in C and preserves the caller's match data.
- Fix: preserve match data around the internal split.
- Minimal row: `test/par-cxcmd2-interactive-spec.el` / `.gnu`; rowdiff and ERT pass. GNU baseline reproduced byte-identically from `/tmp`.
- Landed and pushed interactive-spec fix as `5c078efc6`.
- Process-region fix: add a directory separator to the runtime input temp path. GNU `sort.el` uses `call-process-region`; its runtime path previously became `/tmpemacs-process-region-*`. Minimal row `test/par-cxcmd2-process-region-temp.el` and ERT pass; `sort-columns` now matches too.

## Next step

- Investigate the largest remaining actionable cluster by cause, starting with command setup/runtime fixture errors (`table-*`, `info-*`, `sort-columns`) and then the help/mode rows. Do not treat external/UI skips or 5-second command timeouts as ordinary value mismatches.
- Next: rerun the top 150 from the corrected 1,309-command inventory with four timed processes, then continue from the largest in-scope difference group. User-visible design decision: none identified.
