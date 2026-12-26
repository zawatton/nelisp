# cxcmd2 handoff

Updated: 2026-01-12

## Sweep status

- Top 150 candidates; 130 executed, 20 skipped for window/manual/external command constraints.
- Before interactive-spec fix: 68 equal, 53 differing, 9 errored/timed out.
- Current after fix: 78 equal, 43 differing, 9 errored/timed out; 10 prior mismatches now equal.
- Skipped commands and original sweep reasons are in the task report; rerun data is in `/tmp/cxcmd2-v2/results.json` for this environment only.

## Completed fix

- Cause: `emacs-command-loop--build-args` used `split-string` on string interactive specs, leaking internal match data. GNU `call-interactively` parses the spec in C and preserves the caller's match data.
- Fix: preserve match data around the internal split.
- Minimal row: `test/par-cxcmd2-interactive-spec.el` / `.gnu`; rowdiff and ERT pass. GNU baseline reproduced byte-identically from `/tmp`.
- Landed and pushed as the current interactive-spec fix commit.

## Next step

- Investigate the largest remaining actionable cluster by cause, starting with command setup/runtime fixture errors (`table-*`, `info-*`, `sort-columns`) and then the help/mode rows. Do not treat external/UI skips or 5-second command timeouts as ordinary value mismatches.
- Current remaining count: 43 differing plus 9 errored/timed out. User-visible design decision: none identified.
