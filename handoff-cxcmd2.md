# cxcmd2 handoff

Updated: 2026-01-12

## Sweep status

- Resolved autoload library paths before applying excluded-directory filters; eligible inventory is now 1,309 unique commands.
- Corrected top-150 sweep: 129 commands run, 21 skipped; 95 equal, 26 differing, 8 errored/timed out.
- Before deterministic fixture seeding: 93 equal, 28 differing, 8 errored/timed out. Fixed two nondeterministic rows (`5x5-crack`, `bubbles`) by injecting the same local PRNG sequence in both command processes.
- Skips: all `ediff-*`/`Info-*` commands, `man`, `find-grep-dired`, and `animate-birthday-present`; reasons are window, manual, external command, or display/sound requirements.
- Per-command evidence for this environment is in `/tmp/cxcmd2-v3/results.json`.

## Completed fix

- Cause: `emacs-command-loop--build-args` used `split-string` on string interactive specs, leaking internal match data. GNU `call-interactively` parses the spec in C and preserves the caller's match data.
- Fix: preserve match data around the internal split.
- Minimal row: `test/par-cxcmd2-interactive-spec.el` / `.gnu`; rowdiff and ERT pass. GNU baseline reproduced byte-identically from `/tmp`.
- Landed and pushed interactive-spec fix as `5c078efc6`.
- Process-region fix: add a directory separator to the runtime input temp path. GNU `sort.el` uses `call-process-region`; its runtime path previously became `/tmpemacs-process-region-*`. Minimal row `test/par-cxcmd2-process-region-temp.el` and ERT pass; `sort-columns` now matches too. Landed as `905c7b810`.
- Harness determinism: override `random` with a fixed local sequence; the 5x5 and bubbles GNU rows now match in separate processes. ERT and both rows pass; harness commit pending.

## Next step

- Next: take the 10 `apropos*` differences as the largest in-scope family, separate search-universe/setup variance from runtime behavior, and fix any shared cause. Then investigate the mode/help rows and the 8 timeouts/errors. User-visible design decision: none identified.
