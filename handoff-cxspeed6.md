# cxspeed6 handoff

## Counts

- File and Dired comparison rows run on the rebuilt dynamic runtime: 18.
- Equal after the fix: 18; actual runtime mismatches fixed: 1 (`make-auto-save-file-name` no-visited-buffer fallback).
- GNU/runtime census shapes with instruction counts compared: 0.
- Items left: requested census and speed work, including all file, directory, Dired, write, VC, recentf, save-place, and desktop items.

## Completed item

`par-file-names2` now compares 419/419 rows. The prior one-row mismatch occurred when the test environment could not write either the current directory or `/var/tmp`; `make-auto-save-file-name` now also tries `temporary-file-directory`. The test binds a writable temp root and home, and reduces the check to a boolean so paths do not affect the GNU golden. `par-file-io` compares 170/170 after rebuilding with the current dump; its earlier mismatch came from the stale runtime/dump pair.

## Next step

Measure the next requested item (`file-attributes`) for short, long, and multibyte paths plus a 10,000-line buffer where applicable; compare GNU/runtime instructions with empty-loop subtraction and continue fixing measured differences.
