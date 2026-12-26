# cxspeed6 handoff

## Counts

- GNU/runtime instruction shapes compared: 4 (three `file-attributes` paths and one multibyte absolute `expand-file-name` path).
- Current changed-definition comparison rows: 6; equal: 6. `par-file-speed-paths` is 20/20, `par-file-names2` 419/419, `par-file-name-local` 9/9, `par-file-name-handlers` 29/29, `par-file-name-tilde` 22/22, and `par-file-io` 170/170.
- Fixes completed: 1 committed (`make-auto-save-file-name` temp fallback); 1 current speed fix pending commit (`nelisp--expand-file-name-dispatch`).
- Census rows still pending: 25; current item still has a handler-dispatch design question.

## Current speed evidence

`file-attributes` multibyte path with an unibyte absolute default directory: GNU 26,660 Ir/op; runtime 130,397 before and 98,408 after (ratio 4.89 to 3.69). Isolated `expand-file-name` on the same multibyte absolute path with an unibyte absolute base: GNU 16,771; runtime 102,807 before and 69,317 after (ratio 6.13 to 4.13). With handler list nil, expanded-path runtime is 21,001 Ir/op. Profiles put `wf_eqd_cons`, `wf_eqd`, and `nelisp--non-remote-file-name-p` at the top.

## Design note and next step

The fast dispatch handles an absolute multibyte name without converting it through the slow expansion path. The default handler list still costs enough to leave this shape slower than GNU. A handler-dispatch redesign must preserve arbitrary file-name handlers and handler-list mutation semantics; target is at most 26,660 Ir/op on this corpus.

## Latest progress

Measured 3 additional shape rows: 500/5,000 sorted `directory-files`, plus 500-entry `directory-files-and-attributes`. Fixed `directory-files-and-attributes` by binding `default-directory` once and passing each returned name directly to `file-attributes`, removing one redundant `expand-file-name` per entry. GNU `dired.c` directly calls its internal file-attributes routine, so the per-entry Lisp handler lookup was also removed after the top-level directory handler check. A handler regression row confirms GNU behavior (zero per-entry handler calls). Comparison is 9/9 equal. Profile fell from 23,186,304 to 8,432,763 Ir/op (10.61x to 3.86x GNU). The remaining gap needs a compatible direct-stat design or native entry. Current `directory-files` ratios: 2.14x at 500 files and 1.44x at 5,000; unsorted 5,000-entry runtime was faster than GNU, so focus on sort path.

Counts: 7 speed census rows recorded; 3 additional runtime test shapes for `directory-files-and-attributes`; equal comparison rows 9; fixes committed 2. Remaining requested census shapes are still open, and no claimed completion of the task. Next profile the sort path for `directory-files` and address the highest measured ratio, then continue through remaining file, dired, VC, recentf, save-place, and desktop items.
