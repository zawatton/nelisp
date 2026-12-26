# cxspeed2 handoff

- Compared: 13 committed rows / 356 outputs, all matched. After the native char leaf change, 5 selfgate rows / 62 outputs matched. Direct shape checks for `forward-line`, `beginning-of-line`, `line-number-at-pos`, and `count-lines` also matched 3/3 each.
- Fixed: 2 functions (`char-after`, `char-before`) in the existing `nl_gb_fast` leaf. The explicit-integer path now skips current-point decoding/validation. Targeted timing and row results are in `docs/speed/cxspeed2.md`.
- Left: census for 26 requested functions; complete before/after table; instruction-profile-backed fixes; final gates.
- Profile limits: `perf` and `valgrind` are absent; direct `perf_event_open` is denied (`EPERM`); runtime CPU profiling fails because `profiler-cpu-start` is absent. Do not claim timing samples are instruction profiles.
- Harness attempts: the generated combined 34-function driver failed twice (Lisp EOF, then Python generator syntax). The forward-char row draft failed twice and was removed. The paired GNU source-load attempt failed twice on missing load-path dependencies. A later char-access row succeeded and matched.
- `goto-char` paired dynamic loop medians (2M calls): short old/new 13.02/13.63s, long 12.16/12.52s, multibyte 13.03/13.24s. No change kept.
- Environment: install is `/workspace/.cxspeed2-home/.nelisp-cloud` because `/home/agent` is read-only. Anvil uses `ANVIL_EMACS=/tmp/cxspeed2-emacs`.
- Previous count was 13 committed rows / 356 outputs; the new predicate row raises this to 14 / 360.
- Compared: 14 committed rows / 360 outputs matched (including the new `bolp`/`eolp` row); after the char leaf change, the five related rows / 62 outputs also matched. Direct checks for `forward-line`, `beginning-of-line`, `line-number-at-pos`, and `count-lines` matched 3/3 each.
- Fixed: 2 functions (`char-after`, `char-before`); 2 more censused (`bolp`, `eolp`). Left: 24 requested functions without a committed census row, the complete before/after table, instruction-profile-backed fixes, and final gates.
- Next: continue with `looking-at-p`, then insertion and buffer substring primitives. Predicate ratios are shape-sensitive; obtain instruction evidence before touching runtime code.
- New census: `looking-at-p` is compared on 3 shapes; its 5/5 semantic rows match. Totals now 15 committed rows / 365 outputs; 2 functions fixed, 3 further functions censused (`bolp`, `eolp`, `looking-at-p`), 23 requested functions still lack a committed census.
- Next: `insert-and-inherit`, `insert-char`, and `subst-char-in-region`; profile tool constraints remain unchanged.
- New census: `insert-and-inherit`, `insert-char`, and `subst-char-in-region` have nine shape timings and a 7/7 semantic row. Totals: 16 committed rows / 372 outputs; fixed 2; censused but unchanged 6; 20 requested functions still lack a committed census row.
- Next: `buffer-substring` and `buffer-substring-no-properties`. For `insert-char`, a repeated-character insertion path is a design candidate; do not implement without instruction evidence.
- Substring status: `buffer-substring` and `buffer-substring-no-properties` now have a 5/5 semantic comparison, but no timing. A minimal byte-compiled timing driver failed twice parsing (`bs-run-one` form and final `bs-run` form); no further retry of that harness. Next: census `make-marker` and marker setters using a fresh small driver.
- Totals: 17 committed rows / 377 matched outputs; fixed 2 functions; 8 additional requested functions semantically covered or censused; 18 requested functions still lack a committed timing row.
