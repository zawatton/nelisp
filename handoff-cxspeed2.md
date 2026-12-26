# cxspeed2 handoff

- Compared: 13 committed rows / 356 output rows; all matched. Direct GNU/runtime checks: `forward-line`, `beginning-of-line`, `line-number-at-pos`, and `count-lines`, 3/3 shapes each.
- Fixed: 0. The tentative `goto-char` guard removal was reverted after paired runtime loops showed no stable gain.
- Measured: `forward-char`, `forward-line`, `beginning-of-line`, `line-number-at-pos`, and `count-lines` (short/long/multibyte, five repetitions); `goto-char` paired old/new loop. Data/designs in `docs/speed/cxspeed2.md`.
- Left: census for 28 requested functions; complete before/after table; instruction-profile-backed fixes; per-function tests; final gates.
- Profile limits: `perf` and `valgrind` are absent; direct `perf_event_open` is denied (`EPERM`); runtime CPU profiling fails because `profiler-cpu-start` is absent. Do not claim timing samples are instruction profiles.
- Harness attempts: the generated combined 34-function driver failed twice (Lisp EOF, then Python generator syntax). The forward-char comparison-row draft failed twice (unbalanced form, then extra close) and was removed. The paired GNU source-loading attempt failed twice on missing load-path dependencies. Use smaller drivers/rows.
- `goto-char` paired dynamic loop medians (2M calls): short old/new 13.02/13.63s, long 12.16/12.52s, multibyte 13.03/13.24s. No code change kept.
- Environment: install is `/workspace/.cxspeed2-home/.nelisp-cloud` because `/home/agent` is read-only. Anvil uses `ANVIL_EMACS=/tmp/cxspeed2-emacs`.
- Next: census `char-after` with a direct byte-compiled loop and empty-loop subtraction.
