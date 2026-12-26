# cxspeed2 handoff

- Compared: 13 rows / 356 output rows. The 12 baseline rows matched 349/349; `par-goto-char-speed2` matched 7/7 in a direct GNU 31.1 vs branch-dynamic run.
- Fixed: 0. The tentative `goto-char` `fboundp` removal was reverted: paired runtime runs did not show a stable gain.
- Measured: `forward-char` short/long/multibyte, five repetitions each; table and native-entry design are in `docs/speed/cxspeed2.md`.
- Left: census for 32 requested functions; complete table; instruction-profile-backed fixes; per-function tests; final gates.
- Profile limits: `perf` and `valgrind` are absent; direct `perf_event_open` is denied (`EPERM`); runtime CPU profiling fails because `profiler-cpu-start` is absent. Do not claim the timing table is an instruction profile.
- Harness attempts: the generated combined 34-function driver failed twice (Lisp EOF, then Python generator syntax). The forward-char comparison-row draft failed twice (unbalanced form, then extra close) and was removed. Both failures are recorded; use a smaller row/driver next.
- `goto-char` paired dynamic loop medians (2M calls): short old/new 13.02/13.63s, long 12.16/12.52s, multibyte 13.03/13.24s. The guard change was not kept.
- Environment: install is `/workspace/.cxspeed2-home/.nelisp-cloud` because `/home/agent` is read-only. Anvil uses `ANVIL_EMACS=/tmp/cxspeed2-emacs`.
- Next: census `forward-line` with a small direct byte-compiled loop and empty-loop subtraction.
