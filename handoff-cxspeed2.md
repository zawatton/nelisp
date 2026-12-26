# cxspeed2 handoff

- Compared: 13 rows / 356 output rows. The 12 baseline rows matched 349/349; `par-goto-char-speed2` matched 7/7 in the direct GNU 31.1 vs branch-dynamic comparison.
- Fixed: 0. `goto-char` was measured and its tentative `fboundp` removal was reverted: on the 2M-call paired dynamic runs, median old/new loop times were short 13.02/13.63s, long 12.16/12.52s, multibyte 13.03/13.24s. No speedup.
- Left: census for all 34 functions and 2–3 shapes; `docs/speed/cxspeed2.md`; instruction-profile-backed fixes; per-function tests; final gates.
- Profile limits: `perf` and `valgrind` are absent; direct `perf_event_open` is denied (`EPERM`); runtime `profiler-start 'cpu` fails because `profiler-cpu-start` is absent. No instruction profile is available here. Continue user-time loop census and record any function needing a new native design instead of guessing.
- Harness attempts: a generated combined 34-function driver failed twice (Lisp parse EOF, then Python generator syntax) and is recorded here. The paired GNU source-loading run also failed twice on missing load-path dependencies; runtime paired timing completed, but results were too noisy to justify a `goto-char` change.
- Environment: installation is `/workspace/.cxspeed2-home/.nelisp-cloud` because `/home/agent` is read-only. Anvil uses `ANVIL_EMACS=/tmp/cxspeed2-emacs`.
- Next: census `forward-char` with a direct byte-compiled loop and empty-loop subtraction, then fix only with evidence.
