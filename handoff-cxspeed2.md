# cxspeed2 handoff

- Compared: 13 committed rows / 356 outputs, all matched. After the native char leaf change, 5 selfgate rows / 62 outputs matched. Direct shape checks for `forward-line`, `beginning-of-line`, `line-number-at-pos`, and `count-lines` also matched 3/3 each.
- Fixed: 2 functions (`char-after`, `char-before`) in the existing `nl_gb_fast` leaf. The explicit-integer path now skips current-point decoding/validation. Targeted timing and row results are in `docs/speed/cxspeed2.md`.
- Left: census for 26 requested functions; complete before/after table; instruction-profile-backed fixes; final gates.
- Profile limits: `perf` and `valgrind` are absent; direct `perf_event_open` is denied (`EPERM`); runtime CPU profiling fails because `profiler-cpu-start` is absent. Do not claim timing samples are instruction profiles.
- Harness attempts: the generated combined 34-function driver failed twice (Lisp EOF, then Python generator syntax). The forward-char row draft failed twice and was removed. The paired GNU source-load attempt failed twice on missing load-path dependencies. A later char-access row succeeded and matched.
- `goto-char` paired dynamic loop medians (2M calls): short old/new 13.02/13.63s, long 12.16/12.52s, multibyte 13.03/13.24s. No change kept.
- Environment: install is `/workspace/.cxspeed2-home/.nelisp-cloud` because `/home/agent` is read-only. Anvil uses `ANVIL_EMACS=/tmp/cxspeed2-emacs`.
- Next: census `char-before` and `bolp` with current-dump direct byte-compiled loops, then continue down the function list.
