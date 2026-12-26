# cxspeed2 handoff

- Compared: 12 existing selfgate rows, 349 rows total.
- Equal: 12 rows / 349 rows.
- Fixed: 0.
- Left: census for 34 requested functions and 2–3 shapes each; speed table; profile-backed fixes; per-function tests; final gates.
- Blocked attempt: generated a combined 34-function byte-compiled timing driver twice; first compile ended in EOF parsing, and the follow-up generator edit had a Python syntax error. Per the two-failure rule, this is recorded rather than retried as the same combined step.
- Next: establish a single-function GNU/runtime timing path, then use it to proceed function by function. `perf` and `valgrind` are unavailable; use long-loop user time with empty-loop subtraction.
- Environment: installed under `/workspace/.cxspeed2-home/.nelisp-cloud` because `/home/agent` is read-only. For anvil, set `ANVIL_EMACS=/tmp/cxspeed2-emacs` (wrapper uses `--init-directory /workspace/.cxspeed2-home/.nelisp-cloud/emacs-home`).
