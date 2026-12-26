# cxspeed4 handoff

## Progress

- Items in census: 23. Shapes per item: 6.
- Compared rows: 12 / 138. Rows at or below GNU: 9. Fixed: 0. Left: 126.
- Runtime profiler: Valgrind 3.24.0 was extracted under `/tmp` from `deb.debian.org` after the configured snapshot mirror failed. The first 12 shape rows now have GNU/runtime callgrind instruction counts and top-three runtime functions. Earlier 46 attempts predated this workaround.
- A search of `/usr`, `/opt`, and `/tmp/nelisp-cloud` found no executable `perf` or `valgrind` outside `PATH`.
- Counter fallback: a direct Linux `perf_event_open` instruction-counter probe returned `Operation not permitted` (`perf_event_paranoid=2`).
- Tool installation fallback: `apt-get download valgrind` had no package candidate; `apt-get update` against configured Debian snapshot endpoints returned HTTP 403.
- GNU source inspected: `isearch-search`, `lisp/isearch.el:3727`. The runtime definition search returned no indexed match. No implementation was changed because no instruction profile established a cause.

## Shape difference and design note

The small-buffer `isearch-update` rows are 2.273–2.277x GNU; the 10,000-line rows are 0.293x. Turning lazy highlight off still measured runtime 306,143.7 versus GNU 135,910.6 instructions/call, so lazy highlighting alone is not the cause. Top runtime rows are `m5_fx_run_body`, `wf_vmproto_run`, and `wf_bytecode_execute_frame`; they show interpreted-body dispatch dominates the visible profile. A native direct-call implementation of `isearch-update` would need to run hooks and Lisp callbacks, which direct-call native code cannot do. Design needed: isolate a native-safe update core and leave dynamic hooks/callbacks in Lisp; expected cost is one native entry for the safe core plus the same callback work. No function was changed without that boundary and a focused profile.

## Next step

Finish the census from item 3 (`query-replace` without regexp), continuing all six shapes with GNU/runtime instruction counts. Rank measured ratios; fix any owner with a focused instruction profile, comparison row, and per-item commit/push. Then update the compared/equal/fixed/left counts.

