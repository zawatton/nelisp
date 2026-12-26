# cxspeed4 handoff

## Progress

- Items in census: 23. Shapes per item: 6.
- Compared rows: 0 / 138. Equal: 0. Fixed: 0. Left: 138.
- Runtime profiler: 46 bounded attempts, two for each item, all exited before invoking the operation with `native-profile: neither valgrind nor perf is installed`.
- A search of `/usr`, `/opt`, and `/tmp/nelisp-cloud` found no executable `perf` or `valgrind` outside `PATH`.
- Counter fallback: a direct Linux `perf_event_open` instruction-counter probe returned `Operation not permitted` (`perf_event_paranoid=2`).
- Tool installation fallback: `apt-get download valgrind` had no package candidate; `apt-get update` against configured Debian snapshot endpoints returned HTTP 403.
- GNU source inspected: `isearch-search`, `lisp/isearch.el:3727`. The runtime definition search returned no indexed match. No implementation was changed because no instruction profile established a cause.

## Next step

Make `valgrind` or `perf` available to this environment, or grant access to Linux instruction counters. Then rerun the census across all six shapes, rank by ratio, and handle each item from worst to best with GNU-source inspection, runtime-owner fixes, comparison rows, and per-item commit/push. Current blockers prevent valid instruction counts and therefore prevent evidence-based fixes.
