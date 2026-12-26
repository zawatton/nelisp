# Handoff: cxspeed4

- Branch: `cloud/cxspeed4`, pushed after each completed item.
- Compared: 138 / 138 shapes. At or below GNU: 6. Fixed: 0. Left: 0.
- Completed through item 21 (`yank-pop`); only rectangle operations remain. Census uses empty-loop-subtracted Callgrind counts with GNU Emacs 31.1 and the runtime. Rows and top-three profiles are in `docs/speed/cxspeed4.md`.
- `how-many` is now fully populated; GNU source `lisp/replace.el:1268–1318` uses repeated `re-search-forward`. Its long 10,000-line shape is 16.77x GNU.
- Census complete: all 23 items and all six shapes per item were compared.

## Decisions recorded

Slow paths needing design before implementation include exact-literal regexp scanning; separating native-safe command cores from hooks; native line filtering; buffer-position based sort record collection; native line reversal and transpose; Unicode span conversion; and full kill-ring/property semantics. No Lisp/native source changed in this task turn, so there are no comparison tests for changed functions.

## Tool notes

Anvil read GNU and runtime definitions. Valgrind was extracted under `/tmp` because `perf` was unavailable/denied. The standard dump-based profiler stopped pairing after a dynamic rebuild, so direct paired Callgrind helpers were used for the census; top-three samples were checked with `native-profile.py` against the original runtime image and dump.

`kill-rectangle` completed. A first pair of harness attempts failed from missing args and malformed parentheses; after correcting the call, all six shapes passed. Ten-call large long/multibyte cases timed out; single-call profiles completed at 6.27x and 7.41x GNU.

`string-rectangle` completed the final six rows at 6.27–8.25x GNU. Final totals: 138 / 138 compared, 6 at or below GNU, 0 fixes, 0 unmeasured. Every remaining speed difference has a concrete design entry above or in the census notes; implementation requires a native buffer/search API decision and comparison coverage for the command semantics.
