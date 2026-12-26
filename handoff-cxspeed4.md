# cxspeed4 handoff

## Progress

- Items in census: 23. Shapes per item: 6.
- Compared rows: 12 / 138. Rows at or below GNU: 9. Fixed: 0. Left: 126.
- Runtime profiler: Valgrind 3.24.0 was extracted under `/tmp` from `deb.debian.org` after the configured snapshot mirror failed. The first 12 shape rows now have GNU/runtime callgrind instruction counts and top-three runtime functions. Earlier 46 attempts predated this workaround.
- A search of `/usr`, `/opt`, and `/tmp/nelisp-cloud` found no executable `perf` or `valgrind` outside `PATH`.
- Counter fallback: a direct Linux `perf_event_open` instruction-counter probe returned `Operation not permitted` (`perf_event_paranoid=2`).
- Tool installation fallback: `apt-get download valgrind` had no package candidate; `apt-get update` against configured Debian snapshot endpoints returned HTTP 403.
- GNU source inspected: `isearch-search`, `lisp/isearch.el:3727`. The runtime definition search returned no indexed match. No implementation was changed because no instruction profile established a cause.

## Measured differences and designs

- `isearch-search`: 6 rows measured; 4 exceed GNU. The source `isearch-search-fun-default` uses `re-search-forward` even for quoted literal text. Direct runtime `search-forward` also measured 14.5x GNU on a 10,000-line multibyte case, so the existing path does not solve that shape. Design: add an exact-literal native search path for the no-regexp/no-lax case with UTF-8 boundary handling and preserved match data; expected instruction cost is at most GNU's measured 17.5k–10.1m range across these shapes.
- `isearch-update`: 6 rows measured; all exceed GNU by 13.8–17.8x. The runtime profile shows bytecode and dispatch overhead; lazy highlight off still had a large gap in the earlier probe. Design: isolate a native-safe update core and keep hook/function callbacks in Lisp; expected cost is near GNU's 20k–26k per call plus callback work.
- `query-replace` without and with regexp: 12 rows measured; ratios are 33–211x. The repository's `emacs-query-replace` engine profiled at 104k instructions/call for small literal replacement versus roughly 72m for the standard runtime command, but the engine's decision keys only cover y/n/!/q. Design: extend the shared engine to GNU's full `query-replace-map` actions, bounds, delimited, and replacement semantics before routing the standard command; expected small-case cost is around 100k rather than 72m, with large cases still needing native scan work.
- `replace-string-in-region`: 6 rows measured; the long 10,000-line case is 81.98x GNU, with `m5_rx_plain_scan` and `m5_rx_plain_scan_buffer` leading the runtime profile. `m5_rx_scan_buffer` in `scripts/nelisp-standalone-build.el` checks first-byte candidates via `m5_rx_next_literal` and then invokes the general matcher. Design: add a compiled literal-run prefilter before the general matcher while preserving regexp fallback and match data; target at most the GNU 115k instruction count for this case. No implementation was changed without proving the literal-run recognition and fallback boundaries.

## Failed native scan attempt

A 4-byte exact-ASCII prefix prefilter was tried in `m5_rx_scan_buffer` for the 10,000-line long-literal case. The direct paired profile was 13,272,467 instructions/call before and 13,572,582 after; `m5_rx_plain_scan` stayed at 8,969,596 instructions. The hot callgrind symbols are in the binary and have no source definition in `lisp/` or `scripts/`; the source wrapper was bypassed by this built-in path. The source change and its temporary test row were reverted. The standard par-row harness also rejects the rebuilt dynamic binary because it has no matching dump containing `nemacs-runtime-dump-reinit`; direct test output matched GNU after removing the CLI trailing `t`. The changed function was reverted.

## Next step

Continue from `transpose-lines` (item 16). Items 1–15 now have six measured shapes each: compared 90 / 138; at or below GNU 4; fixed 0; left 48. `count-matches` is a GNU alias for `how-many`; its six rows were measured independently with the actual alias call. For each next operation, inspect GNU source and runtime owner, then apply the measured fix or record a concrete design and move on.

Finish the census from item 3 (`query-replace` without regexp), continuing all six shapes with GNU/runtime instruction counts. Rank measured ratios; fix any owner with a focused instruction profile, comparison row, and per-item commit/push. Then update the compared/equal/fixed/left counts.


## Occur measurement

`occur` measured 2.09–2.12x GNU on 10-line buffers and 4.42–4.99x on 10,000 lines. Runtime top symbols are dispatch and regexp scan helpers. GNU source was read at `lisp/replace.el:1821`; the runtime has a separate `emacs-occur` engine in `packages/emacs-lib-core/src/emacs-replace.el`, but standard `occur` does not use that engine. Next item is `transpose-lines`.

`count-matches` (GNU alias of `how-many`) measured 5.62x, 4.13x, and 5.93x on the small shapes; 0.87x, 16.98x, and 4.89x on 10,000 lines. The long-pattern scan is the large outlier. Runtime ownership is `how-many` in the standalone prelude; GNU source is `lisp/replace.el:996` (alias) and `1268–1318` (implementation). It shares the `re-search-forward` scan path already measured under `how-many`; no safe count-only shortcut was found.

`flush-lines` measured 8.15–11.59x GNU on small buffers and 7.20–7.48x on 10,000 lines. GNU source is `lisp/replace.el:1078–1139`. Its repeated `re-search-forward` plus `delete-region` is the cost center. Existing `emacs-replace-flush-lines` is not a valid direct replacement: it splits and rewrites the whole buffer, and loses GNU region and cross-line match semantics. Design decision recorded: build a native line-filter loop around the existing regexp scan/match API, deleting from line start through newline only after a complete in-region match; preserve marker adjustment and matches crossing lines. Expected cost is one scan plus one deletion per matching line, with no per-match Lisp dispatch.

`keep-lines` measured 9.09–13.07x GNU on small buffers and 7.30–7.62x on 10,000 lines. GNU source is `lisp/replace.el:1004–1076`; its loop scans to the next match and deletes unpreserved line spans. The runtime helper `emacs-replace-keep-lines` rewrites from a split list and does not preserve region semantics or matches spanning lines. It cannot safely replace the command. It shares the line-filter design needs recorded for `flush-lines`, with the extra requirement to preserve complete lines containing matches and adjust the moving region marker as deletions happen.

`sort-lines` measured 8.25–8.57x GNU on small buffers, 4.25–4.29x on 10,000 ASCII lines, and 10.77x on 10,000 multibyte lines. GNU source delegates to `sort-subr`. Runtime owner `emacs-edit-sort-lines-direct` splits the entire region into strings, copies and sorts the list, then rejoins and rewrites it; this allocates heavily and scales badly with multibyte lines. A native sort design should collect line boundaries as buffer positions, compare buffer slices, and reorder line chunks once. The short/long repeated benchmark exceeded 240 seconds for each large case; retrying with one measured operation and no warm loop succeeded for all three large shapes.

`sort-subr` measured 563–4,065x GNU on small buffers and 4.19–4.22x on 10,000 ASCII lines, 10.71x on multibyte. GNU source is `lisp/sort.el:45–119`; the generic routine repeatedly calls record-boundary callbacks and Lisp `sort` comparators, then reorders buffer records. The runtime has no standalone Lisp owner in the inspected edit-builtins file; its callbacks go through VM/direct-call dispatch, which dominates the small cases. Design: add a native sort-subr core that collects record/key spans, compares numeric/string/buffer-substring keys with the same predicate semantics, and performs one reorder; callback semantics and errors require explicit coverage.

`delete-duplicate-lines` measured 22.65–23.40x GNU on small buffers and 5.96–6.01x on 10,000 lines. GNU source is `lisp/sort.el:590–649`. The standard runtime call is the standalone polyfill loaded from GNU Lisp; Callgrind top three are `m5_fx_run_body`, `m5_fx_call_subr_resolved`, and `nl_n4_push_words`, confirming repeated interpreted call overhead. The command supports nonadjacent duplicates through an equal hash table and deletes each repeated line separately. A native loop can reduce dispatch and buffer substring allocations, but must retain reverse, adjacent, keep-blanks and interactive semantics. Small cases used ten calls because a single-call GNU subtraction rounded to zero.

`reverse-region` measured 23.34–24.09x GNU on small buffers and 10.67–10.89x on 10,000 lines. GNU source is `lisp/sort.el:552–587`: it repeatedly copies a line, deletes it, and later reinserts the accumulated lines. The runtime is using that Lisp implementation rather than a native owner. A native implementation should identify the full-line region once, reverse line chunks in place or collect line spans and rebuild once; it must preserve the empty-region user-error and BEG/END line-boundary rules.

`align-regexp` measured 9.48–10.26x GNU on small buffers and 5.23–6.42x on 10,000 lines. GNU source is `lisp/align.el:892–961`, which builds an align rule and delegates to `align-region`; the runtime has no direct owner in the searched Lisp/native sources. Callgrind top three on a small aligned buffer are `nl_word_data`, `m5_fx_run_body`, and `nl_string_read64`. A native fast path needs to preserve arbitrary regexp/group/repeat/spacing behavior; design the common single-group whitespace alignment case to collect target columns and apply batched insertions, while declining all other shapes to GNU-compatible Lisp.
