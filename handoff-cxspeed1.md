# cxspeed1 handoff

## Progress

- Timing calls: 129 preliminary cells (43 functions × 3 shapes), three GNU/runtime runs each. These numbers are **not census evidence**: some long arguments were constructed inside each timed call, so the measured cost is confounded. Rebuild the harness with reusable input data before publishing the table.
- Comparison cases: 15 in `par-case-convert`, all 15 equal; nine earlier existing rows also passed (compare-strings, copy-sequence, intern, member, plist).
- Fixed: 0 functions. Left: 43 functions / 129 valid timing cells, then profile and fix each ratio above 1.0.
- `perf`, callgrind, and usable CPU-profiler samples are unavailable. ELP works for Lisp-level profile evidence.

## Case conversion design blocker

GNU `src/casefiddle.c` calls `casify_object` and scans/copies characters directly. The runtime Lisp path scans one character at a time and builds a list of pieces. ELP on 5,000 `downcase "ÖẞΣ"` calls attributed 1.36 s inclusive to `nelisp--case-object`, 0.358 s to `nelisp--case-prepare-table`, and 0.149 s to `nelisp-casetab--get-extra-slot` (instrumented, so use only as profile attribution).

An ASCII fast path through `nl_jit_downcase` / `nl_jit_upcase` was tried and reverted. Minimal repro on both `target/nelisp` and freshly built `target/nelisp-dynamic`: `(nl-jit-call-out-1 "nl_jit_downcase" "ABC")` signals `nelisp-unsupported-primitive`; the AOT names are not Lisp-bound. `fboundp` for the bridge is true but does not mean the operation is supported. Do not add a wrapper that calls it until the native bridge exposes this operation through an authorized non-Rust route. A viable design needs a callable native dispatcher plus an ASCII eligibility check for active case-table mappings and string properties; non-ASCII strings must keep the Unicode-aware Lisp path. Expected fast-path cost: O(n) validation plus O(n) native copy/map.

## Next

1. Rebuild the census harness with reusable arguments outside timed loops; keep subtracting an empty loop. Separate caller setup from target operation, and verify benchmark driver bytecode runs on both runtimes.
2. Profile the worst valid ratio. For string-to-number, GNU `src/lread.c:string_to_number` uses a tight digit loop. The runtime Lisp parser calls `nelisp-stdlib--digit-value` per digit; test a native-compatible approach against the full GNU syntax and errors before changing it.
3. Continue down the ratio list. For operations without a callable native entry (concat/string parsing/case conversion and list mutation), record a specific entry design and expected cost, then proceed to the next row.
