# cxspeed5 handoff

## Progress

- Census: measured 8 of 40 operation/table/size groups: `all-completions` on list, alist, obarray, and hash table at 100 and 20,000 entries, using short prefix `item-0`. Long and multibyte prefixes remain for these groups.
- Speed changes: 2 functions fixed. No-predicate hash completion uses `hash-table-keys` plus the list completion path, preserving key order and cons-key filtering. Custom obarray completion uses the existing native prefix-filtered walker for ASCII prefixes and falls back for unsupported multibyte prefixes, case folding, regexps, predicates, and try-completion. Hash ratio fell from 90.46x to 37.46x at 100 entries and 71.13x to 18.33x at 20,000. The obarray fast-path profile fell from 0.97x to 0.30x at 100 entries and 9.75x to 3.24x at 20,000.
- Comparisons: `par-cxspeed5-hash-completions` passed 12/12 outputs; `par-cxspeed5-obarray-completions` passed 18/18. Both cover 100/20,000 entries, short/long/multibyte prefixes, exact result order, predicate/fallback behavior, and errors. Four related completion rows passed 24/24 outputs.
- Prior sweep: 22 rows / 974 outputs; 20 rows matched. `par-sort-predicate` differs in 2/137 outputs; `par-file-names2` differs in 5/419 outputs. No fixes yet for those mismatches.
- Left: 32 of the 40 operation/table/size groups are unmeasured, plus long/multibyte profiling variants for the measured groups. Completion styles, commands, and sort operations remain open.

## Blocker and next step

`tools/ai/native-profile.py` was attempted more than twice. It exits because neither `valgrind` nor `perf` exists in the environment. An `apt-get download valgrind` attempt failed because the configured package indexes have no candidate. This account is uid 1000; `sudo` is not installed, so there is no guest-permitted package install path. GNU Emacs 31.1 and `target/nelisp` are present, but no allowed instruction-count backend is available. Do not infer a performance fix without the required profile evidence.

Anvil initially failed because batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/cxspeed5-home` fixes it. `defs-index-rebuild` succeeded (1,547 files, 33,684 definitions).

Profiler access is available. A dynamic build succeeded, but two attempts to run comparison rows with `target/nelisp-dynamic` failed: `build/nemacs-runtime.dump` is not a complete version-6 packed image for that binary, and using `target/nelisp-dynamic.cold` as the dump is also rejected. Direct dynamic startup reports `(obarrayp (make-vector 17 0))` as nil, so comparisons continue against `target/nelisp` with the changed Lisp source loaded. Next, take the largest remaining measured ratio (hash / 20,000, 18.33x), reduce its per-key work, and then profile long/multibyte shapes. The remaining 3.24x obarray gap is dominated by `wf_map_intern_table_w` and `wf_cb_lean_call`; a state-aware native completion entry is the next design if the existing walker cannot close it. Expected target is at or below GNU's 8.94M instructions for 20,000 symbols.
