# cxspeed5 handoff

## Progress

- Census: measured 8 of 40 operation/table/size groups: `all-completions` on list, alist, obarray, and hash table at 100 and 20,000 entries, using short prefix `item-0`. Long and multibyte prefixes remain for these groups.
- Speed change: 1 function fixed. For no-predicate hash completion, the helper now uses `hash-table-keys` plus the existing list completion path; predicate calls retain the old callback behavior. The paired source-loaded Callgrind comparison fell from 4,154,037.3 to 1,720,819.2 instructions at 100 entries and from 596,917,479 to 153,790,457 at 20,000. GNU counts are 45,925.6 and 8,392,998, so ratios remain 37.46x and 18.33x.
- Comparison: new `par-cxspeed5-hash-completions` row passed 12/12 outputs, covering both sizes, short/long/multibyte prefixes, raw hash result order, predicate behavior, and errors. Four related rows also passed (24/24 outputs).
- Prior sweep: 20 rows / 944 outputs; 18 rows matched. `par-sort-predicate` differs in 2/137 outputs; `par-file-names2` differs in 5/419 outputs. No fixes yet for those mismatches.
- Left: 32 of the 40 operation/table/size groups are unmeasured, plus long/multibyte prefix variants for the 8 measured groups. The remaining completion styles, commands, and sort operations are also open. No other speed fixes yet.

## Blocker and next step

`tools/ai/native-profile.py` was attempted more than twice. It exits because neither `valgrind` nor `perf` exists in the environment. An `apt-get download valgrind` attempt failed because the configured package indexes have no candidate. This account is uid 1000; `sudo` is not installed, so there is no guest-permitted package install path. GNU Emacs 31.1 and `target/nelisp` are present, but no allowed instruction-count backend is available. Do not infer a performance fix without the required profile evidence.

Anvil initially failed because batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/cxspeed5-home` fixes it. `defs-index-rebuild` succeeded (1,547 files, 33,684 definitions).

Profiler access is now available; the setup `memcheck` banner is unrelated, and Callgrind profiles work. Next: profile the long and multibyte all-completions shapes, starting with the 20,000-entry obarray row (151.41x in the current census table), then fix the largest evidenced gap. Revisit the two observed correctness mismatches after the speed census.
