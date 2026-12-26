# cxspeed5 handoff

## Progress

- Census: measured 8 of 40 operation/table/size groups: `all-completions` on list, alist, obarray, and hash table at 100 and 20,000 entries, using short prefix `item-0`. Long and multibyte prefixes remain for these groups.
- Speed changes: 2 functions fixed. No-predicate hash completion uses `hash-table-keys`, mutates its fresh key list to discard cons keys, and reuses list completion. Custom obarray completion uses the existing native prefix-filtered walker for ASCII prefixes and falls back for unsupported multibyte prefixes, case folding, regexps, predicates, and try-completion. Hash ratio fell from 90.46x to 7.84x at 100 entries and 71.13x to 8.26x at 20,000. The obarray fast-path profile fell from 0.97x to 0.30x at 100 entries and 9.75x to 3.24x at 20,000.
- Comparisons: `par-cxspeed5-hash-completions` passed 12/12 outputs; `par-cxspeed5-obarray-completions` passed 18/18. Both cover 100/20,000 entries, short/long/multibyte prefixes, exact result order, predicate/fallback behavior, and errors. Four related completion rows passed 24/24 outputs.
- Prior sweep: 22 rows / 974 outputs; 20 rows matched. `par-sort-predicate` differs in 2/137 outputs; `par-file-names2` differs in 5/419 outputs. No fixes yet for those mismatches.
- Left: 32 of the 40 operation/table/size groups are unmeasured, plus long/multibyte profiling variants for the measured groups. Completion styles, commands, and sort operations remain open.

## Blocker and next step

The current setup includes Callgrind and the runtime profiler works with the explicit prebuilt runtime (`--binary target/nelisp --dump build/nemacs-runtime.dump`). The newly installed dynamic runtime cannot consume the existing dump and its direct startup fails `obarrayp` for vector obarrays, so comparison tests continue against the prebuilt runtime with changed Lisp source loaded. Runtime hash candidate profiles used 50 iterations at 100 keys and one at 20,000; the matching empty-loop subtraction is performed by `native-profile.py`.

Anvil initially failed because batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/cxspeed5-home` fixes it. `defs-index-rebuild` succeeded (1,547 files, 33,684 definitions).

The hash completion change is supported by GNU `Fall_completions` in `src/minibuf.c`: C walks the hash slots and checks keys in place. The runtime's helper now avoids a key-by-key `mapcar` before list filtering. It passed `par-cxspeed5-hash-completions` 12/12; its prior shape tests cover error/predicate cases. The next steps are to reduce remaining list and hash ratios with an instruction profile, then profile the long and multibyte shapes. The 3.24x obarray gap is dominated by `wf_map_intern_table_w` and `wf_cb_lean_call`; inspect whether the existing walker can avoid per-symbol callback entry before proposing a new native entry.
