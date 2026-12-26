# cxspeed5 census (in progress)

Counts are local instruction evidence from Callgrind. GNU profiles subtract the same setup and empty loop. Unchanged list/alist rows use the prebuilt runtime. Hash before/after rows use base/current helper definitions loaded into the same prebuilt runtime harness. The obarray after rows profile the exact native prefix-filtered fast-path body, avoiding source-load residual. Ratios are local evidence. This sweep uses the short ASCII prefix `item-0`; long and multibyte prefixes remain to measure.

## `all-completions` by table kind

| Shape | GNU | Runtime before | Ratio before | Runtime after | Ratio after | Top three after profile |
|---|---:|---:|---:|---|
| list / 100 | 44,826.8 | 252,620.8 | 5.63 | 28,210.8 | 0.63 | `wf_cmpl_run_w`, `m5_fx_run_body`, `m5_fx_call_subr_resolved` |
| alist / 100 | 45,124.2 | 253,446.6 | 5.62 | 28,433.8 | 0.63 | `wf_cmpl_run_w`, `m5_fx_run_body`, `m5_fx_call_subr_resolved` |
| obarray / 100 | 887,494.1 | 863,703.3 | 0.97 | 267,666.9 | 0.30 | `wf_map_intern_table_w`, `wf_cb_lean_call`, `wf_vmproto_run` |
| hash / 100 | 45,925.6 | 4,154,037.3 | 90.46 | 359,973.3 | 7.84 | `emacs-minibuffer-builtins--plain-list-completions`, `wf_cb_lean_call`, `wf_vmproto_run` |
| list / 20,000 | 8,280,950.0 | 49,664,593.0 | 6.00 | 2,814,210.8 | 0.34 | `wf_cmpl_run_w`, `m5_fx_run_body`, `m5_fx_call_subr_resolved` |
| alist / 20,000 | 8,342,961.0 | 49,805,138.6 | 5.97 | 2,854,251.0 | 0.34 | `wf_cmpl_run_w`, `m5_fx_run_body`, `m5_fx_call_subr_resolved` |
| obarray / 20,000 | 8,938,191.0 | 87,144,013.0 | 9.75 | 28,968,952.0 | 3.24 | `wf_map_intern_table_w`, `wf_cb_lean_call`, `nl_bi_strlen` |
| hash / 20,000 | 8,392,998.0 | 596,917,479.0 | 71.13 | 69,361,918.0 | 8.26 | `emacs-minibuffer-builtins--plain-list-completions`, `wf_cb_lean_call`, `wf_vmproto_run` |

## `try-completion` by collection kind

These rows use short prefix `item-0`. Runtime profiles use the prebuilt runtime and subtract an empty loop. GNU profiles use the same generated list setup and empty loop.

| Operation / shape | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| list / 100 | 38,198.3 | 249,395.8 | 6.53 | `emacs-minibuffer-builtins--try-plain`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| list / 20,000 | 7,525,961.0 | 48,958,435.0 | 6.51 | `emacs-minibuffer-builtins--try-plain`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| alist / 100 | 38,385.1 | 250,943.9 | 6.54 | `emacs-minibuffer-builtins--try-plain`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| alist / 20,000 | 7,560,603.5 | 49,096,948.0 | 6.49 | `emacs-minibuffer-builtins--try-plain`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| obarray / 100 | 41,037.9 | 168,658.3 | 4.11 | `wf_map_intern_table_w`, `m5_fx_run_body`, `nl_bi_strlen` |
| obarray / 20,000 | 8,149,583.0 | 16,127,717.0 | 1.98 | `wf_map_intern_table_w`, `nl_bi_strlen`, `nl_bi_strptr` |
| hash / 100 | 39,322.5 | 1,025,632.4 | 26.08 | `m5_fx_run_body`, `m5_fx_run_cap_cells_w`, `m5_fx_cap_env_match` |
| hash / 20,000 | 7,617,130.4 | 193,261,664.0 | 25.38 | `m5_fx_run_cap_cells_w`, `m5_fx_run_body`, `m5_fx_cap_env_match` |

### Saved runtime entry for list and alist

The new comparison row covers 100 and 20,000 entries, short and exact prefixes, multibyte names, alist keys, predicates, predicate errors, invalid queries, and improper lists (32 outputs, all matching GNU). Profiles use 100 calls, 200 warmups, and an empty-loop subtraction.

| Shape | GNU | Runtime before | Ratio before | Runtime after | Ratio after | Top three after profile |
|---|---:|---:|---:|---:|---:|---|
| list / 20,000, exact `item-00005` | 23,435,521.3 | 49,089,679.2 | 2.10 | 11,563.0 | 0.0005 | `m5_fx_run_body`, `wf_cmpl_w`, `m5_fx_builtin_name` |

## `test-completion` by collection kind

These rows use short exact key `item-0`, present at the start of the list/alist and in the hash table. Obarray entries are symbols with matching names. GNU uses 50 calls per profile to reduce setup noise; runtime rows use the native profiler's empty-loop subtraction.

| Shape | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| list / 100 | 901.7 | 9,772.9 | 10.84 | `emacs-minibuffer-builtins--test-list`, `test-completion`, `m5_fx_run_body` |
| list / 20,000 | 807.1 | 18,554.0 | 22.99 | `m5_fx_callout_resolve`, `m5_fx_run_body`, `m5_fx_prepare_rec` |
| alist / 100 | 901.7 | 11,540.9 | 12.80 | `emacs-minibuffer-builtins--test-list`, `test-completion`, `m5_fx_run_body` |
| alist / 20,000 | 807.1 | 25,489.0 | 31.59 | `m5_fx_callout_resolve`, `m5_fx_run_body`, `nc_call` |
| obarray / 100, before | 705.4 | 46,822.7 | 66.37 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| obarray / 100, after | 705.4 | 29,288.5 | 41.52 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| obarray / 20,000, before | 676.3 | 46,309.7 | 68.47 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| obarray / 20,000, after | 676.3 | 29,541.7 | 43.68 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| hash / 100 | 833.8 | 77,442.1 | 92.89 | `nl_lex_walk_s`, `nl_lex_walk`, `nl_eval_inner_w` |
| hash / 20,000 | 630.5 | 72,943.0 | 115.69 | `nl_lex_walk_s`, `nl_lex_walk`, `nl_eval_inner_w` |

For the default exact string-key hash path, `test-completion` now uses `gethash` with a stable private missing-key marker. It declines when predicates, case folding, or completion regexps are active, and falls back to the full scan when the string key is absent so symbol keys and non-`equal` table tests keep GNU behavior. The direct path profile on a 20,000-entry hash fell from 72,943 to 765 instructions (115.69x GNU to 1.21x); the 100-entry case fell from 77,442 to 1,619 instructions (92.89x to 1.94x). The focused comparison row checks nil-valued keys, missing keys, symbol keys, an `eq` hash table, case folding, regexps, predicates, and predicate errors.

For a custom obarray with no predicate, case folding, or regexps, the runtime now returns the direct table lookup result as a boolean instead of routing through the helper that builds a one-element list. GNU's `Ftest_completion` calls `check_obarray` and `oblookup` directly. Paired warmed profiles fell from 46,823 to 29,289 instructions at 100 symbols and from 46,310 to 29,542 at 20,000 (37.4% and 36.2% lower). Filtered, predicate, invalid-vector, and type-error behavior remains on the comparison-tested paths.

For a long match at the end of the 20,000-item list (`item-19999`), GNU used 7,429,865 instructions and the prebuilt runtime used 43,063,110 (5.79x). Its profile charged 8.8M instructions to repeated `emacs-minibuffer-builtins--completion-name` calls. In a paired source-defined control, inlining that key extraction changed 153,486,323 to 131,129,063 instructions per call (14.6% lower); those absolute counts include interpreted call overhead, so the delta is the local before/after evidence. The change passed the focused list/alist test row for both sizes, multibyte names, case folding, regexps, predicates, and errors.

The hash `try-completion` row above is the pre-change profile. Its no-predicate branch now feeds the cleaned native hash-key list directly to the single-pass common-prefix loop, instead of building all matches and then scanning those matches again. The candidate profile fell from 1,025,632 to 356,668 instructions at 100 keys (26.08x to 9.07x GNU) and from 193,261,664 to 68,662,431 at 20,000 (25.38x to 9.01x). Predicate calls keep the previous result path. Lists and alists remain about 6.5x slower; the existing obarray walk is 1.98x slower at 20,000. `test-completion` has large dispatch costs across collections, with the direct hash-key branch described above.

## `completion-all-completions` by style

The table uses list keys `item-0` through `item-N`, point 6, and only the named completion style. GNU and runtime counts subtract an empty loop from the same setup.

| Style / size | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| basic / 100 | 73,758.0 | 404,145.2 | 5.48 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| basic / 20,000 | 7,740,201.8 | 50,795,548.0 | 6.56 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| partial-completion / 100 | 299,544.7 | 2,636,370.2 | 8.80 | `m5_rx_plain_run`, `nlre--nat-sm`, `m5_fx_run_body` |
| partial-completion / 20,000 | 54,811,650.0 | 446,300,249.0 | 8.14 | `m5_rx_plain_run`, `nlre--nat-sm`, `emacs-minibuffer-builtins--completion-match-p` |
| substring / 100 | 321,685.5 | 2,562,125.7 | 7.97 | `m5_rx_plain_run`, `nlre--nat-sm`, `m5_fx_run_body` |
| substring / 20,000 | 64,263,293.0 | 463,233,890.0 | 7.21 | `m5_rx_plain_run`, `nlre--nat-sm`, `emacs-minibuffer-builtins--completion-match-p` |
| flex / 100 | 369,448.0 | 10,378,648.5 | 28.09 | `wf_vmproto_run`, `substring-no-properties`, `nl_n4_push_words` |
| flex / 20,000 | 252,349,754.0 | 3,540,137,679.0 | 14.03 | `wf_vmproto_run`, `m5_fx_run_body`, `nc_enter` |
| initials / 100 | 23,977.6 | 76,628.1 | 3.20 | `wf_vmproto_run`, `nl_rxc_inclass`, `nl_word_data` |
| initials / 20,000 | 50,156.0 | 216,333.0 | 4.31 | `nl_rxc_inclass`, `nl_rxc_member`, `nl_rxc_first` |

Flex is the largest measured remaining ratio. Its top costs are generated bytecode and word processing; a native dynamic-programming matcher is a new design. Partial-completion and substring are dominated by repeated regexp execution (`m5_rx_plain_run`), while initials is dominated by regexp-class matching. Those paths need shape profiles before any code change.

## Completing-read table functions

The dynamic-table cases use `completion-table-dynamic` over 100 or 20,000 generated string keys. The metadata cases use a table function that returns fixed `category` metadata. File-name cases call `read-file-name-internal` in a small writable home directory and the GNU source `lisp/` directory (the latter has about 10,000 entries). Counts subtract an empty loop; filesystem rows are local to this machine.

| Table / shape | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| file names / small home | 129,373.2 | 573,526.9 | 4.43 | `m5_fx_run_body`, `wf_eqd_cons`, `nl_ht_key_hash` |
| file names / large source dir | 6,100,155.8 | 6,958,354.3 | 1.14 | `nl_n4_apply_raw_w`, `wf_vmproto_run`, `nl_string_read64` |
| dynamic table / 100 | 41,555.5 | 300,899.0 | 7.24 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| dynamic table / 20,000 | 7,701,312.0 | 50,777,160.0 | 6.59 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| metadata table / 100 | 4,413.4 | 171,618.6 | 38.89 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| metadata table / 20,000 | 10,746.0 | 223,734.0 | 20.82 | `nl_directcall_invoke_id`, `nc_boxed_subr_call`, `nc_call` |

The file-name table is near GNU on a large directory. Dynamic tables inherit the list scan cost. Metadata lookup has large runtime function-call overhead even though the table returns metadata directly; inspect `completion-metadata` dispatch before making it a change.

## `dabbrev-expand`

GNU and runtime both load `dabbrev` before the timed call. Each case prepares a buffer and subtracts the corresponding empty loop. The large case has 10,000 candidate lines and a final `can` prefix.

| Buffer shape | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| short ASCII | 94,368 | 844,984 | 8.96 | `m5_fx_run_body`, `wf_vmproto_run`, `wf_bytecode_execute_frame` |
| short multibyte | 95,499 | 1,486,493 | 15.56 | `m5_fx_run_body`, `wf_vmproto_run`, `nc_call` |
| 10,000 lines | 102,674 | 869,878 | 8.47 | `wf_vmproto_run`, `m5_fx_run_body`, `wf_bytecode_execute_frame` |

The runtime profiles warm `dabbrev` before the timed call so first-use bytecode verification is excluded. The remaining 8.5x to 15.6x gap is in the interpreter and expansion search path. A native dabbrev search entry would scan candidate word boundaries once per source buffer and check the prefix directly; expected work is O(buffer bytes) with no per-word Lisp callback. No dabbrev code changed in this pass.

## Completion and editing commands

These command profiles set up a real buffer and table, then subtract an empty loop with the same setup. The long completion case uses 20,000 list entries. `expand-abbrev` is GNU's command name; the requested `abbrev-expand` is not defined by GNU Emacs 31.1.

| Operation / shape | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| minibuffer-complete / 100 | 130,926 | 1,440,864 | 11.00 | `m5_fx_run_body`, `wf_vmproto_run`, `nl_word_data` |
| minibuffer-complete / 20,000 | 7,749,391 | 50,988,639 | 6.58 | `emacs-minibuffer-builtins--try-plain-list`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| minibuffer-complete / dynamic 100 | 132,705 | 1,627,817 | 12.27 | `m5_fx_run_body`, `wf_vmproto_run`, `nl_word_data` |
| minibuffer-complete / dynamic 20,000 | 7,751,680 | 51,213,828 | 6.61 | `emacs-minibuffer-builtins--try-plain-list`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| completion-at-point / 100 | 158,856 | 3,234,919 | 20.36 | `nl_directcall_invoke_id`, `nc_call`, `nc_boxed_subr_call` |
| completion-at-point / 20,000 | 7,775,754 | 52,782,580 | 6.79 | `emacs-minibuffer-builtins--try-plain-list`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| hippie-expand / short ASCII | 52,959 | 519,780 | 9.82 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `m5_fx_callout_prepared` |
| hippie-expand / short multibyte | 59,458 | 565,194 | 9.51 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `wf_vmproto_run` |
| hippie-expand / 10,000 lines | 45,827 | 936,084 | 20.43 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `m5_fx_callout_prepared` |
| expand-abbrev / short ASCII | 35,548 | 429,298 | 12.08 | `wf_vmproto_run`, `nl_alloc_symbol`, `nl_string_read64` |
| length sort / 100 | 227,145.5 | 168,279.0 | 0.74 | `wf_cb_lean_call`, `wf_vmproto_run`, `nl_sort_compare_callback` |
| length sort / 20,000 | 33,376,499.0 | 30,111,699.0 | 0.90 | `wf_cb_lean_call`, `wf_vmproto_run`, `wf_vl_gen` |
| alphabetical sort / 100 | 79,800.8 | 178,239.1 | 2.23 | `nl_sort_run_order`, `nl_bi_strlen`, `nl_bi_strptr` |
| alphabetical sort / 20,000 | 10,611,258.0 | 24,211,493.0 | 2.28 | `nl_sort_run_order`, `nl_bi_strlen`, `wf_append_prepend` |
| history sort / 100 | 223,855.9 | 636,120.2 | 2.84 | `m5_fx_run_body`, `wf_vmproto_run`, `nl_sort_run_order` |
| history sort / 20,000 | 38,124,547.0 | 97,794,712.0 | 2.57 | `m5_fx_run_body`, `wf_vmproto_run`, `nl_sort_run_order` |

The completion commands inherit the plain-list prefix scan gap. Length sorting is slightly faster than GNU in these two shapes; alphabetical and history sorting remain above target. Hippie expansion and `expand-abbrev` still run much slower than GNU after warmup; their interpreter and search costs need separate fixes.

## Change made

GNU's `Fall_completions` walks hash-table entries directly. The runtime's hash helper used `maphash` with a Lisp callback for every key even when no predicate was supplied. The no-predicate path extracts keys through the existing native `hash-table-keys` path, replaces cons keys in that fresh list with an ignored non-key, and reuses the list completion entry. This removes one Lisp `mapcar` callback and an extra list allocation while preserving GNU's string/symbol-only behavior. The predicate path retains its original key/value callback behavior.

The measured hash ratio improved from 90.46x to 7.84x at 100 entries and from 71.13x to 8.26x at 20,000 entries in the paired source-loaded profile. The obarray filter fast path reduced the candidate profile from 9.75x to 3.24x at 20,000 symbols and remains correct for short/long ASCII prefixes; multibyte prefixes take the original slow path. Both still need more work; the next step is to profile long and multibyte shapes and reduce the native walker/callback cost.

## Flex matcher probe (this continuation)

Added `par-cxspeed5-flex` with ten GNU-derived outputs covering an exact one-character match, short gaps, the 12-character profile case, no match, empty pattern, ignore-case, two multibyte shapes, and both argument type errors. The GNU golden was generated and checked through `anvil-golden`; the rebuilt runtime, with the package source loaded, matched 10/10.

The source fallback's direct matcher profile for `("fbr", "farfromsober")` is 120,975 instructions/call; GNU 31.1's C matcher is 2,048 (59.1x). Runtime top functions are `m5_fx_run_body` (60,036), `m5_fx_call_subr_resolved` (6,627), `m5_fx_leaf_access` (4,872), `nreverse` (4,248), and `nl_n4_push_words` (2,993). GNU's `src/minibuf.c` uses bounded preallocated M/D matrices and direct loops.

I compiled a prototype Gotoh native unit with the full standalone build. The build succeeded, but `m5_flex_cost_gotoh` is not a Lisp-visible function in the resulting image (`fboundp` is nil). A package wrapper cannot call a private generated unit helper. The implementation therefore needs a designed public native-entry boundary: export a typed entry with a wrapper-level dispatch/decline contract, or add the Gotoh loop to a public native unit that owns `completion--flex-cost-gotoh`. Expected hot-path cost after that boundary: O(pattern length × candidate length) scalar matrix work, bounded to GNU's 65,536-cell limit, O(pattern × candidate) scratch allocated once per call, no per-cell Lisp conses; preserve the Lisp fallback for unsupported sizes/representations. This is the next design decision; do not merge the unreachable prototype.

A `test-completion` wrapper experiment was backed out: dispatching list/alist input to the captured prelude entry measured 8.2M instructions on a 20,000-item last-key case, worse than the package path. A changed exact-string helper also failed to produce useful evidence because profiling the source-loaded interpreted helper measured 292M instructions for 100 last-key calls (the test path here is not comparable to the compiled package benchmark). No runtime claim or change remains from either experiment.

## List and alist `all-completions` native dispatch

The package bridge now captures the existing runtime `all-completions` entry and dispatches nil/list/alist collections through it. Obarrays, hash tables, and function tables keep their existing package paths. GNU 31.1's `Ftest_completion`/`Fassoc_string` source confirms the runtime table walker is the relevant owner path; the native entry preserves the list/alist predicate, case-fold, and regexp behavior in the focused row.

`par-cxspeed5-all-lists` compares 11 outputs: 100 and 20,000 element lists/alists, exact and missing keys, multibyte names, predicate, ignore-case, regexps, nil table, a constructed dotted list, and wrong-type query. Runtime matches GNU 11/11. Before/after instruction counts are in the table above: list/alist ratios improve from 5.63x/5.62x to 0.63x/0.63x at 100, and 6.00x/5.97x to 0.34x/0.34x at 20,000. Runtime profile top three: `wf_cmpl_run_w`, `m5_fx_run_body`, `m5_fx_call_subr_resolved`.

## Exact list `test-completion` comparison path

`emacs-minibuffer-builtins--test-list` now uses `equal` for the non-case-folded exact string comparison. It retains `compare-strings` for case folding and leaves symbol-name extraction, predicates, and regexp filters unchanged. The direct helper profile on a 20,000-string list fell from 9,186 to 8,098 instructions/call for an `item-0` hit (0.88x the prior cost), and from 113,685,543 to 88,234,584 for the final `item-19999` hit (0.78x). Top three after the early hit: `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id`; after the final hit: the same three. `par-cxspeed5-test-completion` checks small/large lists and alists, multibyte names, case and regexp behavior, predicates, and errors; it matched 6/6 after this change.


## Native string sort comparison guard

The compiled sort comparator now uses its native string order only when both string byte sequences are ASCII. Other strings decline to the compiled predicate, preserving GNU ordering for raw-byte and multibyte characters. The focused row covers list and vector sort, ASCII, Unicode, raw-byte, embedded NUL, `value<`, and wrong-type errors; GNU golden and runtime match 11/11. In `par-sort-predicate`, this removes the output 21 and 25 differences; one independent quit-flag mismatch remains at output 131.

| Shape | GNU instructions/call | Runtime after | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| 20,000 descending `item-NNNNN` strings, byte-compiled `string<` | 15,435,025 | 12,080,936 | 0.78 | `m5_string_order_words`, `wf_append_prepend`, `bf_length_list_w` |

GNU uses 3 measured sorts with the same generated input and subtracts 3 empty iterations. Runtime Callgrind uses native-profile.py's empty-loop subtraction. Counts are local evidence; the profile probes use a small callgrind-compatible wrapper that skips nemacs-runtime-dump-reinit, absent from the newly built standalone dynamic image.


## Current dynamic list `try-completion` probe

This same-size 20,000-entry `item-NNNNN` list uses prefix `item-0`. The base census runtime reached 48,958,435 instructions/call; the newly built dynamic image's captured native entry measured 2,459,819 (0.33x GNU). Calling the source Lisp one-pass helper directly measured 29,935,013, so the native entry remains the faster route. `par-cxspeed5-try-lists` passed 32/32 against GNU with the dynamic image.

| Shape | GNU | Base runtime | Current native entry | Current ratio | Direct Lisp helper | Top three current native functions |
|---|---:|---:|---:|---:|---:|---|
| list / 20,000, prefix `item-0` | 7,525,961 | 48,958,435 | 2,459,819 | 0.33 | 29,935,013 | `wf_cmpl_run_w`, `wf_cmpl_try_update`, `nl_bi_strlen` |


## Dynamic `all-completions` list prefix census

Profiles use a 20,000-entry list of `item-NNNNN` strings or `字-NNNNN` strings. Each call is Callgrind with an empty loop subtracted; GNU entries subtract two empty iterations, and runtime entries subtract two empty iterations in native-profile.py. Short and multibyte prefixes return 10,000 matches; the long prefix returns one.

| Shape | GNU instructions/call | Runtime current | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| list / 20,000, `item-0` | 8,289,036 | 8,405,313 | 1.01 | `wf_cmpl_run_w`, `wf_cmpl_nreverse`, `nl_cons_alloc` |
| list / 20,000, `item-19999` | 8,017,674 | 2,971,301 | 0.37 | `wf_cmpl_run_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| list / 20,000, `字-0` | 7,848,961 | 8,021,618 | 1.02 | `wf_cmpl_run_w`, `wf_cmpl_nreverse`, `nl_cons_alloc` |

## List-prefix reuse result (after)

The native completion loop now carries the successful list-prefix check through to the predicate/result step in the unused list index scratch word. Hash-table traversal keeps its index semantics. `test-completion` uses a separate native path and is included below as a census control. Callgrind counts subtract the empty loop. Ratios are runtime/GNU.

| Operation | Shape | GNU | Runtime after | Ratio | Top three runtime functions |
|---|---|---:|---:|---:|---|
| `all-completions` | list / 20,000 / short | 8,289,036 | 6,855,960 | 0.83 | `wf_cmpl_run_w`, `wf_cmpl_nreverse`, `nl_cons_alloc` |
| `all-completions` | list / 20,000 / long | 8,017,674 | 2,971,088 | 0.37 | `wf_cmpl_run_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| `all-completions` | list / 20,000 / multibyte | 7,848,961 | 8,115,755 | 1.03 | `wf_cmpl_run_w`, `wf_cmpl_nreverse`, `nl_cons_alloc` |
| `try-completion` | list / 20,000 / short | 816,797 | 771,845 | 0.94 | `wf_cmpl_run_w`, `wf_cmpl_try_update`, `nl_bi_strlen` |
| `try-completion` | list / 20,000 / long | 7,818,422 | 2,971,377 | 0.38 | `wf_cmpl_run_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| `try-completion` | list / 20,000 / multibyte | 773,902 | 788,739 | 1.02 | `wf_cmpl_run_w`, `wf_cmpl_try_update`, `nl_bi_strlen` |
| `test-completion` | list / 20,000 / short | 7,087,026 | 4,963,773 | 0.70 | `wf_cmpl_find_w`, `nl_bi_strlen`, `wf_cmpl_w` |
| `test-completion` | list / 20,000 / long | 7,398,571 | 10,230,472 | 1.38 | `wf_cmpl_find_w`, `nl_bi_strlen`, `nl_bi_strptr` |
| `test-completion` | list / 20,000 / multibyte | 6,646,378 | 4,763,713 | 0.72 | `wf_cmpl_find_w`, `nl_bi_strlen`, `wf_cmpl_w` |


After caching the query byte length once in `wf_cmpl_find_w`, the fresh dynamic build measured `test-completion` on lists as follows. This second harness uses `item-0` (first prefix), `item-19999` (last exact key), and a multibyte exact key present at entry 2; GNU runs use the same generated tables and empty-loop subtraction. The first two cases still scan most of the list. Comparison row `par-cxspeed5-test-completion` passed 6/6 outputs, including predicates and error cases.

| Shape | GNU | Runtime before | Runtime after | Ratio after | Top three after profile |
|---|---:|---:|---:|---:|---|
| list / 20,000 / short | 7,086,758 | 4,963,773 | 3,803,833 | 0.54 | `wf_cmpl_find_w`, `nl_bi_strlen`, `wf_cmpl_w` |
| list / 20,000 / long exact | 7,398,463 | 10,230,472 | 9,070,532 | 1.23 | `wf_cmpl_find_w`, `nl_bi_strlen`, `nl_bi_strptr` |
| list / 20,000 / multibyte exact | 6,839 | 4,763,713 | 4,453 | 0.65 | `wf_cmpl_find_w`, `wf_cmpl_w`, `nl_alloc_symbol` |


The freshly built runtime also supplied these long and multibyte rows for list and alist collections (20,000 entries). Profiles use two iterations with empty-loop subtraction; multibyte uses a matching key at entry 2, while long uses the last exact key. These complement the short-prefix rows above.

| Operation | Collection / shape | GNU | Runtime after | Ratio | Top three runtime functions |
|---|---|---:|---:|---:|---|
| `all-completions` | list / long | 8,021,655 | 2,971,528 | 0.37 | `wf_cmpl_run_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| `all-completions` | alist / long | 8,077,796 | 3,011,596 | 0.37 | `wf_cmpl_run_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| `all-completions` | list / multibyte | 5,709,642 | 4,364,302 | 0.76 | `wf_cmpl_run_w`, `nl_alloc_symbol`, `wf_cmpl_w` |
| `all-completions` | alist / multibyte | 5,762,850 | 4,904,300 | 0.85 | `wf_cmpl_run_w`, `nl_alloc_symbol`, `wf_cmpl_w` |
| `try-completion` | list / long | 7,845,776 | 2,971,685 | 0.38 | `wf_cmpl_run_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| `try-completion` | alist / long | 7,903,970 | 3,011,710 | 0.38 | `wf_cmpl_run_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| `try-completion` | list / multibyte | 5,532,876 | 4,364,472 | 0.79 | `wf_cmpl_run_w`, `nl_alloc_symbol`, `wf_cmpl_w` |
| `try-completion` | alist / multibyte | 5,589,211 | 4,904,470 | 0.88 | `wf_cmpl_run_w`, `nl_alloc_symbol`, `wf_cmpl_w` |
| `test-completion` | list / long | 7,398,064 | 9,070,532 | 1.23 | `wf_cmpl_find_w`, `nl_bi_strlen`, `nl_bi_strptr` |
| `test-completion` | alist / long | 7,457,384 | 9,610,528 | 1.29 | `wf_cmpl_find_w`, `nl_bi_strlen`, `nl_bi_strptr` |
| `test-completion` | list / multibyte | 6,977 | 4,453 | 0.64 | `wf_cmpl_find_w`, `wf_cmpl_w`, `nl_alloc_symbol` |
| `test-completion` | alist / multibyte | 3,752 | 4,503 | 1.20 | `wf_cmpl_find_w`, `wf_cmpl_w`, `nl_alloc_symbol` |

A current-runtime short-prefix reprofile gives `try-completion` list / 100 = 82,700 vs GNU 93,447 (0.89x) and list / 20,000 = 771,921 vs 820,424 (0.94x). Hash is still a large gap: 10,562,927 vs 94,040 at 100 (112.3x), and 104,085,590 vs 822,215 at 20,000 (126.6x). A trial sending cleaned hash keys to the captured entry reduced the 100-entry count but regressed 20,000 entries to 288,132,901; it was reverted. The next hash design must avoid the per-key interpreted path without increasing the long-table scan cost.

Before/after for the directly optimized `all-completions` list shapes: short 8,405,313 → 6,855,960 (0.82x before); long 2,971,301 → 2,971,088 (effectively unchanged); multibyte 8,021,618 → 8,115,755 (1.01x before). The short shape improved 18.4%. The multibyte shape remains slower than GNU. For `try-completion`, caching the query length moved short 904,653 → 849,712; skipping the known ASCII query prefix in best/candidate comparisons moved it again to 771,845 (0.91x versus the prior stage, 0.94x GNU). The multibyte try shape moved 835,601 → 788,739 (0.94x versus prior stage) and is now 1.02x GNU. Its earlier pre-prefix-cache short value was 2,459,819.


## Mixed byte and multibyte sort comparison

A minimized `sort` case containing ASCII, UTF-8 multibyte characters, and unibyte high bytes exposed an ordering mismatch in the native `string<`/`string>` comparator. Public pairwise `string<` agreed with GNU, isolating the issue to sort's native comparator. GNU `src/fns.c:string_cmp` compares decoded characters when either side is a non-ASCII multibyte string. The native fast path previously decoded only when both first bytes were high, and compared raw bytes in mixed cases. It now enters the existing range decoder when either first byte is high. The six minimal list/vector, reverse, and key shapes compare equal to GNU. The full `par-sort-predicate` row now differs at one non-sort output (quit/history buffer state).
