# cxspeed5 census (in progress)

Counts are local instruction evidence from Callgrind. GNU profiles subtract the same setup and empty loop. Unchanged list/alist rows use the prebuilt runtime. Hash before/after rows use base/current helper definitions loaded into the same prebuilt runtime harness. The obarray after rows profile the exact native prefix-filtered fast-path body, avoiding source-load residual. Ratios are local evidence. This sweep uses the short ASCII prefix `item-0`; long and multibyte prefixes remain to measure.

## `all-completions` by table kind

| Shape | GNU | Runtime before | Ratio before | Runtime after | Ratio after | Top three after profile |
|---|---:|---:|---:|---:|---:|---|
| list / 100 | 44,826.8 | 252,620.8 | 5.63 | 252,620.8 | 5.63 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| alist / 100 | 45,124.2 | 253,446.6 | 5.62 | 253,446.6 | 5.62 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| obarray / 100 | 887,494.1 | 863,703.3 | 0.97 | 267,666.9 | 0.30 | `wf_map_intern_table_w`, `wf_cb_lean_call`, `wf_vmproto_run` |
| hash / 100 | 45,925.6 | 4,154,037.3 | 90.46 | 359,973.3 | 7.84 | `emacs-minibuffer-builtins--plain-list-completions`, `wf_cb_lean_call`, `wf_vmproto_run` |
| list / 20,000 | 8,280,950.0 | 49,664,593.0 | 6.00 | 49,664,593.0 | 6.00 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| alist / 20,000 | 8,342,961.0 | 49,805,138.6 | 5.97 | 49,805,138.6 | 5.97 | `emacs-minibuffer-builtins--plain-list-completions`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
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

## `test-completion` by collection kind

These rows use short exact key `item-0`, present at the start of the list/alist and in the hash table. Obarray entries are symbols with matching names. GNU uses 50 calls per profile to reduce setup noise; runtime rows use the native profiler's empty-loop subtraction.

| Shape | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| list / 100 | 901.7 | 9,772.9 | 10.84 | `emacs-minibuffer-builtins--test-list`, `test-completion`, `m5_fx_run_body` |
| list / 20,000 | 807.1 | 18,554.0 | 22.99 | `m5_fx_callout_resolve`, `m5_fx_run_body`, `m5_fx_prepare_rec` |
| alist / 100 | 901.7 | 11,540.9 | 12.80 | `emacs-minibuffer-builtins--test-list`, `test-completion`, `m5_fx_run_body` |
| alist / 20,000 | 807.1 | 25,489.0 | 31.59 | `m5_fx_callout_resolve`, `m5_fx_run_body`, `nc_call` |
| obarray / 100 | 705.4 | 45,850.4 | 65.00 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| obarray / 20,000 | 676.3 | 47,113.0 | 69.66 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| hash / 100 | 833.8 | 77,442.1 | 92.89 | `nl_lex_walk_s`, `nl_lex_walk`, `nl_eval_inner_w` |
| hash / 20,000 | 630.5 | 72,943.0 | 115.69 | `nl_lex_walk_s`, `nl_lex_walk`, `nl_eval_inner_w` |

For the default exact string-key hash path, `test-completion` now uses `gethash` with a stable private missing-key marker. It declines when predicates, case folding, or completion regexps are active, and falls back to the full scan when the string key is absent so symbol keys and non-`equal` table tests keep GNU behavior. The direct path profile on a 20,000-entry hash fell from 72,943 to 765 instructions (115.69x GNU to 1.21x); the 100-entry case fell from 77,442 to 1,619 instructions (92.89x to 1.94x). The focused comparison row checks nil-valued keys, missing keys, symbol keys, an `eq` hash table, case folding, regexps, predicates, and predicate errors.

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
| short ASCII | 94,368 | 1,247,997 | 13.22 | `wf_bytecode_verify_run`, `nl_rxc_inclass`, `wf_vmproto_run` |
| short multibyte | 95,499 | 1,897,791 | 19.87 | `wf_bytecode_verify_run`, `m5_fx_run_body`, `wf_vmproto_run` |
| 10,000 lines | 102,674 | 1,271,001 | 12.38 | `wf_bytecode_verify_run`, `nl_rxc_inclass`, `wf_vmproto_run` |

The runtime spends about 150,000 instructions in bytecode verification on each call. A verifier cache keyed to the bytecode object's immutable identity could remove that repeated cost; expected savings are at most 150,000 instructions per call, leaving the regexp and search work to profile. No dabbrev code changed in this pass.

## Change made

GNU's `Fall_completions` walks hash-table entries directly. The runtime's hash helper used `maphash` with a Lisp callback for every key even when no predicate was supplied. The no-predicate path extracts keys through the existing native `hash-table-keys` path, replaces cons keys in that fresh list with an ignored non-key, and reuses the list completion entry. This removes one Lisp `mapcar` callback and an extra list allocation while preserving GNU's string/symbol-only behavior. The predicate path retains its original key/value callback behavior.

The measured hash ratio improved from 90.46x to 7.84x at 100 entries and from 71.13x to 8.26x at 20,000 entries in the paired source-loaded profile. The obarray filter fast path reduced the candidate profile from 9.75x to 3.24x at 20,000 symbols and remains correct for short/long ASCII prefixes; multibyte prefixes take the original slow path. Both still need more work; the next step is to profile long and multibyte shapes and reduce the native walker/callback cost.
