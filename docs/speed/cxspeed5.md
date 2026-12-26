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

## `try-completion` and `test-completion` on lists

These rows use short prefix `item-0`. Runtime profiles use the prebuilt runtime and subtract an empty loop. GNU profiles use the same generated list setup and empty loop.

| Operation / shape | GNU | Runtime | Ratio | Top three runtime functions |
|---|---:|---:|---:|---|
| try / 100 | 38,198.3 | 249,395.8 | 6.53 | `emacs-minibuffer-builtins--try-plain`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| try / 20,000 | 7,525,961.0 | 48,958,435.0 | 6.51 | `emacs-minibuffer-builtins--try-plain`, `emacs-minibuffer-builtins--list-prefix-p`, `bf_compare_strings_bound` |
| test / 100 | 937.9 | 9,772.9 | 10.42 | `emacs-minibuffer-builtins--test-list`, `test-completion`, `m5_fx_run_body` |
| test / 20,000 | 19,393.0 | 18,554.0 | 0.96 | `m5_fx_callout_resolve`, `m5_fx_run_body`, `m5_fx_prepare_rec` |

`test-completion` uses a fast membership path at 20,000 entries and is slightly below GNU's count there. Its 100-entry call is dominated by runtime call overhead. `try-completion` follows the same repeated prefix comparison path as list `all-completions` and remains 6.5x slower in this short-prefix case.

## Change made

GNU's `Fall_completions` walks hash-table entries directly. The runtime's hash helper used `maphash` with a Lisp callback for every key even when no predicate was supplied. The no-predicate path extracts keys through the existing native `hash-table-keys` path, replaces cons keys in that fresh list with an ignored non-key, and reuses the list completion entry. This removes one Lisp `mapcar` callback and an extra list allocation while preserving GNU's string/symbol-only behavior. The predicate path retains its original key/value callback behavior.

The measured hash ratio improved from 90.46x to 7.84x at 100 entries and from 71.13x to 8.26x at 20,000 entries in the paired source-loaded profile. The obarray filter fast path reduced the candidate profile from 9.75x to 3.24x at 20,000 symbols and remains correct for short/long ASCII prefixes; multibyte prefixes take the original slow path. Both still need more work; the next step is to profile long and multibyte shapes and reduce the native walker/callback cost.
