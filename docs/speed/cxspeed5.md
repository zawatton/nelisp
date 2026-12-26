# cxspeed5 census (in progress)

Counts are local instruction evidence from callgrind. GNU profiles subtract the same setup and empty loop. Runtime profiles use `native-profile.py` with base/current Lisp definitions loaded into the prebuilt runtime in both body and empty-loop runs. This has startup/setup residual, so ratios are local comparison evidence, not portable bare-call claims. This sweep uses the short prefix `item-0`; long and multibyte prefixes remain to measure.

## `all-completions` by table kind

| Shape | GNU | Runtime before | Ratio before | Runtime after | Ratio after | Top three after profile |
|---|---:|---:|---:|---:|---:|---|
| list / 100 | 44,826.8 | 2,455,954.4 | 54.79 | 2,482,694.7 | 55.38 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| alist / 100 | 45,124.2 | 2,456,486.6 | 54.44 | 2,483,414.4 | 55.04 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| obarray / 100 | 887,494.1 | 16,107,813.0 | 18.15 | 16,134,361.0 | 18.18 | `m5_fx_run_body`, `nelisp_frame_stack_find_walk_bucket_m`, `nelisp_frame_stack_find_in_frame_m` |
| hash / 100 | 45,925.6 | 4,154,037.3 | 90.46 | 1,720,819.2 | 37.46 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` |
| list / 20,000 | 8,280,950.0 | 129,518,905.0 | 15.64 | 129,509,307.0 | 15.64 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `emacs-minibuffer-builtins--plain-list-completions` |
| alist / 20,000 | 8,342,961.0 | 129,664,118.0 | 15.54 | 129,669,019.0 | 15.54 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `emacs-minibuffer-builtins--plain-list-completions` |
| obarray / 20,000 | 8,938,191.0 | 1,353,383,013.0 | 151.42 | 1,353,373,319.0 | 151.41 | `nelisp_frame_stack_find_walk_bucket_m`, `nelisp_frame_stack_find_in_frame_m`, `nl_val_clone_into` |
| hash / 20,000 | 8,392,998.0 | 596,917,479.0 | 71.13 | 153,790,457.0 | 18.33 | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `emacs-minibuffer-builtins--plain-list-completions` |

## Change made

GNU's `Fall_completions` walks hash-table entries directly. The runtime's hash helper used `maphash` with a Lisp callback for every key even when no predicate was supplied. The no-predicate path now extracts keys through the existing native `hash-table-keys` path and reuses the list completion entry; cons keys are mapped to an ignored non-key so they keep GNU's string/symbol-only behavior. The predicate path retains its original key/value callback behavior.

The measured hash ratio improved from 90.46x to 37.46x at 100 entries and from 71.13x to 18.33x at 20,000 entries in the paired source-loaded profile. It remains slower than GNU; the next step is to profile long and multibyte prefixes, then address the remaining hash traversal cost.
