# Primitive speed census, part 3

The first sections record the prebuilt cloud-pack runtime baseline. The current-branch standalone build and pre-fix measurements appear later in this file. All counts are local Callgrind Ir/call after empty-loop subtraction.

| Function | Shape | GNU Ir/call | Runtime Ir/call | Ratio | Top profile functions |
|---|---:|---:|---:|---:|---|
| `funcall` | 0 args | 184.0 | 1180.1 | 6.41 | see profile note |
| `apply` | 0 args | 184.0 | 1180.0 | 6.41 | see profile note |
| `funcall` | 1 arg | 220.0 | 1207.4 | 5.49 | see profile note |
| `apply` | 1 arg | 220.0 | 1207.2 | 5.49 | see profile note |
| `funcall` | 2 args | 305.0 | 1339.4 | 4.39 | see profile note |
| `apply` | 2 args | 305.0 | 1339.2 | 4.39 | see profile note |
| `funcall` | 3 args | 357.0 | 1462.2 | 4.10 | see profile note |
| `apply` | 3 args | 357.0 | 1462.2 | 4.10 | see profile note |
| `funcall` | 4 args | 409.0 | 1653.3 | 4.04 | see profile note |
| `apply` | 4 args | 409.0 | 1653.4 | 4.04 | see profile note |
| `funcall` | 5 args | 460.0 | 1790.1 | 3.89 | see profile note |
| `apply` | 5 args | 460.0 | 1790.1 | 3.89 | see profile note |
| `funcall` | 6 args | 515.0 | 1937.5 | 3.76 | see profile note |
| `apply` | 6 args | 515.0 | 1937.5 | 3.76 | see profile note |

Worst-shape profile (`funcall`, 0 args) after loading the byte-compiled driver and measuring 20,000 calls, with an empty-loop profile subtracted: highest exclusive Callgrind frames were an anonymous generated block at `0x2151700`, `wf_bytecode_call`, and `wf_bytecode_call_leaf`; `nl_directcall_id` was fourth. The anonymous block is not symbolized in the prebuilt binary. This points to generic bytecode call dispatch as the dominant route, not the `apply` list shape.

The `funcall` and `apply` result values agree between GNU and runtime in the call sweep. Existing parity rows `par-call1` and `par-apply-bytecode` also pass. The `apply` and `funcall` counter rows are identical within rounding because both use a dynamic `+` callee and the same fixed argument words.

## Closure, control flow, and binding (prebuilt runtime)

The same Callgrind setup and empty-loop subtraction produced these additional rows. They measure one normal/error shape where applicable; all results matched in the loop driver (the runtime prints the eval result a second time, so its raw suffix is duplicated).

| Function | Shape | GNU Ir/call | Runtime Ir/call | Ratio | Top profile functions |
|---|---:|---:|---:|---:|---|
| closure call | 1 arg | 325.0 | 280.1 | 0.86 | pending isolated profile |
| `condition-case` | normal | 207.0 | 284.3 | 1.37 | pending isolated profile |
| `condition-case` | caught error | 2917.1 | 3711.8 | 1.27 | pending isolated profile |
| `catch` / `throw` | matching tag | 521.0 | 2258.3 | 4.33 | pending isolated profile |
| `unwind-protect` | normal exit | 496.0 | 2144.0 | 4.32 | pending isolated profile |
| dynamic binding | 1 variable | 57.0 | 28.9 | 0.51 | pending isolated profile |
| dynamic binding | 2 variables | 57.0 | 28.8 | 0.51 | pending isolated profile |
| dynamic binding | 3 variables | 57.0 | 28.9 | 0.51 | pending isolated profile |
| dynamic binding | 4 variables | 57.0 | 29.1 | 0.51 | pending isolated profile |
| dynamic binding | 5 variables | 57.0 | 28.7 | 0.50 | pending isolated profile |
| dynamic binding | 6 variables | 57.0 | 29.1 | 0.51 | pending isolated profile |
| dynamic binding | 7 variables | 57.0 | 28.7 | 0.50 | pending isolated profile |
| dynamic binding | 8 variables | 57.0 | 28.8 | 0.50 | pending isolated profile |
| `setq-default` | 1 variable | 304.0 | 12983.9 | 42.71 | pending isolated profile |
| `symbol-value` | bound symbol | 102.0 | 55.9 | 0.55 | pending isolated profile |
| `run-hooks` | one hook | 602.0 | 5322.4 | 8.84 | pending isolated profile |

Worst observed ratios in this group are `setq-default` and `run-hooks`. They are from the old prebuilt runtime and need current-branch measurements before a code change. The after table remains pending.

## After table

The final after table is pending runtime fixes. Remaining census groups: file/environment operations, split-line, and read; the current-branch reader and file harnesses still need valid shapes.


## Current branch baseline before fixes

The rebuilt standalone runtime was measured with Callgrind after subtracting an empty loop at the same iteration count. These are local instruction counts. Function rows below are a partial current-branch census; file/environment operations, `split-line`, and `read` still need valid current-branch measurements. “Profile pending” means the per-shape top three have not been extracted yet.

| Function | Shape | GNU Ir/call | Runtime Ir/call | Ratio | Top profile functions |
|---|---|---:|---:|---:|---|
| `funcall` | 0 args | 184.0 | 828.2 | 4.50 | profile pending |
| `funcall` | 1 args | 220.0 | 456.2 | 2.07 | profile pending |
| `funcall` | 2 args | 305.0 | 485.2 | 1.59 | profile pending |
| `funcall` | 3 args | 357.0 | 1008.3 | 2.82 | profile pending |
| `funcall` | 4 args | 409.0 | 1085.3 | 2.65 | profile pending |
| `funcall` | 5 args | 460.0 | 1123.3 | 2.44 | profile pending |
| `funcall` | 6 args | 515.0 | 1171.3 | 2.27 | profile pending |
| `apply` | 0 args | 184.0 | 828.2 | 4.50 | profile pending |
| `apply` | 1 args | 220.0 | 456.2 | 2.07 | profile pending |
| `apply` | 2 args | 305.0 | 485.2 | 1.59 | profile pending |
| `apply` | 3 args | 357.0 | 1008.2 | 2.82 | profile pending |
| `apply` | 4 args | 409.0 | 1085.2 | 2.65 | profile pending |
| `apply` | 5 args | 460.0 | 1123.2 | 2.44 | profile pending |
| `apply` | 6 args | 515.0 | 1171.2 | 2.27 | profile pending |
| `closure` | 1 arg | 325.0 | 280.2 | 0.86 | profile pending |
| `condition-normal` | normal | 207.0 | 284.4 | 1.37 | profile pending |
| `condition-error` | caught error | 2917.2 | 3711.9 | 1.27 | profile pending |
| `catch-throw` | matching tag | 521.0 | 1604.3 | 3.08 | profile pending |
| `unwind-protect` | normal exit | 496.0 | 2147.4 | 4.33 | profile pending |
| `dynamic-1` | 1 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `dynamic-2` | 2 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `dynamic-3` | 3 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `dynamic-4` | 4 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `dynamic-5` | 5 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `dynamic-6` | 6 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `dynamic-7` | 7 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `dynamic-8` | 8 variables | 57.0 | 29.2 | 0.51 | profile pending |
| `setq-default` | 1 variable | 304.0 | 10168.1 | 33.45 | profile pending |
| `symbol-value` | bound symbol | 102.0 | 56.3 | 0.55 | profile pending |
| `run-hooks` | one hook | 602.0 | 3691.4 | 6.13 | profile pending |
| `current-time` | one typical input | 8638.9 | 2534.1 | 0.29 | profile pending |
| `float-time` | now | 1074.1 | 723.6 | 0.67 | profile pending |
| `float-time` | arg | 10296.9 | 3588.4 | 0.35 | profile pending |
| `format-time` | short | 11083.0 | 70470.8 | 6.36 | m5_fx_builtin_name / nl_symcell_entry / nl_string_read64 |
| `format-time` | long | 11710.2 | 75882.7 | 6.48 | m5_fx_builtin_name / nl_symcell_entry / nl_string_read64 |
| `format-time` | multi | 26802.2 | 71766.5 | 2.68 | m5_fx_builtin_name / nl_symcell_entry / nl_string_read64 |
| `decode-time` | one typical input | 9668.5 | 10712.0 | 1.11 | profile pending |
| `make-string` | short | 8705.3 | 1221.0 | 0.14 | profile pending |
| `make-string` | long | 17000.9 | 2318.9 | 0.14 | profile pending |
| `make-string` | multibyte | 8848.0 | 2040.3 | 0.23 | profile pending |
| `make-vector` | short | 8664.3 | 1016.9 | 0.12 | profile pending |
| `make-vector` | long | 103011.4 | 2946.3 | 0.03 | profile pending |
| `make-vector` | multibyte | 8707.4 | 1071.1 | 0.12 | profile pending |
| `vconcat` | short | 8808.0 | 6857.0 | 0.78 | profile pending |
| `vconcat` | long | 34252.5 | 22681.5 | 0.66 | profile pending |
| `vconcat` | multibyte | 8834.8 | 25431.2 | 2.88 | profile pending |
| `aref` | short | 120.0 | 650.1 | 5.42 | nl_directcall_invoke_id / m5_fx_watch_spine / nl_root_frame |
| `aref` | long | 120.1 | 650.1 | 5.41 | nl_directcall_invoke_id / m5_fx_watch_spine / nl_root_frame |
| `aref` | multibyte | 184.1 | 420.6 | 2.28 | nl_directcall_invoke_id / m5_fx_watch_spine / nl_root_frame |
| `aset` | short | 135.1 | 671.2 | 4.97 | m5_fx_watch_spine / m5_fx_prepared_entry_kind / m5_fx_builtin_name |
| `aset` | long | 135.1 | 671.2 | 4.97 | m5_fx_watch_spine / m5_fx_prepared_entry_kind / m5_fx_builtin_name |
| `aset` | multibyte | 135.1 | 671.5 | 4.97 | m5_fx_watch_spine / m5_fx_prepared_entry_kind / m5_fx_builtin_name |
| `char-table-range` | short | 258.5 | 6835.6 | 26.44 | m5_fx_watch_shape / m5_fx_watch_spine / nl_env_lookup_val_w |
| `char-table-range` | long | 258.5 | 6835.5 | 26.44 | m5_fx_watch_shape / m5_fx_watch_spine / nl_env_lookup_val_w |
| `char-table-range` | multibyte | 278.5 | 6847.7 | 24.59 | m5_fx_watch_shape / m5_fx_watch_spine / nl_env_lookup_val_w |
| `string-to-list` | short | 17639.4 | 22705.4 | 1.29 | profile pending |
| `string-to-list` | long | 62203.9 | 85904.0 | 1.38 | profile pending |
| `string-to-list` | multibyte | 9004.3 | 19251.7 | 2.14 | profile pending |
| `read-from-string` | short | 9330.7 | 10512.3 | 1.13 | profile pending |
| `read-from-string` | long | 23905.3 | 45573.2 | 1.91 | profile pending |
| `read-from-string` | multibyte | 9239.6 | 10874.0 | 1.18 | profile pending |
| `prin1-to-string` | short | 25114.8 | 6161.4 | 0.25 | profile pending |
| `prin1-to-string` | long | 38173.3 | 9051.7 | 0.24 | profile pending |
| `prin1-to-string` | multibyte | 24735.7 | 7854.5 | 0.32 | profile pending |
| `md5` | short | 10001.2 | 30140.3 | 3.01 | m5_fx_primitive_id / generated frame / nl_cons_alloc |
| `md5` | long | 84274.0 | 77048.8 | 0.91 | profile pending |
| `md5` | multibyte | 19986.7 | 31753.7 | 1.59 | profile pending |
| `secure-hash` | short | 21511.3 | 55927.9 | 2.60 | profile pending |
| `secure-hash` | long | 90312.5 | 126948.4 | 1.41 | profile pending |
| `secure-hash` | multibyte | 23118.2 | 60747.6 | 2.63 | profile pending |
| `base64-encode-string` | short | 9023.4 | 6100.0 | 0.68 | profile pending |
| `base64-encode-string` | long | 83573.7 | 19005.0 | 0.23 | profile pending |


Current worst ratios are `setq-default` (33.45x), `char-table-range` (26.44x ASCII / 24.59x multibyte), and zero-argument `funcall` / `apply` (4.50x). `format-time-string` is 6.48x for the long format, `run-hooks` is 6.13x, `aref` is 5.42x, and `aset` is 4.97x. The hook implementation already has a native entry; a Lisp nil-value shortcut did not change this compiled call path and was reverted.

One runtime function (`set-default` / `setq-default`) has a measured native improvement. The expanded char-table range comparison is in `par-char-table-walk-reverse` and matches 22 / 22 output rows. A Lisp-only attempt to route owned vectors through generic `aref` regressed the matched loop and was reverted; a tag-8 native topology lookup is the remaining design.


## After table: set-default native entry

| Operation | Shape | GNU Ir/call | Runtime before | Ratio before | Runtime after | Ratio after | Top profile functions |
|---|---|---:|---:|---:|---:|---:|---|
| setq-default / set-default | one existing global symbol | 304.0 | 10,168.1 | 33.45 | 10,070.1 | 33.12 | m5_fx_callout_resolve, nc_call, nc_run |

The change reuses the already-resolved symbol entry in the native default setter instead of repeating mirror lookup and mutation-guard work. The current call/control sweep found no other measured row above a 0.3% increase. The par-varref1-buffer-cell row matched 23 / 23 rows against GNU after the rebuild.


## Reverted profile-guided experiments

| Function | Shape | GNU Ir/call | Runtime before | Ratio before | Trial runtime | Trial ratio | Top profile functions |
|---|---|---:|---:|---:|---:|---:|---|
| char-table-range | owned vector, ASCII/long | 258.5 | 6,835 | 26.44 | 71,756 | 277.6 | m5_fx_watch_shape, m5_fx_watch_spine, nl_env_lookup_val_w |
| run-hooks | one hook with one callback | 602.0 | 3,691 | 6.13 | 9,430 | 15.66 | m5_fx_callout_resolve, nc_call, nc_run |

Both trials were reverted after Callgrind showed a regression. `par-char-table-walk-reverse` remains 22 / 22 rows against GNU. `par-hooks` emits 45 / 45 rows; its one existing mismatch is the wrong-arity function object text for `run-hook-with-args`.

## File and environment census (before fixes)

Callgrind Ir/call after matched empty-loop subtraction. String and environment shapes used 1,000 or 10,000 calls; filesystem shapes used 100 calls because the larger sweep timed out. The multibyte `setenv` shape used 100 calls. The three top inclusive profile functions are listed per row.

| Function | Shape | GNU | Runtime | Ratio | Top profile functions |
|---|---|---:|---:|---:|---|
| expand-file-name | short relative | 23228.0 | 5552.1 | 0.24 | m5_fx_callout_resolve, nc_call, nc_run |
| expand-file-name | long absolute | 19240.3 | 8843.7 | 0.46 | m5_fx_callout_resolve, nc_call, nc_run |
| expand-file-name | multibyte relative | 24196.9 | 183781.7 | 7.60 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-directory | short | 6392.7 | 2219.2 | 0.35 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-directory | long | 11956.6 | 3070.7 | 0.26 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-directory | multibyte | 6569.0 | 2188.5 | 0.33 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-nondirectory | short | 6389.6 | 2236.2 | 0.35 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-nondirectory | long | 11986.0 | 4757.8 | 0.40 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-nondirectory | multibyte | 6591.2 | 2283.3 | 0.35 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-extension | short | 60916.0 | 38859.8 | 0.64 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-extension | long | 76344.2 | 211516.8 | 2.77 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-extension | multibyte | 61346.4 | 55468.3 | 0.90 | m5_fx_callout_resolve, nc_call, nc_run |
| file-exists-p | existing path | 16529.6 | 8119.2 | 0.49 | m5_fx_callout_resolve, nc_call, nc_run |
| file-exists-p | missing path | 17056.3 | 8337.7 | 0.49 | m5_fx_callout_resolve, nc_call, nc_run |
| file-exists-p | multibyte missing path | 36620.5 | 186874.4 | 5.10 | m5_fx_callout_resolve, nc_call, nc_run |
| file-attributes | existing path | 59863.3 | 8700.8 | 0.15 | m5_fx_callout_resolve, nc_call, nc_run |
| file-attributes | missing path | 17298.4 | 4431.1 | 0.26 | m5_fx_callout_resolve, nc_call, nc_run |
| file-attributes | multibyte missing path | 36954.1 | 186842.6 | 5.07 | m5_fx_callout_resolve, nc_call, nc_run |
| directory-files | short directory /tmp | 7629349.1 | 13259032.5 | 1.74 | m5_fx_callout_resolve, nc_call, nc_run |
| directory-files | long directory | 2595515.9 | 4381133.2 | 1.69 | m5_fx_callout_resolve, nc_call, nc_run |
| directory-files | multibyte directory | 28114.5 | 677868.8 | 24.11 | m5_fx_callout_resolve, nc_call, nc_run |
| locate-library | subr | 66426.4 | 2975851.5 | 44.80 | m5_fx_callout_resolve, nc_call, nc_run |
| locate-library | files | 66488.6 | 2977660.0 | 44.78 | m5_fx_callout_resolve, nc_call, nc_run |
| locate-library | multibyte missing library | 5322647.0 | 3474110.1 | 0.65 | m5_fx_callout_resolve, nc_call, nc_run |
| getenv | PATH | 16066.7 | 249810.4 | 15.55 | m5_fx_callout_resolve, nl_eval_inner_w, nl_eval_inner_cons_w |
| getenv | long missing name | 3071.1 | 94143.7 | 30.65 | m5_fx_callout_resolve, nl_eval_inner_w, nl_eval_inner_cons_w |
| getenv | multibyte present name | 4709.5 | 65925.2 | 14.00 | m5_fx_callout_resolve, nl_eval_inner_w, nl_eval_inner_cons_w |
| setenv | short name/value | 5987.1 | 58633.7 | 9.79 | m5_fx_callout_resolve, nc_call, nc_run |
| setenv | long name/value | 8454.2 | 143640.8 | 16.99 | m5_fx_callout_resolve, nc_call, nc_run |
| setenv | multibyte name | 3434347.2 | 217267.9 | 0.06 | m5_fx_callout_resolve, nc_call, nc_run |

## Reader census (before fixes)

The byte-compiled `read` driver passed an explicit buffer stream and reset point in both measured and empty loops. GNU and runtime values matched for all three shapes. The runtime has no `split-line` definition (`fboundp` is nil); GNU costs are shown for a possible native design, and no ratio exists yet.

| Function | Shape | GNU Ir/call | Runtime Ir/call | Ratio | Top profile functions |
|---|---|---:|---:|---:|---|
| read | short buffer expression | 914.1 | 22519.9 | 24.64 | m5_fx_callout_resolve, nc_call, nc_run |
| read | long list expression | 8220.9 | 52743.4 | 6.42 | m5_fx_callout_resolve, nc_call, nc_run |
| read | multibyte string expression | 1051.4 | 22912.5 | 21.79 | m5_fx_callout_resolve, nc_call, nc_run |
| split-line | short line | 70846.9 | n/a | n/a | Runtime function unavailable; GNU source is Lisp `simple.el` |
| split-line | long line | 75223.5 | n/a | n/a | Runtime function unavailable; GNU source is Lisp `simple.el` |
| split-line | multibyte line | 77752.2 | n/a | n/a | Runtime function unavailable; GNU source is Lisp `simple.el` |


## Base64 multibyte shape

`base64-encode-string` rejects a multibyte Lisp string on both sides. The measured shape first converts the multibyte text to UTF-8 bytes, then passes those bytes with `NO-LINE-BREAK=t`; GNU/runtime output matched exactly.

| Function | Shape | GNU Ir/call | Runtime Ir/call | Ratio | Top profile functions |
|---|---|---:|---:|---:|---|
| base64-encode-string | multibyte text preconverted to UTF-8 bytes | 4,813.1 | 6,148.8 | 1.28 | m5_fx_callout_resolve, nc_call, nc_run |


## After file-name-extension

The long basename uses a suffix regexp to avoid one interpreted `aref` call per character. Short basenames retain the single scan; the version helper is used only for special handlers, customized version rules, or version suffixes. The generated comparison row matches GNU 21 / 21, including backup names, multibyte input, errors, and match-data preservation.

| Function | Shape | GNU Ir/call | Runtime before | Ratio before | Runtime after | Ratio after | Top profile functions |
|---|---|---:|---:|---:|---:|---:|---|
| file-name-extension | short | 60,916.0 | 38,859.8 | 0.64 | 36,044.7 | 0.59 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-extension | long | 76,344.2 | 211,516.8 | 2.77 | 46,418.0 | 0.61 | m5_fx_callout_resolve, nc_call, nc_run |
| file-name-extension | multibyte | 61,346.4 | 55,468.3 | 0.90 | 52,912.9 | 0.86 | m5_fx_callout_resolve, nc_call, nc_run |


## After setenv

`setenv` now updates the first matching environment entry in one pass, or prepends a new entry when none matches. It preserves an unset name as an empty entry, handles multibyte names and values using the locale coding system, and expands values when `SUBSTITUTE-ENV-VARS` is non-nil. `par-setenv-speed` matches GNU 6 / 6, including type and invalid-name errors and non-string environment entries. These rows use a matched 1,000-call byte-compiled loop and empty-loop subtraction; counts are local Callgrind evidence.

| Function | Shape | GNU Ir/call | Runtime before | Ratio before | Runtime after | Ratio after | Top profile functions |
|---|---|---:|---:|---:|---:|---:|---|
| setenv | short name/value | 6,120.1 | 63,028.1 | 10.30 | 51,311.2 | 8.38 | m5_fx_callout_resolve, nc_call, nc_run |
| setenv | long name/value | 51,164.5 | 214,580.9 | 4.19 | 57,501.4 | 1.12 | m5_fx_callout_resolve, nc_call, nc_run |
| setenv | multibyte name/value | 3,639,532.5 | 86,282.3 | 0.02 | 67,814.2 | 0.02 | m5_fx_callout_resolve, nc_call, nc_run |


## After directory-files

`directory-files` now uses the runtime's raw readdir byte stream and native name scanner when those entries are available; it falls back to the existing readdir path otherwise. Dot entries, sorting, regexp filtering, count, full paths, and argument errors remain covered. `par-directory-files-speed` matches GNU 3 / 3 output rows.

| Function | Shape | GNU Ir/call | Runtime before | Ratio before | Runtime after | Ratio after | Top profile functions |
|---|---|---:|---:|---:|---:|---:|---|
| directory-files | short directory /tmp | 7,629,349.1 | 13,259,032.5 | 1.74 | 6,316,073.8 | 0.83 | m5_fx_callout_resolve, nc_call, nc_run |
| directory-files | long directory | 2,595,515.9 | 4,381,133.2 | 1.69 | 1,184,833.6 | 0.46 | m5_fx_callout_resolve, nc_call, nc_run |
| directory-files | multibyte directory | 28,114.5 | 677,868.8 | 24.11 | 433,769.8 | 15.43 | m5_fx_callout_resolve, nc_call, nc_run |
