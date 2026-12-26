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
