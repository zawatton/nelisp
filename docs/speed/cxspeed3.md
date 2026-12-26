# Primitive speed census, part 3

Measurements below use the GNU-byte-compiled driver the temporary driver `/tmp/cxs3-call-group.elc`, Callgrind Ir, 20,000 calls, and a matching empty-loop process subtracted. They are local evidence. The runtime here is the prebuilt cloud-pack runtime, which predates this branch; a current branch build is in progress, so these are the before table only.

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

Pending the current-branch build and profile-guided changes. Remaining census groups: closures, condition/catch/unwind, dynamic binding, symbol/default/hooks, file operations, time operations, collections, readers, and hashes/base64.
