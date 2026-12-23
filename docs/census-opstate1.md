# opstate1 census

## Measurement

Base `82acc15d1` (`origin/lane/speed-base-r178`), built and baked on the cloud
host on 2026-12-24. GNU Emacs 31.1 was run on the same host. The time columns
use the supplied byte-compiled probe, with the default of `lexical-binding` set
before compilation. Values are the best of five runs of 2,000 calls after
subtracting the empty loop. Values near zero are below the resolution of this
probe.

The Ir columns use Callgrind 3.24.0. Each row runs the same byte-compiled loop
at N=20,000 and N=0, retaining the last value so the compiler keeps the call.
The `opstate1-*` gate baselines include the loop. The form columns subtract the
corresponding empty loop as well. The per-function self deltas account for the
form total. Inclusive deltas overlap across callers. Negative deltas can
reflect the changed bytecode or cancellation noise.

The self-gate loads the census definitions only for a selected opstate1 row.
This keeps the corpus setup out of unrelated measurements. In paired
checks of `pbb`, loading the census with the shared harness moved the row
from about 6,176,000 to 6,254,000 Ir per call. Isolating the census restored
the row to about 6,176,000 Ir.

Full self and inclusive counts are in [opstate1-ir-functions.tsv](../bench/census/opstate1-ir-functions.tsv).

| Form | NeLisp ns | GNU ns | NeLisp Ir | GNU Ir | Largest NeLisp self Ir per form |
|---|---:|---:|---:|---:|---|
| `window-point` | 4474.5 | 22.9 | 38311.3 | 149.0 | `wf_vmproto_run` 6122.0, `m5_fx_run_body` 5285.0, `wf_bytecode_execute_frame` 2396.0 |
| `buffer-local-value fill-column in current buffer` | 2852.0 | 16.2 | 20657.9 | 188.0 | `nl_word_data` 2288.0, `wf_vmproto_run` 1577.0, `wf_bytecode_execute_frame` 1167.0 |
| `buffer-file-name` | 2156.0 | 20.6 | 13298.8 | 138.0 | `wf_vmproto_run` 1586.0, `nl_word_data` 1245.0, `wf_bytecode_execute_frame` 665.0 |
| `buffer-modified-p` | 3065.6 | 21.5 | 19120.5 | 145.0 | `m5_fx_run_body` 3834.0, `m5_fx_callout_prepared` 937.0, `wf_vmproto_run` 931.0 |
| `window-buffer` | 2194.0 | 23.2 | 18391.0 | 149.0 | `wf_vmproto_run` 3414.0, `m5_fx_run_body` 1982.0, `wf_bytecode_execute_frame` 1859.0 |
| `fset` | 1292.0 | 7.4 | 9282.5 | 62.0 | `nl_word_data` 1313.0, `nl_n3_special_bit` 1031.0, `nl_apply_builtin_w` 794.0 |
| `local-variable-p fill-column` | 1752.6 | 25.5 | 13911.5 | 189.0 | `nl_word_data` 2288.0, `wf_vmproto_run` 2038.0, `nl_pa_operation_w` 1332.0 |
| `default-value fill-column` | 2237.1 | 14.3 | 9251.4 | 158.0 | `nl_word_data` 1144.0, `wf_vmproto_run` 654.0, `nl_apply_do_globals_op_w` 606.0 |
| `get-buffer "*scratch*"` | 744.0 | 22.4 | 6958.9 | 233.0 | `m5_fx_run_body` 1616.0, `m5_fx_callout_prepared` 633.0, `get-buffer` 446.0 |
| `marker-position of point-marker` | 1111.5 | 139.6 | 9898.1 | 376.5 | `m5_fx_subr_argv` 581.0, `nc_boxed_subr_call` 570.0, `nl_n4_push_words` 511.0 |
| `copy-marker 5` | 1188.0 | 42.3 | 6764.8 | 397.4 | `copy-marker` 392.0, `nc_enter` 376.0, `nelisp-buffer--chain-marker` 320.0 |
| `random 10` | 505.1 | 24.2 | 5158.0 | 273.0 | `random` 786.9, `mod` 594.0, `nc_call` 319.2 |
| `put` | 402.6 | 18.1 | 3558.3 | 219.0 | `nl_n4_apply_raw_w` 378.0, `nl_word_data` 352.0, `nl_apply_builtin_leaf_381_w` 318.0 |
| `buffer-name` | 205.0 | 20.9 | 2634.0 | 138.0 | `buffer-live-p` 369.0, `buffer-name` 299.0, `buffer-live-p [nc_d_4115]` 233.0 |
| `save-match-data around point` | 1008.5 | 138.5 | 7525.6 | 1552.8 | `wf_bytecode_call_leaf` 490.0, `wf_bytecode_execute_frame` 481.0, `wf_vmproto_run` 465.0 |
| `with-current-buffer on current buffer around point` | 134.6 | 18.5 | 1916.9 | 185.0 | `wf_vl_gen` 514.0, `wf_vl_bq` 308.0, `wf_bytecode_save_state` 226.0 |
| `run-hooks` | 219.9 | 17.8 | 1638.8 | 197.0 | `run-hooks` 533.0, `wf_vl_call23` 137.0, `m5_fx_native_callout_row` 130.0 |
| `save-excursion around point` | 20.5 | 0.4 | 16413.8 | 407.5 | `m5_fx_subr_argv` 933.0, `nc_boxed_subr_call` 803.0, `nl_n4_push_words` 704.0 |
| `selected-window` | 20.5 | 0.5 | 2059.8 | 115.0 | `wf_vmproto_run` 1300.0, `wf_bytecode_vector_primitive` 372.0, `wf_vl_gen` 177.0 |
| `buffer-list` | 20.5 | 0.6 | 32368.2 | 1100.0 | `m5_fx_run_body` 14764.0, `m5_fx_call_subr_resolved` 5041.0, `nl_directcall_invoke_id` 3176.0 |
| `point-marker` | 22.1 | 0.5 | 5480.0 | 232.9 | `nelisp-buffer--chain-marker` 320.0, `nl_ht_reindex` 274.0, `nl_ht_reserve` 256.4 |

## Findings

- `window-point` spends 6,122 Ir in `wf_vmproto_run`, 5,285 in
  `m5_fx_run_body`, and 2,396 in `wf_bytecode_execute_frame`. These
  dispatcher costs alone are roughly 93 times GNU's full 149 Ir. Its
  checked record accesses in `wf_bytecode_vector_primitive` cost another
  2,380 Ir. `window-buffer` makes similar transitions despite its baked
  native row.
- `buffer-modified-p` takes about 19,120 Ir. The tick bridge alone takes
  9,088 inclusive Ir, behind the saved-tick lookup and the FX wrapper.
  `buffer-file-name` spends about 10,019 inclusive Ir in
  `buffer-local-value` out of 13,299 for the form.
- `buffer-local-value` and `default-value` pay for object decoding and
  generic variable-entry operations. Their self costs in
  `nl_word_data` are 2,288 and 1,144 Ir, respectively. The
  `buffer-local-value` path also crosses the vector and cons operations
  used for symbol redirects and buffer-local bindings.
- The other rows include symbol-cell update bookkeeping (`fset`, `put`),
  checked marker allocation and chaining, buffer registry lookup,
  hook dispatch, PRNG work, and match/buffer save and restore. The
  per-function table records these separately from the shared VM calls.
  `copy-marker` and `point-marker` both charge `nelisp-buffer--chain-marker`
  and hash-table growth. `buffer-name` goes through `buffer-live-p`
  before returning the name. Retaining the result also exposes the cost
  of `buffer-list` (32,368 Ir) and `save-excursion` (16,414 Ir).
  The unused-result timing probe hides both costs.

The priority rows need native-entry design. Removing a validation, optional
argument wrapper, or callout in isolation leaves thousands of instructions
on paths where GNU takes hundreds. This is the census stopping point. The
runtime source and native rows remain at the base, so the census introduces
no speedup in the application workloads.

## Shared costs and implementation order

1. **Window state.** Start with `window-point`. It decodes the optional
   argument, checks window liveness, rereads the selection, and uses
   `window-buffer`. For the selected window displaying another buffer it
   switches current buffer just to read point. A direct entry needs the
   selected window's actual displayed buffer, that buffer's point, and the
   saved point of an unselected live window. Leave lazy adoption of a window
   buffer, and public error handling for dead windows and ill-typed arguments,
   on their existing paths until their semantics have explicit coverage.
2. **Modification and buffer accessors.** `buffer-modified-p` computes
   modified state through a saved-tick association list and the separate
   `buffer-modified-tick` bridge. A representation change needs to keep the
   save tick consistent across clear, restore, indirect buffers, and
   property-only edits. `buffer-file-name` validates the buffer, then goes
   through `buffer-local-value`. Share the local-slot read and preserve the
   exact string object and its text properties. Keep `window-buffer`'s
   existing native row when changing its buffer-slot access.
3. **Variable state.** Follow `buffer-modified-p` with `buffer-local-value`,
   `local-variable-p`, and `default-value`, then the remaining buffer
   accessors. Their direct entries need the same model of a symbol's
   redirect, alias, buffer-local cell, dynamic binding, default, and void
   value. The optional buffer validation and wrong-arity path need coverage
   independently of the symbol lookup. Avoid selecting a buffer just to
   access its local cell.
4. **Other forms.** Rank by time ratio times call count in Dired and Org,
   using application runs to measure heat. Separate marker allocation and
   position reads from hook invocation, symbol cell writes and PRNG work.
   Keep match-data and current-buffer save/restore correct on non-local exit.
   The lowest-cost forms serve as controls for the bytecode dispatcher.

Every entry must share semantics across native and bytecode callers. Guard
public definitions before touching state to honor advice and redefinition.
Counters and fallbacks must cover the observed optional argument shapes and
record types, including the situations exercised by Dired and Org.

## Build identity

- `target/nelisp` — `e2a2e5402c2db0a23932dad8caec100cbdb00ed43006f086250b14b3b5c82552`
- `build/nemacs-runtime.dump` — `8d5bdc45c24949f1e3450871ab9d839856162e15ae8be2cdf8bfc6319842a26c`
