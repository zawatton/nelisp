# Byte-code call costs

## Measurements

The control is the untouched `origin/lane/cloud-base-r178s` at `2ef581a7a`.
The same byte-compiled loops run on GNU Emacs 31.1. Both runtimes verify the
last result, and the stateful rows also verify restoration after the measured
loop. Timings are the minimum of three warmed runs on CPU 3. Callgrind ran on CPU 4. Instructions are the
nonzero minus zero-trip count for the measured window on the baked image.
The self-Ir owners count each instruction in the function that executes it. GNU runs
the native-row case through its own `booleanp` provider and the FX case as a
lexical interpreted closure. The NeLisp fixture verifies its live native and
FX records before the run. The tree fixture pins its own lexical closure
in the tree evaluator. The leaf and leaf-alias rows use `recordp`; builtin
and alias use `symbol-name`.

| Byte-compiled loop body | NeLisp Ir | NeLisp µs | GNU 31.1 µs | Largest self-Ir owners |
| --- | ---: | ---: | ---: | --- |
| bc0 | 308.0 | 0.0236 | 0.0248 | `wf_vmproto_run` 308.0, `wf_bytecode_execute_frame` 0.0 |
| bc1 | 315.0 | 0.0249 | 0.0260 | `wf_vmproto_run` 315.0, `wf_bytecode_execute_frame` 0.0 |
| bc3 | 338.0 | 0.0271 | 0.0268 | `wf_vmproto_run` 338.0, `wf_bytecode_execute_frame` 0.0 |
| optional | 406.0 | 0.0315 | 0.0317 | `wf_vmproto_run` 406.0, `wf_bytecode_execute_frame` 0.0 |
| optional-supplied | 413.0 | 0.0330 | 0.0405 | `wf_vmproto_run` 413.0, `wf_bytecode_execute_frame` 0.0 |
| rest | 652.3 | 0.0562 | 0.0675 | `wf_vmproto_run` 452.0, `nl_cons_alloc` 82.0, `wf_bytecode_w_cons2` 66.0 |
| native | 909.0 | 0.0659 | 0.0466 | `wf_vmproto_run` 198.0, `wf_vl_call23` 137.0, `m5_fx_native_callout_row` 130.0 |
| fx | 1,119.8 | 0.0783 | 0.0771 | `m5_fx_run_body` 349.0, `wf_vmproto_run` 198.0, `m5_fx_call_words_entry` 145.0 |
| builtin | 548.0 | 0.0456 | 0.0213 | `wf_bytecode_call_leaf` 203.0, `wf_vmproto_run` 196.0, `nl_directcall_run` 65.0 |
| alias | 588.0 | 0.0444 | 0.0229 | `wf_vmproto_run` 213.0, `wf_bytecode_call_leaf` 140.0, `nl_directcall_invoke_id` 86.0 |
| leaf | 240.0 | 0.0251 | 0.0213 | `wf_vmproto_run` 192.0, `nl_directcall_leaf_value` 48.0 |
| leaf-alias | 257.0 | 0.0251 | 0.0232 | `wf_vmproto_run` 209.0, `nl_directcall_leaf_value` 48.0 |
| advised | 7,499.0 | 0.8327 | 0.0753 | `m5_fx_run_body` 1520.0, `wf_bytecode_execute_frame` 996.0, `nl_root_frame` 516.0 |
| tree | 8,124.4 | 1.2822 | 0.0723 | `m5_fx_covered_rec` 472.0, `nl_n4_apply_raw_w` 327.0, `m5_fx_funcall_cap` 294.0 |
| funcall | 328.0 | 0.0272 | 0.0284 | `wf_vmproto_run` 328.0, `wf_bytecode_execute_frame` 0.0 |
| apply | 2,552.0 | 0.1939 | 0.0409 | `wf_bytecode_execute_frame` 502.0, `wf_vmproto_run` 293.0, `wf_bytecode_apply_words` 218.0 |
| mapcar | 12,966,560.6 | 1,136.7226 | 429.1630 | `wf_cb_lean_call` 3550000.0, `wf_mapcar_step` 1830189.0, `wf_vmproto_run` 1000196.9 |
| dolist | 3,250,299.8 | 299.8352 | 409.8606 | `wf_vmproto_run` 3250292.8, `wf_bytecode_execute_frame` 7.0 |
| bind | 657.1 | 0.0437 | 0.0536 | `wf_vmproto_run` 364.0, `wf_bytecode_w_lean_bind` 134.0, `wf_vl_unbind` 128.0 |
| read-special | 322.0 | 0.0236 | 0.0351 | `wf_vmproto_run` 322.0, `wf_bytecode_execute_frame` 0.0 |
| condition | 558.1 | 0.0378 | 0.0519 | `wf_vmproto_run` 361.0, `wf_vl_hpush` 104.0, `wf_vl_hpop` 49.0 |
| unwind | 2,792.1 | 0.3532 | 0.0932 | `wf_bytecode_execute_frame` 657.0, `wf_vmproto_run` 520.0, `wf_bytecode_literal_value_s` 245.0 |
| excursion | 17,823.3 | 2.1657 | 0.1007 | `m5_fx_subr_argv` 1019.0, `nc_boxed_subr_call` 910.0, `nl_n4_push_words` 792.0 |
| match-data | 8,570.9 | 1.1151 | 0.2857 | `wf_bytecode_call_leaf` 704.0, `wf_vmproto_run` 647.0, `nl_smd_leaf` 494.0 |
| fib | 70,650,534.3 | 5,176.5045 | 8,055.8459 | `wf_vmproto_run` 70650505.0, `wf_bytecode_execute_frame` 29.3 |
| loop | 99.0 | 0.0147 | 0.0170 | `wf_vmproto_run` 99.0 |

The loop row measures the common dispatch and decrement. For an estimate of
dynamic binding setup and teardown, subtract read-special from bind. For
condition setup, compare condition against bc0, allowing for the extra stack
operations in the protected body. Unwind includes a checked cleanup callback,
save-excursion includes a point move, and save-match-data includes changing the
match data as well as saving and restoring it. Mapcar and dolist each visit
10,000 values. Fib(25) includes 242,785 invocations of the fixture, including
the initial call.

## What a call must preserve

The assembly VM keeps byte-code arguments on the caller stack for lazy
backtraces. The callee also needs writable, GC-visible argument and operand
slots. The call opcode authenticates the actual cell and closure, checks arity
and storage bounds, and installs the existing logical depth and backtrace
entries before handing control to the callee. A debug or uncommon-state
decline uses the lower-level entry. The depth test and pending-event/GC polls
depend on live state. Byte-code preparation is already cached on the object.
A symbol may retain its identity while its function cell changes.

| Case | Per execution | What can be prepared |
| --- | --- | --- |
| Byte code 0 args | Logical frame, root footer, depth and backtrace entry, pending-event poll | Exact argv count and stack offsets; no argument words to copy |
| Byte code 1 or 3 args | Same frame state and original live argument words | Fixed copies and root layout; copied slots need only one initial store |
| Optional omitted or supplied | Fixed-call state plus live template validation and default nils | Validated arity shape attached to the immutable code version; omission still fills nil |
| Rest arguments | Same state, plus a rooted fresh rest list and allocation/GC accounting | Decide where the named arguments end; the excess list is built afresh |
| Native row | Authenticate the live FX record and applicable arity/epoch, then maintain the existing depth, rooting and backtrace behavior of the row | Cache record and layout for an identity/version pair |
| FX closure | Same live guards, plus capture and FX operand state | Cache validated record and capture layout with the corresponding epochs |
| Builtin leaf by name | Live Subr, argument and policy validation, existing fast-route event and error behavior | Site may hold a guessed descriptor; the live cell still determines the provider |
| Alias of builtin | As above, with live alias resolution and the original caller name | Cache the chain only with invalidation for every link |
| Advised function | The current wrapper and wrapped function, debugger policy, independent callback activation | Reuse validated metadata for the wrapper; advice can replace the cell |
| Interpreted closure | Captured environment, evaluator binding and argument validation, depth, quit and backtrace | A closure/formal layout may be cached with the definition, while per-call bindings remain live |
| Funcall of byte code | The actual callable value, arity, ordinary wrapper/callee frame and error policy | Layout can follow the validated object; a variable is read every time |
| Apply of byte code | Same callable rules, plus proper/circular spread validation and rooted flattened arguments | Leading count is fixed by the site; length and contents of a mutable tail are live |
| Mapcar | Live callable resolution, per-element activation and polls, source/result roots | Reuse the prepared callable through existing mapcar semantics; no hoisting past reentry without validity checks |
| Dolist with a lambda | Per-element callback activation and loop polls | Closure creation and iteration setup can be outside the loop when source semantics permit |
| Dynamic bind/unbind | Current symbol value or buffer-local slot, binding record and old value restoration | Slot metadata can be guarded against locality changes; the old value is live |
| Condition-case | Handler/frame identity, target, binding depth and transient unwind state | Static resume target and handler description |
| Unwind-protect | Pending cleanup and state at the protected extent, including exceptional exits | Fixed cleanup code or layout; register a dynamic extent each time |
| Save-excursion | Live buffer and marker/point restoration, including edits and exceptional exits | Fixed cleanup dispatch |
| Save-match-data | Live registers, markers and restore action | Fixed cleanup dispatch; every extent captures its own state |

## Order of work

1. Remove stores to slots initialized by fixed-arity argument copies in the
   same VM entry. The root stack becomes visible only after the initialization
   and copies. Keep all original eligibility checks and fallbacks. The predicted
   gain is one instruction for each overwritten slot, up to four. The zero-arg
   and general-arity paths have zero predicted direct gain. The cost of a
   declining call is unchanged because it leaves before frame initialization.
2. Prototype call-site metadata only after measuring the local change. Use
   hints keyed by actual definition identity and version. Invalidate alias
   dependencies on any link change, and FX metadata on the existing
   mode/declaration dependencies. Sample function replacement and advice from
   a callback between two visits at the same site before testing a steady-state
   hit. Keep primitive identification, dynamic policy, depth and safepoint
   checks on each invocation. Infer any wider gain from the census's dispatch
   and validation owners rather than from inclusive interpreter totals.
3. Consider caller/callee argument sharing and specialized callback entry
   only after the coordinator approves a design. Backtrace arguments must stay
   visible through redefinition, GC, debugger exit and argument mutation.
   Borrowed slots need a representation that preserves those values and a
   writable/rooted callee view. Funcall and apply must retain any wrapper
   observable through the debugger and through a signalled condition. Mapcar
   must keep its existing resolution and per-element polling semantics.
4. Evaluate typed, in-place records for other setup opcodes separately. An
   entry must survive a throw or signal from the protected body and a signal
   during its own cleanup. Keep the current buffer-local restore and marker
   semantics. Nested edits and restoration after a buffer change are required
   differential cases.

## Estimates for the larger work

These are estimates in retired instructions per measured operation. Instruction
counts for mapcar and dolist below are per element. The estimates describe work
to validate after approval and assume the observed hot paths and input sizes.

| Workload | Estimated reduction | Basis |
| --- | ---: | --- |
| Fixed byte code 0/1/3 and funcall | 15–35 Ir | The threaded VM runs the whole call. Share metadata reads and argument addressing while preserving the frame, depth and backtrace. |
| Optional and rest | 20–40 Ir | The general entry adds 91 Ir to the one-argument fixed row. Reuse validated template layout. Rest consing and initialization stay on the live path. |
| Native and FX | 60–120 Ir | Route entry, arity classification and native/FX call wrappers are distinct owners. A validated callable entry could remove one dispatch and repeated metadata reads. |
| Builtin name and alias | 50–100 Ir for symbol-name, 0–10 for recordp | Symbol-name spends 203 Ir in the leaf dispatcher on a direct hit. Recordp is already dispatched inside the threaded VM, with a 48-Ir leaf body. |
| Advised and tree calls | 0–200 Ir | Preserve the advice callback and evaluator entry. Restrict early work to stable callable resolution and redundant copying. |
| Apply | 200–400 Ir | Separate spread handling, legacy identity recognition and nested frame setup account for substantial self Ir. Keep the list validity and wrapper semantics. |
| Mapcar | 80–160 Ir per element | The lean callback alone costs 355 Ir per element, with mapcar dispatch another 183. Keep callable resolution, callback rooting and result order. |
| Dolist with a lambda | 15–35 Ir per element | The inline byte-code callback shares the fixed-arity entry. |
| Bind and unbind | 30–65 Ir | The case costs about 335 Ir over reading the same special. Both lean binding and unbind own over 125 Ir. |
| Condition-case | 20–45 Ir | Handler push/pop and code-length lookup account for approximately 176 Ir. |
| Unwind-protect | 100–250 Ir | The byte-code executor and unwind helper do repeated dispatch on cleanup. The callback still runs. |
| Save-excursion | 500–1,500 Ir | Save/restore crosses boxed Subr and FX frames. Preserve marker adjustment and current-buffer restoration. |
| Save-match-data | 400–900 Ir | This workload includes closure creation and generic apply through the cleanup; the match-data primitive itself has a native word path. |
| Fib(25) | 3.6–8.5 million Ir | About 242,785 activations multiplied by the possible fixed-entry reduction. |

To reproduce wall timings, load `bench/callpath/call1.el` and call
`call1-time` on GNU and after `nemacs-runtime-dump-reinit` on NeLisp. For
Callgrind, pass `PCF_SETUP` and `PCF_INTERVALS` as absolute paths to
`bench/callpath/call1.el` and `bench/callpath/call1-profile.el`. Start with
`--instr-atstart=no` and load `tools/ai/word-heap-frames-ir-probe.el` after
dump reinitialization. Discard the warm-up PCF-END window. Each later pair of
PCF-END windows is the zero-trip and then nonzero run for the printed row.

## Round 2

The Round 2 corpus adds buffer scopes, nonlocal exits, all four requested
advice compositions, and the related iteration forms. The differential
fixture forces collection inside nested scopes, checks cleanup order and
error data, and records the anonymous byte-code cleanup frame that GNU
exposes during unwind.

The byte-code VM records the buffer scopes as typed events on its binding
stack. For excursion, the payload is a marker on the original buffer's weak
marker chain. Insertions move it, killing the buffer detaches it, and the
restore operation consumes it. The hot save and restore providers account
for 263 and 509 self instructions respectively. Their outgoing calls account
for much more of the 17,823-instruction total, including the boxed Subr
bridge, the activation machinery, and the marker chain hash operations.

For unwind-protect and save-match-data, the typed unwind event contains the
compiled thunk. The GNU backtrace test observes that thunk after normal
return and while a throw is pending. A direct cleanup action would need to
preserve that frame and its captured values. The wrapper also preserves
the original pending exit when cleanup succeeds and lets a new cleanup
exit take precedence.

The checkouts initially had 50 vendor byte-code files each. Staging
source-matched GNU 31.1 artifacts and compiling the remaining sources
yielded 1,336 sidecars under vendor/emacs-lisp in each tree. With those
sidecars the untouched base measured 37.12 million instructions for
dcl-elc, 311.18 million for oep, and 11.89 million per iteration for orgjp.
The corresponding Round 1 controls were 131.97 million, 945.75 million,
and 35.29 million.

The control-form extensions use the same checked byte-compiled loops.
The save-current-buffer case selects the current buffer again, and the
with-current-buffer case switches to another live buffer. Both verify
that the original buffer is current on exit. The restriction cases
widen the buffer inside the scope, with and without an initial narrowing.

### Baked runtime measurements

The figures use the zero-trip-subtracted Callgrind window and the minimum
of three warmed timings on GNU Emacs 31.1 and each NeLisp build.
The tests check the body result and restored state outside the timing
window. Each iteration row includes the full 10,000-element walk.

| Workload | Base Ir | Candidate Ir | Base µs | Candidate µs | GNU µs |
| --- | ---: | ---: | ---: | ---: | ---: |
| save-excursion, move point | 17,823.26 | 17,802.22 | 3.237 | 2.192 | 0.101 |
| save-excursion, same point | 16,708.18 | 16,687.30 | 3.107 | 2.053 | 0.097 |
| save-excursion, edits on both sides | 199,709.13 | 199,682.10 | 55.848 | 46.638 | 1.431 |
| save-excursion, switch buffer | 18,284.18 | 18,263.30 | 2.359 | 2.500 | 0.145 |
| save-excursion, kill saved buffer | 1,060,467.79 | 1,060,354.57 | 397.650 | 297.422 | 3.468 |
| save-excursion, throw | 20,007.47 | 19,986.54 | 3.350 | 2.781 | 0.153 |
| save-excursion, signal | 22,751.65 | 22,730.71 | 5.601 | 3.232 | 0.201 |
| unwind-protect | 2,792.05 | 2,618.05 | 0.325 | 0.280 | 0.090 |
| save-match-data | 8,571.00 | 8,396.88 | 1.723 | 1.274 | 0.283 |
| save-current-buffer, same buffer | 1,910.05 | 1,884.05 | 0.156 | 0.142 | 0.037 |
| with-current-buffer, switch | 9,224.18 | 9,225.18 | 1.187 | 1.311 | 0.089 |
| save-restriction, initially widened | 1,437.05 | 1,408.05 | 0.120 | 0.106 | 0.083 |
| save-restriction, initially narrowed | 24,479.35 | 24,476.39 | 3.717 | 4.354 | 0.182 |
| apply | 2,552.02 | 2,543.02 | 0.210 | 0.227 | 0.044 |
| Advice :filter-return | 7,499.02 | 7,483.99 | 1.358 | 0.982 | 0.086 |
| Advice :before | 8,901.13 | 8,886.06 | 1.282 | 1.085 | 0.088 |
| Advice :after | 8,905.06 | 8,890.06 | 1.598 | 1.366 | 0.089 |
| Advice :around | 7,255.02 | 7,254.00 | 1.487 | 1.042 | 0.076 |
| mapcar, 10,000 elements | 12,966,560.56 | 11,207,730.12 | 2,273.483 | 1,479.845 | 363.111 |
| mapc, 10,000 elements | 7,523,399.00 | 7,523,399.00 | 569.162 | 569.000 | 227.623 |
| dolist with a lambda, 10,000 elements | 3,250,299.84 | 3,240,299.84 | 288.839 | 300.398 | 283.051 |
| seq-do, 10,000 elements | 7,523,646.04 | 7,523,644.04 | 865.517 | 563.126 | 200.624 |
| cl-loop callback, 10,000 elements | 6,565,786.80 | 6,547,418.08 | 827.484 | 1,202.555 | 579.224 |
| Interpreted closure | 8,124.44 | 8,124.44 | 1.214 | 1.499 | 0.122 |

### Remaining costs

| Workload | Largest candidate self-Ir owners |
| --- | --- |
| save-excursion, move point | `runtime:m5_fx_subr_argv` 1019.0, `runtime:nc_boxed_subr_call` 910.0, `runtime:nl_n4_push_words` 792.0 |
| unwind-protect | `VM:wf_bytecode_execute_frame` 657.0, `runtime:wf_vmproto_run` 520.0, `VM:wf_bytecode_literal_value_s` 245.0 |
| save-match-data | `VM:wf_bytecode_call_leaf` 704.0, `runtime:wf_vmproto_run` 647.0, `runtime:nl_smd_leaf` 494.0 |
| with-current-buffer, switch | `runtime:m5_fx_run_body` 2157.0, `runtime:m5_fx_call_subr_resolved` 614.0, `runtime:wf_vl_gen` 514.0 |
| save-restriction, initially narrowed | `runtime:nc_enter` 1679.0, `FX:nelisp--restore-restriction` 1089.0, `FX:nelisp-marker-delete` 772.0 |
| apply | `VM:wf_bytecode_execute_frame` 502.0, `runtime:wf_vmproto_run` 293.0, `VM:wf_bytecode_apply_words` 218.0 |
| Advice :filter-return | `runtime:m5_fx_run_body` 1520.0, `VM:wf_bytecode_execute_frame` 996.0, `runtime:nl_root_frame` 516.0 |
| mapcar, 10,000 elements | `runtime:wf_cb_lean_call` 3550000.0, `runtime:wf_mapcar_step` 1830189.0, `runtime:bf_eq2` 1099890.0 |
| mapc, 10,000 elements | `runtime:wf_cb_lean_call` 3550000.0, `runtime:wf_mapc_values_w` 1060255.0, `runtime:wf_vmproto_run` 1000198.0 |
| dolist with a lambda, 10,000 elements | `runtime:wf_vmproto_run` 3240292.8, `VM:wf_bytecode_execute_frame` 7.0 |
| seq-do, 10,000 elements | `runtime:wf_cb_lean_call` 3550000.0, `runtime:wf_mapc_values_w` 1060255.0, `runtime:wf_vmproto_run` 1000436.0 |
| cl-loop callback, 10,000 elements | `runtime:wf_vmproto_run` 3490365.1, `runtime:bf_eq2` 1099890.0, `VM:wf_bytecode_nreverse_list` 930060.0 |

The mapcar list walker keeps its existing callback path and rooted
accumulator. After the last callback, the existing destructive list
reversal walks the private result conses and uses the standard cdr
write barrier. The reversal completes before the next allocation or
collection point.

The shared apply-length trial increased the matched two-argument stock
ap row from 1,795 to 1,819 Ir. The scoped variant measured 1,786 Ir on
that row. The checked FX multiple, dotted, and atom spreads added 7, 7,
and 4 Ir respectively, with the same results and condition data.

### Interpreted closure

The untouched-base fixture disabled FX registration for its lexical closure
for the duration of the run. It measured 8,124.44 Ir for one call from a
byte-compiled caller. These are self-instruction counts, so the groups have
no inclusive double counting.

| Portion of the call | Functions and self Ir | Subtotal Ir |
| --- | --- | ---: |
| FX classification and preparation | `m5_fx_covered_rec` 472, `m5_fx_funcall_cap` 294, `m5_fx_cap_rec` 146, `m5_fx_prepared_apply_rec` 132, `m5_fx_env_ok` 129, `m5_fx_peek_body_in` 105, `nl_fx_table_word` 94, `nl_apply_lambda_fx_w` 94, `m5_fx_eval_forms` 90, `nl_fx_table_value` 80 | 1,636.00 |
| Operator and closure dispatch | `nl_n4_apply_raw_w` 327, `nl_apply_closure_or_lambda_w` 199, `nl_n4_named_apply_w` 159 | 685.00 |
| Tagged access and record slots | `nl_word_data` 293, `nl_cons_car_ptr` 184, `nl_val_tag` 149, `nl_cons_cdr_word` 108, `nl_record_slot_ptr` 93, `nl_record_set_slot` 84 | 911.00 |
| Environment and bindings | `nelisp_frame_slot_raw_word` 188, `nl_frame_stack_push` 159, `nl_frame_stack_state` 152, `nl_bind_frame_param` 150, `nl_bf_formal_tag` 134, `nl_env_lookup_val_w` 112, `nelisp_frame_scope_mark` 96, `nl_sb_restore_top` 89, `nelisp_frame_pop_inner` 86, `nl_env_pop_frame` 79 | 1,245.00 |
| Tree evaluation and invocation | `nl_apply_lambda_inner_w` 157, `nl_eval_inner_w` 150, `nl_eic_prim_frame_w` 139, `nl_eval_inner_cons_w` 132, `nl_eic_subr_call_w` 117, `nl_ali_bind_done` 104 | 799.00 |
| Word copying and allocation | `nl_val_clone_into` 126, `nl_cons_alloc` 123 | 249.00 |
| Byte-code caller | `wf_vmproto_run` 198.02, `wf_vl_call23` 156 | 354.02 |
| Other functions | 67 functions, each below 80 Ir | 2,245.42 |
| Total | | 8,124.44 |

A small follow-up would reuse the authenticated plain closure shape between
the combiner and formal decoder within one invocation. The decoder would
retain the same frame and validation order and reacquire words from the
existing roots after any safepoint. The likely budget is tens of instructions
from the tagged-access and dispatch rows. Reusing misses in the FX lookup
requires a separate reentry audit because a miss can trigger preparation.

### Round 2 boundaries

- `save-excursion` still spends most of its instructions below the provider
  dispatch. The marker and buffer must remain available through edits,
  buffer switches, buffer destruction, and nonlocal exit. Any replacement
  for the marker machinery needs separate evidence for those cases and for
  the weak marker chain under collection.
- The typed `unwind-protect` event keeps the compiled cleanup thunk because
  its frame is observable from the cleanup. `save-match-data` shares the
  faster entry and retains the state captured by the thunk. Buffer restore
  events already carry typed payloads and consume them in binding-stack
  order. The remaining active restore costs include buffer switches and
  restriction marker maintenance.
- The `apply` changes are in spread handling before callee entry. Advice
  composition retains each wrapper activation, including the before, after,
  and around callbacks. The warmed `:around` probe did not improve.
- `mapcar` saves one result cons allocation per element. `mapc` and `seq-do`
  produce no result list and still spend about 355 self Ir per element in
  the lean callback helper alone. The `dolist` and `cl-loop` probes execute
  the loop in the byte-code VM. Their callback entry is outside the local
  accumulator change. The Round 2 patch keeps each callback activation and
  its rooting discipline.
