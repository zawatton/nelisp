# opedit1 census

Base `82acc15d173bacb182c4224993a3d6b549076c66`
(`origin/lane/speed-base-r178`). Measured on Linux x86-64, 2026-12-24 JST,
with a local standalone build and freshly baked runtime dump from that
revision, GNU Emacs 31.1, and Callgrind 3.24.0. All processes used the
8,388,608 KiB virtual-memory limit.

The probe runs byte-compiled loops with N=2000. Each Ir row subtracts its
own N=0 process. The table also subtracts the goto-only row to isolate the
form. The checked-in gate values include the loop. The wall-time probe
uses the minimum of five runs and the same goto-only subtraction.
The timing figures are nanoseconds per call. The workload rows give Ir and
time per 500-line indentation or Dired open/refresh, respectively.

`indent500` restores the same 100 five-line definitions for each pass, runs
`indent-region` in Emacs Lisp mode, and checks the full result.
`drd` uses the existing deterministic 200-file Dired fixture.
GNU's byte compiler emits the same loop as the control for the discarded
results of `last` and `current-indentation`. Their timing deltas are
noise around zero. They give no per-call GNU latency target.

| Form | NeLisp Ir | GNU Ir | NeLisp ns | GNU ns | Ratio | Largest NeLisp self Ir owners (Ir per call) |
|---|---:|---:|---:|---:|---:|---|
| `control` | 249 | 235 | 49.6 | 16.5 | — | nl_buf_leaf_more 105.0, wf_vmproto_run 103.0, nl_buf_leaf_run 97.0 |
| `indent-to` | 105,743 | 138 | 18147.9 | 7.2 | 2520.5× | wf_bytecode_execute_frame 7796.5, m5_fx_run_body 7591.6, wf_vmproto_run 6774.9 |
| `next-char-property-change` | 29,330 | 370 | 6026.9 | 49.2 | 122.5× | nl_word_data 1039.8, nl_sexp_clone_into 964.8, nl_alloc_bytes 953.6 |
| `looking-back` | 2,041,750 | 31,620 | 347694.4 | 2447.1 | 142.1× | FX:nlre--match-list 545569.0, wf_bytecode_w_eqw 171639.1, nc_enter 112401.0 |
| `make-overlay` | 100,968 | 1,138 | 27423.9 | 127.9 | 214.4× | m5_fx_run_body 28688.5, FX:nelisp-itree--insert-node 9801.4, m5_fx_call_subr_resolved 8047.0 |
| `insert-char` | 22,104 | 3,518 | 70383.4 | 675.0 | 104.3× | FX:emacs-buffer-builtins--public-insert-char 1222.0, wf_bytecode_w_local_cell 926.0, nl_string_read64 692.4 |
| `match-string` | 16,039 | 1,060 | 2741.9 | 104.2 | 26.3× | AOT:fixnump [nc_d_4416] 932.0, nl_gv_fast_s 777.0, wf_vmproto_run 774.0 |
| `count-lines` | 33,266 | 2,015 | 11386.4 | 198.8 | 57.3× | m5_fx_run_body 1617.0, wf_bytecode_execute_frame 1345.0, nl_gb_count 1307.0 |
| `make-list` | 7,014 | 284 | 725.4 | 18.2 | 39.9× | m5_fx_run_body 4078.0, m5_fx_call_subr_resolved 1037.0, nl_directcall_invoke_id 222.0 |
| `mapconcat` | 14,136 | 750 | 4266.4 | 55.3 | 77.2× | FX:nreverse 1805.0, FX:mapconcat 1467.0, wf_bytecode_execute_frame 818.0 |
| `vconcat` | 6,010 | 371 | 878.5 | 24.8 | 35.4× | FX:vconcat 1483.0, FX:closurep 750.0, FX:nelisp--check-seq-list 723.0 |
| `delq` | 4,651 | 340 | 631.9 | 23.1 | 27.4× | FX:nreverse 653.0, wf_vmproto_run 544.0, wf_bytecode_execute_frame 489.0 |
| `last` | 1,804 | 0 | 166.4 | -0.5 | — | FX:safe-length 550.0, AOT:safe-length [nc_d_5084] 233.0, FX:last 194.0 |
| `line-number-at-pos` | 8,559 | 500 | 1129.9 | 42.2 | 26.8× | m5_fx_run_body 1617.0, nl_gb_count 1307.0, nc_enter 591.0 |
| `back-to-indentation` | 52,447 | 4,356 | 33233.9 | 1584.6 | 21.0× | m5_fx_run_body 7516.5, FX:emacs-syntax-table--skip-syntaxes 3187.0, m5_fx_call_subr_resolved 2113.0 |
| `append` | 3,216 | 296 | 437.9 | 17.6 | 24.9× | nl_n4_apply_raw_w 378.0, nl_word_data 352.0, wf_bytecode_call 264.0 |
| `make-hash-table` | 4,017 | 345 | 587.3 | 48.3 | 12.2× | nl_ht_make_args_w 572.0, nl_n4_apply_raw_w 378.0, nl_word_data 352.0 |
| `cl-some` | 11,062 | 7,615 | 1328.0 | 71.2 | 18.7× | m5_fx_run_body 3884.0, m5_fx_call_subr_resolved 1259.0, wf_bytecode_execute_frame 1004.0 |
| `end-of-line` | 17,992 | 1,601 | 19859.9 | 659.6 | 30.1× | m5_fx_run_body 2344.2, m5_fx_run_cap_cells_w 2059.0, m5_fx_cap_env_match 1157.0 |
| `make-vector` | 2,942 | 289 | 377.9 | 19.7 | 19.2× | nl_n4_apply_raw_w 378.0, nl_word_data 352.0, wf_bytecode_call 269.0 |
| `remove` | 5,452 | 944 | 855.3 | 60.6 | 14.1× | FX:delete 681.0, wf_bytecode_execute_frame 489.0, wf_vmproto_run 483.0 |
| `seq-filter` | 25,688 | 3,606 | 5783.0 | 318.3 | 18.2× | nl_n4_apply_raw_w 1512.0, FX:nreverse 1471.0, wf_bytecode_execute_frame 1467.1 |
| `hash-table-count` | 2,612 | 198 | 313.4 | 13.6 | 23.0× | nl_n4_apply_raw_w 378.0, nl_word_data 352.0, wf_bytecode_call 259.0 |
| `delete` | 3,859 | 464 | 558.5 | 32.4 | 17.2× | FX:delete 680.0, wf_vmproto_run 544.0, wf_bytecode_execute_frame 489.0 |
| `pos-bol` | 3,163 | 432 | 505.4 | 52.7 | 9.6× | nl_n4_apply_raw_w 378.0, nl_word_data 352.0, wf_bytecode_call 249.0 |
| `delete-char` | 10,109 | 2,459 | 102786.4 | 540.3 | 190.2× | FX:emacs-buffer-builtins--delete-char-wrapper 1019.0, nl_gv_fast_s 688.0, wf_bytecode_w_local_cell 677.0 |
| `pos-eol` | 3,179 | 442 | 49297.8 | 52.7 | 935.4× | nl_n4_apply_raw_w 378.0, nl_word_data 352.0, wf_bytecode_call 249.0 |
| `cl-find` | 34,603 | 7,062 | 44231.9 | 313.3 | 141.2× | m5_fx_run_body 14760.5, m5_fx_call_subr_resolved 4448.4, nl_directcall_invoke_id 3332.5 |
| `cl-position` | 28,602 | 6,353 | 3099.0 | 301.2 | 10.3× | m5_fx_run_body 12557.0, m5_fx_call_subr_resolved 3981.0, nl_directcall_invoke_id 3104.0 |
| `catch` | 2,233 | 477 | 214.3 | 35.5 | 6.0× | FX:throw 253.0, wf_bytecode_execute_frame 248.0, wf_vmproto_run 208.0 |
| `beginning-of-line` | 9,066 | 1,707 | 1581.9 | 654.9 | 2.4× | nc_enter 692.4, FX:nelisp-goto-char 605.0, wf_bytecode_w_local_cell 604.6 |
| `condition-case` | 3,682 | 804 | 606.9 | 60.6 | 10.0× | nl_alloc_bytes 391.9, nl_alloc_symbol 354.0, nl_chunk_try_alloc 349.9 |
| `overlays-at` | 1,656 | 203 | 178.9 | 162.5 | 1.1× | FX:nelisp-ov--at 332.0, FX:overlays-at 284.0, AOT:nelisp-ov--at [nc_d_4827] 232.9 |
| `dolist` | 158 | 262 | 26.8 | 24.8 | 1.1× | wf_vmproto_run 154.0, wf_prod_w__af0 0.3, nl_alloc_bytes 0.3 |
| `current-indentation` | 2 | 0 | 1.3 | -0.5 | — | wf_prod_w__af0 0.3, nl_alloc_bytes 0.3, nl_chunk_try_alloc 0.2 |
| `indent500` | 939,329,379 | 43,990,647 | 964191278 | 9470860 | 101.8× | m5_fx_run_body 107955159.0, m5_rx_g_plain_scan 33329635.0, wf_vmproto_run 21731162.0 |
| `drd` | 382,890,597 | 58,393,140 | 87011099 | 13917128 | 6.3× | m5_fx_run_body 23682541.0, nl_directcall_invoke_id 11355202.0, nc_call 10151148.0 |

## Sources of cost

- `indent-to` enters Lisp column calculation even when point is already past
  the requested column. `files--column-at` walks the line prefix with
  `char-after`, tab handling and `char-width`. The latter accounts for about
  76,499 inclusive Ir per call here. GNU's `Bindent_to` reaches `Findent_to`,
  which can reuse the last column for the same point and modification count.
- `insert-char` has native storage beneath Lisp code for change hooks, undo
  recording and property inheritance. Its public wrapper remains in the
  profile. `back-to-indentation` composes line motion, a syntax scan and
  prefix handling. The profile charges both the scan and the FX interpreter.
- `looking-back` uses the vendor Lisp wrapper. It builds an anchored pattern
  and searches backward to the limit. The largest owner is
  `nlre--match-list`. A wrapper trim alone leaves that search in place.
- `make-overlay` has a subr entry. The FX interpreter and
  `nelisp-itree--insert-node` dominate creation and attachment in this
  repeated-overlap workload.
- Sequence calls spend instructions in optional or rest dispatch, generic
  sequence checks, allocation and traversal. `vconcat` checks sequence
  representation before building the vector. `mapconcat` builds an
  intermediate list and reverses it before concatenating. `append` must
  retain its final tail. List-specific routes need to preserve sharing and
  destructive behavior.
- Small calls expose VM dispatch and calls into FX. The profiles also show
  property allocation and regexp match-data handling, which belong to the
  respective lanes. The N=0 subtraction amortizes one-time setup. A cold
  side table or compilation event is insufficient to explain the hot costs.

The timer runs the forms in the supplied order in one buffer. Ir tests give
each form its own buffer. The timer therefore includes interactions between
previous overlays and later edits, while the Ir rows isolate the forms.
Tiny net Ir deltas can include process-to-process setup variation.

## Planned order

1. Design a shared bytecode and AOT `indent-to` entry that handles the
   column state and the editing case. Keep public function-cell dispatch
   and GNU opcode behavior as separate cases in the design.
2. Route `insert-char` through one editing entry. Use the existing storage
   path and account for markers, sticky properties and hook delivery.
3. Evaluate a combined line and syntax traversal for
   `back-to-indentation`, then a bounded anchored match for `looking-back`
   with the syntax and regexp owners.
4. Measure the complete overlay allocation and attachment path, then the
   list and vector builders and sequence operations.
5. Prioritize subsequent work by observed calls times the local ratio.
   In the two workload traces, line-motion calls have the highest in-scope
   weight after the requested first groups. `beginning-of-line` had 1,503
   recorded calls in `indent500` and 535 in Dired. Dired recorded 206 calls to
   `end-of-line`. `indent500` recorded 400 calls to `pos-bol` and 400 to
   `insert-char`. The profiler excludes inlined calls and reports some
   activations without a function name. The two workloads give no frequency
   estimate for an API they do not exercise.

The cached GNU no-op `indent-to` still costs only about 138 Ir over its loop.
The NeLisp VM and FX dispatch alone exceed that budget before column and edit
work. Likewise `indent500` and Dired spend time in many helpers.
`emacs-syntax-table-parse-partial-sexp` is the largest recorded self-time
function in `indent500`. Dired also spends time in loading, line scanning
and buffer access. A no-op indentation shortcut cannot close those gaps.
This lane stops at the census pending a native-entry design.

## Verification on r178

The differential fixture records exact condition data, including function
objects in wrong-arity errors. The untouched r178 image already differs from
GNU on several of those objects and on the predicates in `indent-to` and
`beginning-of-line` type errors. An unset marker as a `looking-back` limit
returns nil on r178 and signals on GNU. The sequence tests also expose an
existing `delq` identity difference and dropped string properties in
`remove`. The editing, marker, window and hook cases otherwise match.
GNU `indent-to` and `end-of-line` opcodes retain their original behavior
after advice and redefinition. By-name calls see the replacement.

To reproduce the instruction counts with a built, untouched base, run
`measure-ir.sh 1` with the `opedit1-*` rows and `drd`, setting
`MEASURE_IR_TREE` to the base tree, `SELFGATE_IR_BACKEND=callgrind` and
`SELFGATE_IR_KEEP_WORK=1`. Subtract the two profiles by function and divide
by N. The Callgrind `totals:` field includes instructions after its
`summary:` marker. Use the goto-only slope for the last subtraction.
