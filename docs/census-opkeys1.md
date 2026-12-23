# opkeys1 census

Measured 2026-12-24 on the Cloud host at `82acc15d1`
(`origin/lane/speed-base-r178`), using a rebuilt Linux x86-64 standalone
and baked batch dump. Wall time uses the supplied byte-compiled `goto-char`
control, best of five runs of 2,000 iterations, on CPU 4 with GNU Emacs 31.1
as the reference. `Ir` is executed instructions from Callgrind 3.24.0.

Each gate count is `(Ir(N) − Ir(0)) / N` on the same workload. `Net Ir`
also subtracts the slope of `opkeys1-empty`, which runs the same loop
with a `nil` result (268 Ir/call). The owners are
the three largest positive self-Ir deltas per form after both subtractions.
Self Ir excludes callees, so owners are additive. Tree Lisp can share an
evaluator owner. The paths named below identify the providers behind it.

| Probe | Gate row suffix | NeLisp ns | GNU ns | Ratio | Net Ir | Largest self-Ir owners (Ir/call) |
|---|---|---:|---:|---:|---:|---|
| `(encode-coding-string "abc" 'utf-8)` | encode | 11562 | 58 | 199.3× | 79,934 | `m5_fx_run_body` 22,331, `m5_fx_call_subr_resolved` 5,996, `m5_fx_run_cap_cells_w` 4,278 |
| `(decode-coding-string "abc" 'utf-8)` | decode | 15763 | 46 | 342.7× | 59,532 | `m5_fx_run_body` 16,122, `m5_fx_call_subr_resolved` 3,629, `m5_fx_run_cap_cells_w` 2,724 |
| `(key-description "a")` | describe | 17251 | 138 | 125.0× | 64,198 | `m5_fx_run_body` 11,747, `m5_fx_call_subr_resolved` 3,794, `bf_length_list_w` 2,552 |
| `(lookup-key global-map "a")` | lookup | 6153 | 41 | 150.1× | 30,386 | `emacs-keymap-builtins--access-keymap` 2,002, `nc_enter` 1,590, `emacs-keymap-builtins--key-events` 1,540 |
| `(get-char-code-property 97 'general-category)` | category | 5627 | 90 | 62.5× | 25,019 | `wf_bytecode_w_assq_fast` 1,258, `nl_n4_apply_raw_w` 1,244, `nc_enter` 1,141 |
| `(format-message "%s" "a")` | message | 5246 | 56 | 93.7× | 5,017 | `format-message` 436, `nc_enter` 344, `nelisp--message-quote-template` 330 |
| `(read "(a b)")` | read | 2724 | 75 | 36.3× | 14,646 | `nl_word_data` 868, `read-from-string` 841, `nl_string_read64` 756 |
| `(key-binding "a")` | binding | 34258 | 1429 | 24.0× | 234,003 | `m5_fx_run_body` 83,346, `m5_fx_call_subr_resolved` 25,463, `nl_directcall_invoke_id` 13,347 |
| `(secure-hash 'md5 "a")` | digest | 3383 | 169 | 20.0× | 15,366 | `nl_md5_compress` 7,099, `m5_md5_bytes` 2,123, `secure-hash` 860 |
| `(prin1-to-string '(a b))` | print | 9888 | 440 | 22.5× | 33,559 | `nelisp_frame_stack_find_kind_descend_m` 2,871, `nelisp_frame_stack_find_in_frame_m` 2,629, `nelisp_mirror_lookup_entry_owned` 2,574 |
| `(expand-file-name "a" "/b")` | expand | 12050 | 717 | 16.8× | 64,567 | `wf_eqd` 6,691, `wf_eqd_cons` 6,381, `nelisp--find-file-name-handler` 4,637 |
| `(file-name-directory "/a/b/c")` | directory | 7902 | 260 | 30.4× | 23,922 | `wf_eqd_cons` 2,566, `wf_eqd` 2,271, `nl_n4_apply_raw_w` 1,068 |
| `(file-name-nondirectory "/a/b/c")` | nondirectory | 7828 | 256 | 30.6× | 23,769 | `wf_eqd_cons` 2,566, `wf_eqd` 2,271, `nl_n4_apply_raw_w` 1,068 |
| `(directory-file-name "/a/")` | directory-file | 5043 | 289 | 17.4× | 19,274 | `wf_eqd_cons` 2,566, `wf_eqd` 2,271, `nelisp--local-path-misses-remote-handlers-p` 917 |
| `(base64-encode-string "abc")` | base64 | -1 | 0 | — | 0 | — |
| `(kbd "C-a")` | kbd | -1 | -1 | — | 4 | — |
| `(encode-coding-string "λあ" 'utf-8)` | encode-utf8 | 12473 | 116 | 107.5× | 80,386 | `m5_fx_run_body` 22,331, `m5_fx_call_subr_resolved` 5,996, `m5_fx_run_cap_cells_w` 4,278 |
| `(decode-coding-string "\316\273\343\201\202" 'utf-8)` | decode-utf8 | 11026 | 391 | 28.2× | 59,818 | `m5_fx_run_body` 16,122, `m5_fx_call_subr_resolved` 3,629, `m5_fx_run_cap_cells_w` 2,724 |

## Real-use rows

| Row | Iterations | Ir/iteration | Work |
|---|---:|---:|---|
| `drd` | 1 | 381,815,482 | Dired refresh of a 200-file listing |
| `opkeys1-keyloop` | 10 | 48,221,640 | 200 active bindings and 200 explicit map lookups, two active minor-mode maps in `emacs-lisp-mode` |

## Providers and shared costs

- The coding API calls the `emacs-cc-coding-4--*-coding-string` wrappers. On
  UTF-8 the registry reports a different codec family, so the wrappers look up
  the registry and then forward via `apply` to the coding-3 wrappers. Those
  look up `emacs-cc-coding-3--spec-cache`, then forward to a captured provider.
  The native string conversion still sits below the forwarding and below the
  EOL and `last-coding-system-used` handling. The ordinary call pays for two
  dispatch boundaries and two lookups before any string work.
- `lookup-key` already has a native row. `--single-event` only recognizes a
  one-element vector, so the one-character string goes through the sequence
  path. `--access-keymap` handles parent traversal, defaults, prefix
  composition and menu filters. `key-binding` also builds the active map
  chain, reading dynamic state and constructing lists before trying the first
  map. A shortcut for just one global-map input would miss the keyloop.
- Public `prin1-to-string` wraps a native printer and scans for managed
  string properties. `key-description` creates an event list and a list of
  pieces before joining even one printable string event. GNU's Lisp
  `get-char-code-property` performs registry and char-table lookup, including
  its optional callback. Native file and reader leaves still pay bytecode
  dispatch and boxed argument handling. A provider's native tier establishes
  where it runs, while the owner counts show how much of its call is native.
- `format-message` is measured for the census and belongs to the format lane.
  The `base64` and `kbd` calls have no timing ratio because GNU's compiler
  folds them to constants (`"YWJj"` and `"\C-a"`). The supplied wall-time
  probe subtracts a separate empty loop, so near-zero results can be negative.

## Stop condition

A separate byte-compiled loop passed the strings as runtime arguments and
bypassed the public coding wrappers entirely. On ASCII, `string-as-unibyte`
took **250 ns** and `string-as-multibyte` took **1,032 ns**, against **58 ns**
and **46 ns** for GNU's complete encode and decode calls. The corresponding
UTF-8 leaf costs were **349 ns** and **1,199 ns**. The leaves alone exceed
the targets. Removing Lisp wrappers, list forwarding or hash probes while
keeping these call boundaries cannot reach GNU speed. The lane stops at
measurement pending a shared native entry design.

## Planned order

1. Design a single guarded coding entry shared by bytecode and native
   callers with the existing provider as fallback. Account for coding
   registration and EOL rules, byte encoding and identity under `nocopy`,
   string properties, destination insertion, and `last-coding-system-used`
   through dynamic and buffer-local bindings. GNU 31.1 can return the
   original ASCII input with `nocopy` in either direction, even when its
   multibyte flag differs from the normal result. Check the public provider
   before touching any state so advice and redefinition work.
2. Design the shared lookup primitive around live map representations and
   preserve active-map priority, defaults, prefixes, remapping, and POSITION
   with its buffer, window and property state. Measure `opkeys1-lookup`,
   `opkeys1-binding`, `opkeys1-keyloop` and `drd` on the same runtime. Keep
   the current `emacs-keymap-builtins--lookup-key` row.
3. Start the remaining groups with pathnames and the reader. On `drd`, the
   filename part and slice leaves each run 225 times, the clean expansion
   leaves run 95 times combined, and the reader's native parse-one entry
   runs 512 times. These counts also include internal callers. Trace public
   call frequency in representative editing workloads to rank key description,
   character properties and printing by ratio times frequency. Keep the
   compile-time folded forms as controls.

A native entry needs a differential GNU 31.1 golden and a failing mutation
for each guard. Check that declines occur before side effects and stay within
300 extra Ir. No direct-call IDs are assigned by this census.

### Reproduce instruction attribution

Run `tools/ai/selfgate/measure-ir.sh 1 ROW` with
`SELFGATE_IR_BACKEND=callgrind`, `SELFGATE_IR_KEEP_WORK=1`, and
`MEASURE_IR_ALLOW_MISSING=1` on this host. Use the retained
`whole-ROW-N.cg` and `whole-ROW-0.cg` files with
`tools/ai/callgrind-row-delta.py`, using `opkeys1-empty` as its
base and the selected form as its candidate. Use `--order absolute`
to surface the largest differences. For `drd` and keyloop, use
only the within-row N−0 subtraction.
