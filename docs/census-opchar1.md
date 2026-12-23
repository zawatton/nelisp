# opchar1 census

Measured 2026-12-24 on r178, `82acc15d173bacb182c4224993a3d6b549076c66`, with
the Linux dynamic reader and its freshly baked batch dump. Callgrind 3.24.0
counted each byte-compiled result-retaining row at N and at zero. Both runs
compile the loop, warm the same operation once, and use the same buffer
contents, point, and initial match data. The difference includes the bytecode
loop and one final result check. Self counts are per call and exclude the
callees of that function.

The wall-time probe uses the original unused-result forms, subtracts the
empty `goto-char` loop, and takes the best of five runs at 2,000 iterations.
GNU 31.1 disassembly reduces both `string-replace` and `string-join` to
constants with literal arguments and omits them when the result is ignored.
Their near-zero GNU times measure folding. They still have result-retaining
instruction rows to track the NeLisp caller.
Wall timings varied across runs on the shared host. The instruction profiles
are the basis for the diagnosis and the gate baselines.

## Per-form results

| Form | r178 ns | GNU ns | Ir/call | Largest self Ir by function |
|---|---:|---:|---:|---|
| `(string-replace "a" "b" "cab")` | 7468 | 0 | 13,660 | `string-replace` 1097, `nreverse` 987, `nc_call` 664 |
| `(char-equal 97 65)` | 12984 | 22 | 34,163 | `m5_fx_run_body` 7652, `m5_fx_call_subr_resolved` 1603, `m5_fx_callout_prepared` 1367 |
| `(upcase-initials "hello")` | 28993 | 200 | 96,847 | `m5_fx_run_body` 26404, `m5_fx_call_subr_resolved` 6191, `emacs-syntax-table-char-syntax` 3680 |
| `(capitalize "hello world")` | 62496 | 288 | 147,847 | `m5_fx_run_body` 42997, `m5_fx_call_subr_resolved` 8882, `emacs-syntax-table-char-syntax` 8096 |
| `(char-width 97)` | 3727 | 18 | 11,526 | `wf_bytecode_execute_frame` 1004, `m5_fx_run_body` 674, `nelisp--active-display-table` 514 |
| `(string 97 98)` | 5128 | 43 | 14,373 | `nl_alloc_bytes` 951, `nl_chunk_try_alloc` 849, `nl_n4_apply_raw_w` 756 |
| `(downcase 65)` | 982 | 41 | 6,321 | `nelisp--casify-simple` 391, `nc_enter` 344, `nl_n4_apply_raw_w` 315 |
| `(string-width "日本語")` | 4393 | 87 | 16,569 | `wf_bytecode_execute_frame` 1004, `m5_fx_run_body` 674, `string-width` 598 |
| `(upcase 97)` | 1572 | 20 | 6,395 | `nelisp--casify-simple` 391, `nc_enter` 344, `nl_n4_apply_raw_w` 315 |
| `(string-width "hello")` | 4037 | 44 | 13,390 | `wf_bytecode_execute_frame` 1004, `m5_fx_run_body` 674, `string-width` 598 |
| `(downcase "HELLO")` | 4703 | 59 | 10,867 | `nl_ct2_sub_p` 845, `nelisp--casify-simple` 535, `nl_ct2_contents_ref` 400 |
| `(string-prefix-p "ab" "abc")` | 1093 | 50 | 6,137 | `wf_vmproto_run` 755, `nl_string_read64` 671, `wf_arg_word` 642 |
| `(upcase "hello")` | 4139 | 116 | 10,941 | `nl_ct2_sub_p` 845, `nelisp--casify-simple` 535, `nl_ct2_contents_ref` 400 |
| `(string-to-number "123")` | 675 | 35 | 4,840 | `nl_bi_strptr` 697, `nl_string_read64` 357, `nl_read_int_or_bignum_w` 345 |
| `(char-to-string 97)` | 734 | 35 | 4,055 | `nl_alloc_bytes` 391, `nl_n4_apply_raw_w` 378, `nl_word_data` 352 |
| `(number-to-string 123)` | 634 | 43 | 3,871 | `nl_n4_apply_raw_w` 378, `nl_word_data` 352, `nl_alloc_bytes` 279 |
| `(compare-strings "abc" 0 3 "abd" 0 3)` | 1199 | 57 | 5,234 | `nl_string_read64` 650, `wf_arg_word` 642, `nl_apply_builtin_leaf_171_w` 560 |
| `(string-trim " a ")` | 5871 | 500 | 26,538 | `nlre--nat-sm` 3166, `nl_gv_fast_s` 2271, `wf_bytecode_w_varref` 1246 |
| `(make-string 5 97)` | 366 | 52 | 3,300 | `nl_n4_apply_raw_w` 378, `nl_apply_builtin_leaf_187_w` 361, `nl_word_data` 352 |
| `(buffer-substring-no-properties 5 25)` | 414 | 54 | 3,559 | `nl_gb_substring` 464, `nl_apply_builtin_leaf_146_w` 432, `nl_n4_apply_raw_w` 378 |
| `(assoc-string "b" '("a" "b"))` | 379 | 66 | 3,712 | `wf_assoc_string_walk_w` 470, `nl_n4_apply_raw_w` 378, `nl_word_data` 352 |
| `(substring-no-properties "abcdef" 1 3)` | 713 | 50 | 3,184 | `substring-no-properties` 645, `wf_vmproto_run` 198, `nl_string_new` 195 |
| `(number-to-string 1.5)` | 4454 | 343 | 13,897 | `nl_clz_rec` 2671, `nl_shortest` 1999, `nl_lem_compute` 889 |
| `(string-suffix-p "bc" "abc")` | 236 | 86 | 2,903 | `string-suffix-p` 343, `nl_string_mapping_op` 264, `wf_vmproto_run` 191 |
| `(string-to-number "1.5")` | 473 | 109 | 3,292 | `nl_bi_strptr` 697, `nl_string_read64` 356, `string-to-number` 299 |
| `(split-string "a b c")` | 5130 | 982 | 14,957 | `nlre--split-on-whitespace` 2931, `nc_memq_fast` 1194, `nreverse` 987 |
| `(string-join '("a" "b") ",")` | 0 | 3 | 79 | `wf_vmproto_run` 93 before other setup deltas |

The two folded GNU rows are compiler cases. Every other row exceeds twice
the local GNU time. The hot functions and their self counts are shown above.
For all owners and inclusive counts, retain the Callgrind pairs with
`SELFGATE_IR_KEEP_WORK=1` and read them with
`tools/ai/callgrind-row-delta.py`.

## Real-use control

| Row | Historical pin Ir | Fresh r178 Ir |
|---|---:|---:|
| `sk` | 601,483,083 | 601,140,787 |
| `drd` | 265,882,593 | 382,826,536 |

In the differential call graphs, `sk` had 24 named incoming suffix checks
and one property-free substring call. For `drd`, the corresponding counts
were 11 and 229. The Dired row also exposed 20 calls to `string`,
16 to `split-string`, four each to `upcase` and `downcase`, and one each
to `capitalize` and `string-width`. Counts omit same-name bridge edges
and calls hidden inside generic dispatch, so they are lower bounds.

## Shared costs

- `upcase` and `downcase` already have an ASCII leaf. With the actual default
  table it returns 65, 97, "HELLO", and "hello" for the four priority shapes.
  Their caller path still resolves the current table and traverses a provider
  wrapper. String results also check the text-property side table. A future
  entry needs to check the property state before allocating the result.
- `char-equal` validates both characters, reads the buffer-local or dynamically
  bound `case-fold-search`, and resolves the active case table before comparing
  folded characters. The word VM alone accounts for 7,652 self Ir per call in
  the ordinary folding case. `capitalize` and `upcase-initials` additionally
  walk word syntax and build the transformed string.
- The default buffer has a display table. `char-width` and `string-width`
  first resolve and validate display state and check the empty-table cache.
  The string leaf itself already returns 5 and 6 for the ASCII and Japanese
  inputs. A width entry still needs the active table, tab and control policy,
  and optional range semantics. The range-taking string route can allocate
  an intermediate substring.
- Short-string costs recur at optional or rest argument boundaries, generic
  call dispatch, and allocation. `string` checks a rest list and uses
  `mapcar`, then `concat`. Replacement builds a list of replacement and
  substring pieces. Trim and split reach regexp machinery. Numeric conversion
  already delegates common parsing and formatting to existing providers.
  GNU constant folding is a separate issue for literal callers.
- The warmed deltas cancel first-call byte compilation. The profile describes
  repeated calls, so startup compilation alone cannot explain the measured gap.

## Order and stopping point

Start with the shared case path for `upcase` and `downcase`, then
`char-equal`, then the display-state path for `char-width` and
`string-width`. Preserve the current provider-selection semantics in both
bytecode and native callers. Design the leaf guards using the GNU golden,
including custom tables, unibyte input, string properties, dynamic bindings,
and redefined names. A decline must happen before result allocation or any
other observable action.

After those priority forms, the observed counts times the supplied ratios
put property-free substring, the string constructor, suffix checking,
capitalization, splitting, and decimal parsing in that order. Measure
nonconstant replacement and joining separately from their folded rows.
Collect named counts for unobserved paths before ranking them. Recheck both
real-use rows after each applicable change.

The priority forms spend enough instructions in dispatch and policy lookup
to require a direct native entry with fused guards. Trimming the existing
Lisp bodies leaves the caller costs in place. This lane stops at the census.
No runtime provider changed. Direct-call IDs 290–319 remain unallocated.
