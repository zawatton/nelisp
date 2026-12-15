# synscen4: uncomment and indent census

Base: `origin/lane/speed-base-r140`, `21c30a66b7626c68a99d9e71ab904934e0d4e765`.
This lane changes benchmarks and evidence only. There is no product optimization.
The supplied R3c/R3a timings remain 5.13/5.79 seconds against GNU Emacs
31.1's 0.072/0.148 seconds (71.25x/39.12x); these are the request's reference
measurements, not measurements from this Cloud host.

On this Cloud host, three fresh alternating GNU/NeLisp runs of the
reconstructed fixtures gave the following median operation times. Both
before and after this census use the same product executable and dump;
the lane makes **no speedup claim**.

| Row | NeLisp before / after | GNU 31.1 | Ratio | NeLisp sample range |
|---|---:|---:|---:|---:|
| R3c uncomment | 5.998670 / 5.998670 s | 0.091639 s | 65.46x | 5.902298–6.893131 s |
| R3a indent | 7.663217 / 7.663217 s | 0.225198 s | 34.03x | 7.598240–7.857158 s |

These are one set of observations applying to the unchanged product,
not independently repeated before/after trials. Timings used CPU 4,
with no concurrent build, host check, or Callgrind runs.
The instruction census, rather than these host-sensitive wall times,
is the basis for the cost rankings.

## Workload and measurement contract

`synscen4.el` reconstructs the two operations on the first 3,000 lines of
the base's `vendor/emacs-lisp/subr.el`, in `emacs-lisp-mode`, retaining the
rest of the file as backing text. GNU generates the inputs and expected
outputs once, outside the measured processes. Uncomment starts with GNU
`comment-region`'s output and passes the region end without narrowing.
Indent removes leading whitespace from the first 3,000 lines, narrows to
them, and calls `indent-region`, following the existing `indreg` row's
backing-buffer convention. The original everyday-ops driver is not in this
checkout; this is an explicitly described reconstruction, not a claim to
have rerun that missing driver verbatim.

Each fresh process loads definitions and then calls `syn4-run` **outside
`load`**. Active N=1 minus the same row at N=0 includes one operation and
its output check. Input/oracle reading and mode setup occur on both sides.
Both sides compute the output MD5, and the active output must match GNU.
Uncomment's input is 346,158 bytes, its output 338,196 bytes; indent's
input is 326,123 bytes, its output 332,215 bytes. The one non-ASCII
character in subr.el is outside the edited region, and remains in the
backing text. File bytes and buffer character counts therefore differ by one.

The full, dynamically linked, unstripped Linux x86-64 reader is SHA-256
`2770d5b6f923b28ceb2b1d2884d50ed9dfde5694300a4a35ab1b3bcd03c0017f`.
The standard baked dump is SHA-256
`f07e04831526b8d9e134ecd65c2a88747214ed17a03f766c0b20ac8e7e876719`.
The build command was `make standalone-reader-dynamic STANDALONE_DYNAMIC_BIN=target/nelisp`.
Census and verification use this same full reader configuration. A six-row
native-compilation/process preflight passed all six cases; see
`par-preflight.log` and `par-preflight-summary.json` in the evidence directory.
The standard bake required staging GNU-compiled `.elc` companions for
1,293 vendor files whose sources match this GNU 31.1 toolchain byte for byte.
An earlier incomplete setup failed on `first-change-hook`; its temporary
preload and its preliminary profiles are excluded from this report.

Callgrind 3.24.0 runs use uncompressed function names and positions,
`--vgdb=no`, fresh processes and CPU affinity. Costs below are **net self
Ir by symbol**, excluding callees, aggregated over all positions of that
symbol. The reducer reuses `bench/custom-rows/profile-delta.py`'s existing
`native_symbols` resolver and joins `nc_ID`/`nc_d_ID` to the same base's
FX data. The compiler's `nc_ID` ABI is generated at
`lisp/nelisp-cc-fxir-native.el:1375` and `:2025`; the scanner's ID is in
`lisp/nelisp-fxir-native-data.el:219`. No map writer was added.
Raw `nm -n` output, compressed Callgrind inputs, hashes, full symbol deltas,
and probe outputs accompany this report. Native file:line references are
definition/generator locations, **not** sampled instruction line tables.
Negative deltas from subtraction are retained in the full data.

The disjoint groups classify the executing owner, not the transitive Lisp
caller. Shared dispatch/allocation work stays in `other`; `wf_bytecode_*`
is the bytecode VM. Shared string copies and byte/character conversions
are under `string/aref`; their callers can be snapshots or edits.
Inclusive call-edge costs, when used for diagnosis, overlap and are not
added to the self-Ir totals.

## Instruction census

All four symbol sums exactly equal their Callgrind summary deltas.

| Row | NeLisp net self Ir | GNU 31.1 net self Ir | NeLisp/GNU |
|---|---:|---:|---:|
| R3c uncomment | 19,815,948,489 | 802,714,850 | 24.69x |
| R3a indent | 32,320,951,668 | 2,053,111,362 | 15.74x |

| Group, all symbols | Uncomment self Ir | % | Indent self Ir | % |
|---|---:|---:|---:|---:|
| regexp | 757,211,772 | 3.82 | 563,829,039 | 1.74 |
| text properties | 41,696,160 | 0.21 | 953,935,011 | 2.95 |
| syntax-table lookup | 186,851,980 | 0.94 | 663,734,139 | 2.05 |
| scanner loops | 1,204,135,335 | 6.08 | 3,157,676,153 | 9.77 |
| string/aref | 4,971,207,672 | 25.09 | 4,703,460,983 | 14.55 |
| buffer text snapshot | 829,475,118 | 4.19 | 537,826,797 | 1.66 |
| edits | 40,169,107 | 0.20 | 75,772,447 | 0.23 |
| bytecode VM | 849,862,727 | 4.29 | 787,891,113 | 2.44 |
| other | 10,935,338,618 | 55.18 | 20,876,825,986 | 64.59 |

`nl_gb_substring` is shared by whole snapshots and smaller buffer substrings;
its bucket is an owner classification, not a claim that all its Ir copies
whole buffers. `other` includes the FX interpreter, native call machinery,
allocation, and GC. Categories with no top-30 entry still appear above
and in the full [symbol table](synscen4/sites.tsv).

### R3c uncomment: top 30 net self-Ir sites

Rank is global within this row; display order groups those 30 sites by owner.

| Rank | Group | Owner / linked symbol | Net self Ir | % | Definition or generator |
|---:|---|---|---:|---:|---|
| 21 | regexp | `m5_rx_scan` | 205,926,263 | 1.04 | `scripts/nelisp-standalone-build.el:81054` |
| 27 | regexp | `nlre--match-list / nc_4760` | 156,492,850 | 0.79 | `lisp/nelisp-stdlib-regexp.el:2537` |
| 5 | scanner loops | `emacs-syntax-table--parse-ascii-run / nc_4299` | 573,288,237 | 2.89 | `packages/emacs-lib-core/src/emacs-syntax-table.el:499` |
| 6 | scanner loops | `emacs-syntax-table--parse-interval / nc_4301` | 540,330,554 | 2.73 | `packages/emacs-lib-core/src/emacs-syntax-table.el:514` |
| 1 | string/aref | `nl_str_checkpoint_offset` | 3,181,419,331 | 16.05 | `scripts/nelisp-standalone-build.el:36715` |
| 10 | string/aref | `nl_apply_builtin_frame_leaf_246_w (aref) / nl_apply_builtin_frame_leaf_246_w` | 396,423,550 | 2.00 | `scripts/nelisp-standalone-build.el:60985` |
| 12 | string/aref | `nl_bi_strptr` | 366,364,832 | 1.85 | `scripts/nelisp-standalone-build.el:48861` |
| 15 | string/aref | `nl_string_read64` | 271,350,933 | 1.37 | `lisp/nelisp-cc-string-blocks.el:202` |
| 20 | string/aref | `nl_mut_str_push_byte` | 209,961,773 | 1.06 | `lisp/nelisp-cc-evalport-nonenv-mut-str-push.el:21` |
| 30 | string/aref | `nl_bi_strlen` | 129,291,469 | 0.65 | `scripts/nelisp-standalone-build.el:48874` |
| 2 | buffer text snapshot | `nl_gb_substring` | 824,084,125 | 4.16 | `lisp/nelisp-cc-fx-call-primitives.el:543` |
| 13 | bytecode VM | `wf_bytecode_w_fast_run` | 333,446,721 | 1.68 | `scripts/nelisp-standalone-build.el:29157` |
| 3 | other | `m5_fx_run_body` | 719,804,704 | 3.63 | `scripts/nelisp-standalone-build.el:35806` |
| 4 | other | `nl_gc_mark_cons` | 593,894,155 | 3.00 | `scripts/nelisp-standalone-build.el:10302` |
| 7 | other | `m5_fx_subr_argv` | 517,939,040 | 2.61 | `lisp/nelisp-cc-fx-call-primitives.el:2177` |
| 8 | other | `nc_boxed_subr_call` | 455,057,989 | 2.30 | `lisp/nelisp-cc-fxir-native.el:1508` |
| 9 | other | `nl_n4_push_words` | 429,775,202 | 2.17 | `scripts/nelisp-standalone-build.el:71924` |
| 11 | other | `nc_call` | 383,726,288 | 1.94 | `lisp/nelisp-cc-fxir-native.el:1543` |
| 14 | other | `nl_directcall_invoke_id` | 305,505,717 | 1.54 | `scripts/nelisp-standalone-build.el:74513` |
| 16 | other | `nl_alloc_bytes` | 259,616,528 | 1.31 | `scripts/nelisp-standalone-build.el:1860` |
| 17 | other | `nl_subr_argv_call` | 237,009,640 | 1.20 | `scripts/nelisp-standalone-build.el:73758` |
| 18 | other | `m5_fx_subr_prim2_desc` | 225,533,163 | 1.14 | `scripts/nelisp-standalone-build.el:48011` |
| 19 | other | `m5_fx_primitive_run` | 216,356,264 | 1.09 | `lisp/nelisp-cc-fx-call-primitives.el:1961` |
| 22 | other | `m5_fx_word_ptr` | 202,763,713 | 1.02 | `lisp/nelisp-cc-fx-call-primitives.el:2181` |
| 23 | other | `nl_gc_mark_vectorlike_img` | 198,622,101 | 1.00 | `scripts/nelisp-standalone-build.el:9841` |
| 24 | other | `nl_eic_prim2_run` | 194,031,911 | 0.98 | `scripts/nelisp-standalone-build.el:75027` |
| 25 | other | `nl_gc_mark_word` | 177,633,359 | 0.90 | `scripts/nelisp-standalone-build.el:9883` |
| 26 | other | `nl_n4_finish_w` | 159,985,360 | 0.81 | `scripts/nelisp-standalone-build.el:72069` |
| 28 | other | `m5_fx_call_subr_resolved` | 153,755,150 | 0.78 | `scripts/nelisp-standalone-build.el:47969` |
| 29 | other | `nc_enter` | 152,756,286 | 0.77 | `lisp/nelisp-cc-fxir-native.el:1732` |

### R3a indent: top 30 net self-Ir sites

Rank is global within this row; display order groups those 30 sites by owner.

| Rank | Group | Owner / linked symbol | Net self Ir | % | Definition or generator |
|---:|---|---|---:|---:|---|
| 10 | text properties | `get-text-property / nc_4343` | 839,182,685 | 2.60 | `scripts/nelisp-stdlib-prelude.el:22705` |
| 1 | scanner loops | `emacs-syntax-table--parse-ascii-run / nc_4299` | 1,526,594,028 | 4.72 | `packages/emacs-lib-core/src/emacs-syntax-table.el:499` |
| 2 | scanner loops | `emacs-syntax-table--parse-interval / nc_4301` | 1,441,648,052 | 4.46 | `packages/emacs-lib-core/src/emacs-syntax-table.el:514` |
| 5 | string/aref | `nl_apply_builtin_frame_leaf_246_w (aref) / nl_apply_builtin_frame_leaf_246_w` | 1,018,730,777 | 3.15 | `scripts/nelisp-standalone-build.el:60985` |
| 7 | string/aref | `nl_str_checkpoint_offset` | 981,580,853 | 3.04 | `scripts/nelisp-standalone-build.el:36715` |
| 11 | string/aref | `nl_bi_strptr` | 736,013,602 | 2.28 | `scripts/nelisp-standalone-build.el:48861` |
| 19 | string/aref | `nl_string_read64` | 492,361,968 | 1.52 | `lisp/nelisp-cc-string-blocks.el:202` |
| 23 | string/aref | `nl_mut_str_push_byte` | 395,025,181 | 1.22 | `lisp/nelisp-cc-evalport-nonenv-mut-str-push.el:21` |
| 27 | string/aref | `nc_aref_fast` | 330,053,359 | 1.02 | `lisp/nelisp-cc-fxir-native.el:1807` |
| 28 | string/aref | `nl_bi_strlen` | 325,740,305 | 1.01 | `scripts/nelisp-standalone-build.el:48874` |
| 16 | buffer text snapshot | `nl_gb_substring` | 534,993,269 | 1.66 | `lisp/nelisp-cc-fx-call-primitives.el:543` |
| 3 | other | `m5_fx_subr_argv` | 1,334,209,327 | 4.13 | `lisp/nelisp-cc-fx-call-primitives.el:2177` |
| 4 | other | `nc_boxed_subr_call` | 1,147,751,964 | 3.55 | `lisp/nelisp-cc-fxir-native.el:1508` |
| 6 | other | `nl_n4_push_words` | 1,002,782,091 | 3.10 | `scripts/nelisp-standalone-build.el:71924` |
| 8 | other | `nc_call` | 975,047,919 | 3.02 | `lisp/nelisp-cc-fxir-native.el:1543` |
| 9 | other | `m5_fx_run_body` | 952,737,828 | 2.95 | `scripts/nelisp-standalone-build.el:35806` |
| 12 | other | `nl_directcall_invoke_id` | 637,655,491 | 1.97 | `scripts/nelisp-standalone-build.el:74513` |
| 13 | other | `bf_read_one_hint_start` | 635,421,966 | 1.97 | `scripts/nelisp-standalone-build.el:44254` |
| 14 | other | `nl_subr_argv_call` | 593,089,336 | 1.83 | `scripts/nelisp-standalone-build.el:73758` |
| 15 | other | `m5_fx_subr_prim2_desc` | 573,130,302 | 1.77 | `scripts/nelisp-standalone-build.el:48011` |
| 17 | other | `m5_fx_word_ptr` | 528,161,706 | 1.63 | `lisp/nelisp-cc-fx-call-primitives.el:2181` |
| 18 | other | `m5_fx_primitive_run` | 508,234,404 | 1.57 | `lisp/nelisp-cc-fx-call-primitives.el:1961` |
| 20 | other | `nl_eic_prim2_run` | 473,898,826 | 1.47 | `scripts/nelisp-standalone-build.el:75027` |
| 21 | other | `nl_alloc_bytes` | 472,834,703 | 1.46 | `scripts/nelisp-standalone-build.el:1860` |
| 22 | other | `nl_gc_mark_cons` | 444,950,847 | 1.38 | `scripts/nelisp-standalone-build.el:10302` |
| 24 | other | `nl_n4_finish_w` | 374,312,768 | 1.16 | `scripts/nelisp-standalone-build.el:72069` |
| 25 | other | `nc_enter` | 356,440,911 | 1.10 | `lisp/nelisp-cc-fxir-native.el:1732` |
| 26 | other | `nc_call2` | 336,965,696 | 1.04 | `lisp/nelisp-cc-fxir-native.el:1770` |
| 29 | other | `nc_late_special_p` | 280,046,876 | 0.87 | `lisp/nelisp-cc-fxir-native.el:1481` |
| 30 | other | `nc_memq_fast` | 251,889,558 | 0.78 | `lisp/nelisp-cc-fxir-native.el:1913` |

### Top three symbols across the two rows

These ranks use summed exclusive Ir across both operations, not inclusive
costs or inferred caller attribution. The top three for uncomment alone
are string checkpoints, buffer substring materialization, and the FX
interpreter; for indent alone they are the two native scanner rows and
`m5_fx_subr_argv`. The scanner is already native in both rows.

| Combined rank | Owner and source | Uncomment / indent self Ir | GNU 31.1 construct doing the corresponding work |
|---:|---|---:|---|
| 1 | `nl_str_checkpoint_offset` (`nl_str_checkpoint_offset`), `scripts/nelisp-standalone-build.el:36715` | 3,181,419,331 / 981,580,853 | `syntax.c:3174` `scan_sexps_forward` keeps character and byte cursors together; `regex-emacs.c:4072` `re_match_2_internal` walks the subject pieces. GNU does not build a new string checkpoint table for each post-edit subject. |
| 2 | `emacs-syntax-table--parse-ascii-run` (`nc_4299`), `packages/emacs-lib-core/src/emacs-syntax-table.el:499` | 573,288,237 / 1,526,594,028 | `syntax.c:3174` `scan_sexps_forward` / its ASCII runs read the buffer through byte positions and syntax codes. NeLisp owner is the existing native FX row **4299**, not a Lisp scanner awaiting native compilation. |
| 3 | `emacs-syntax-table--parse-interval` (`nc_4301`), `packages/emacs-lib-core/src/emacs-syntax-table.el:514` | 540,330,554 / 1,441,648,052 | `syntax.c:3174` `scan_sexps_forward` implements parser state transitions in C. Syntax property boundaries/readouts use `textprop.c:593` `Fget_text_property` and `textprop.c:1017` `Fnext_single_property_change`. NeLisp owner is native FX row **4301**. |

The snapshot contrast is concrete: `regex-emacs.c:3408` `re_search_2`
accepts the two sides of the gap as two spans; `syntax.c:2107`
`skip_syntaxes` scans buffer text directly. Edits use `insdel.c:1991`
`del_range_2` and `insdel.c:249` `adjust_markers_for_delete`, with
property intervals handled by `textprop.c`, instead of requiring
a fresh whole-buffer subject after each edit. The highest uncomment
site, `scripts/nelisp-standalone-build.el:36715`, builds checkpoints every
256 characters for a new multibyte string identity. It has 2,648 net
calls and 3,181,419,331 self Ir. The one non-ASCII character outside the
edited region keeps those whole-buffer subjects multibyte.

This census does not rederive the scanner-span parity in the request.
The matched call counts/spans are treated as the supplied premise. It
identifies overhead remaining when the native scanner scans those spans.

## Snapshot scaling during R3c

Diagnostic wrappers are enabled only with `SYN4_PROBE=1`; they are absent
from the instruction census and wall-time comparisons. A materialization
means a `nelisp-buffer-string` call whose tcache tick did not match the
buffer tick. Copied bytes are the returned string's byte length, counting
the whole backing buffer rather than the accessible region. They exclude
allocator metadata, character-position scans, and unrelated substring copies.

The whole-buffer rebuild hypothesis is confirmed. Every nonempty deletion
has exactly one subsequent snapshot rebuild, plus one initial snapshot.
For deletion j (1 through 2,654), that copy is `346158 - 3*j` bytes:
346,155 down to 338,196. Copies after edits total **908,133,777 bytes**,
or **342,175.5 bytes per edit**. Including the initial snapshot gives
**908,479,935 bytes**, about 866.4 MiB.

| Edited lines | Deletes | Materializations | Bytes copied | Bytes per edit, excluding initial copy | Snapshot byte span |
|---:|---:|---:|---:|---:|---:|
| 100 | 79 | 80 | 27,683,160 | 346,038 | 345,921–346,158 |
| 500 | 429 | 430 | 148,571,235 | 345,513 | 344,871–346,158 |
| 1,000 | 866 | 867 | 298,992,753 | 344,857.5 | 343,560–346,158 |
| 2,000 | 1,756 | 1,757 | 603,571,668 | 343,522.5 | 340,890–346,158 |
| 3,000 | 2,654 | 2,655 | 908,479,935 | 342,175.5 | 338,196–346,158 |
| 1,000, padded | 866 | 867 | 592,208,685 | 683,053.5 | 681,756–684,354 |

The 3,000-line row has 2,655 materializations: one regexp miss and 2,654
skip-syntax misses. Skip-syntax also has 2,654 memo hits; other snapshot
callers have 2,654 hits. `nlre--nat-buffer-text` has 6,305 hits, one
deferred miss, and one materializing miss. Thus its post-edit deferral
policy does not prevent these copies: the direct snapshot in
`packages/emacs-lib-core/src/emacs-syntax-table.el:1319` has already
rebuilt the cache before the later regexp request.

Doubling the backing text by appending 338,196 bytes leaves the 1,000-line
row's 866 edits and 867 materializations unchanged. Copied bytes grow from
298,992,753 to 592,208,685: exactly `867 * 338196` extra bytes. All six
scaling outputs, including the padded case, match GNU's output hashes.

The uninstrumented Callgrind call counts agree with the diagnostic probes:

| Linked FX body | Net Callgrind calls | Probe count |
|---|---:|---:|
| `nc_4654`, `nelisp-buffer-string` | 7,963 | 2,655 misses + 5,308 hits |
| `nc_4768`, `nlre--nat-buffer-text` | 6,307 | 6,305 hits + one defer + one materialize |
| `nc_4302`, skip-syntax | 5,308 | 2,654 snapshot hits + 2,654 misses |


## Delete path

All 2,654 R3c `delete-region` calls reach
`nelisp--delete-region-reference`; all are nonempty, and all have an
affected live marker. None has a marker-valued endpoint. This distinguishes
the endpoint type guard from the live-marker guard. The supplementary
`synscen4-delete-guards.el` probe finds **2,539 calls with a non-nil text
property structure**, which hit that earlier guard, and **115 remaining
calls refused by the marker guard**. There are zero overlay guards.
The copied end marker
at `vendor/emacs-lisp/newcomment.el:938` is sufficient to make
`nl_gb_delete_markers_clear` decline: it checks for a marker at or after
the deletion start (`lisp/nelisp-cc-fx-call-primitives.el:637`). The fast
route is `nl_gb_delete_run` at `:909`, then `nl_gb_delete_core` at `:869`;
the fallback delegate is at `:1454`. These are the same constructs as the
reviewer's earlier line references, shifted in this base.

The probe times only the delegated reference body, after its own marker
inspection. This is a diagnostic inclusive duration with wrapper overhead,
not an uninstrumented Ir attribution. The dedicated edit-owner self Ir
and marker-shift symbols below give the corresponding uninstrumented
instruction evidence. Shared VM/dispatch costs cannot be uniquely charged
to deletion merely from a symbol census.
Callgrind independently records 2,654 entries into `nl_gb_delete_run`,
with **116,934 self Ir**. The marker-shift FX row `nc_4633`
(`nelisp-buffer--shift-markers-on-delete`) has 2,654 calls,
**7,110,147 self Ir** and 20,188,911 inclusive call-edge Ir. The entire
dedicated edit-owner group has **40,169,107 self Ir**; this excludes
deletion's share of the common VM and call machinery. These numbers
must not be added to overlapping inclusive costs.
The 3,000-line probe recorded **0.208429 seconds**, or **78.53 microseconds
per declined deletion**, inside the delegated body. This is 2.5% of that
instrumented run's 8.341008-second operation. It was collected without
background profiling; the comparison remains diagnostic because the
wrappers change execution and add overhead.

## Verification and reproduction

Both synthetic self-gate rows use generated Lisp lines and a 338,196-byte
backing buffer, with one non-ASCII character outside the edit and full
edited-text assertions. `s4uc` uncomments 3,000
lines; `s4in` indents 3,000 lines (1,500 two-line forms). Existing `ucl`
covers only 1,000 lines, and existing indent rows use owner-file fixtures,
so the new rows preserve this workload shape without using owner files.

| New synthetic row | NeLisp net Ir | GNU 31.1 net Ir | Ratio |
|---|---:|---:|---:|
| `s4uc` | 10,211,647,978 | 295,726,865 | 34.53x |
| `s4in` | 9,238,631,083 | 185,263,714 | 49.87x |

The new rows use the existing `verify` policy: both active and control
processes must print `IR-ROW-COMPLETE`. A negative control replaces the
row helper with an intentional assertion error. Callgrind still reports
instructions, but the completion sentinel is absent, so the policy rejects
the run. The failing output is archived as `sentinel-negative.*`; the
normal active/control outputs contain the sentinel.

The broad `tools/ai/nelisp-ai.sh check` was attempted. Compile lint found
errors in unchanged source (including `src/nelisp-buffer.el:321` and
`src/nelisp-eval.el:277`); partial-inventory found the unchanged stale
`featurep|scripts/build-nelisp-bootstrap.el|_subfeature` acceptance.
Parens checking passed 1,422 files and generated-source parsing passed
five checks. The broad check was stopped when it reached gate-mutation,
which rebuilds/mutates the census executable. It is not reported as PASS.
It was restarted with `NELISP_CHECK_SKIP=gate-mutation` to finish the
remaining host checks without modifying the profiled executable; that
explicit omission is not counted as a passed mutation check. The completed scoped verdict
reported **13 problems**: compile, doc200-census, prelude-toplevel-check,
partial-inventory, gate-selfcheck, ns-gate, fallback-inventory,
unsafe-inventory, ns-inventory, pkg-load-lists,
substrate-presence-corpus-check, vendor-shadow-gate, and divergence-ledger.
The complete log is [archived](synscen4/check.log.gz). No product-source,
namespace, unsafe, or gate expectation files were changed to mask them.
The requested lane-selfgate receipt is committed separately and alone
after the report; consult that receipt for its actual verdict.

From the repository root, with GNU Emacs 31.1 and Valgrind on PATH:

```sh
export TMPDIR=/tmp
export XDG_CACHE_HOME="$PWD/target/synscen4-cache"
export NELISP_HOME="$PWD"
make standalone-reader-dynamic STANDALONE_DYNAMIC_BIN=target/nelisp
make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=. NELISP_BIN=target/nelisp
SYN4_GENERATE=1 SYN4_DIR=/tmp/syn4 emacs -Q --batch -l bench/census/synscen4.el
# For each ROW=uc,in and N=0,1, in fresh processes:
SYN4_DIR=/tmp/syn4 SYN4_ROW=uc SYN4_N=1 \
  valgrind --tool=callgrind --vgdb=no --compress-strings=no --compress-pos=no \
  --callgrind-out-file=target/synscen4/nelisp-uc-1 \
  target/nelisp --cold-load-from build/nemacs-runtime.dump --eval \
  '(progn (nemacs-runtime-dump-reinit) (load "bench/census/synscen4.el" nil t t) (syn4-run))'
# GNU uses the same environment and flags, followed by:
# emacs -Q --batch -l bench/census/synscen4.el --eval '(syn4-run)'
python3 bench/census/synscen4.py target/synscen4 > target/synscen4/sites.tsv
# For counters, omit Valgrind and set SYN4_PROBE=1; SYN4_LINES selects
# 100,500,1000,2000,3000 lines; SYN4_PADDING=338196 adds the backing tail.
tools/ai/lane-selfgate.sh origin/lane/speed-base-r140
```

Use an 8-GiB address-space limit and a timeout as in the recorded runs.
Load the report's `.gz` profiles by decompressing them into the reducer's
input directory; the reducer reads the executable's symbols directly, so
use the recorded matching binary or resolve with the archived `nm` output.
