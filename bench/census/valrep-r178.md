# Doc 252 on r178

Control source is `origin/lane/speed-base-r178` at
`82acc15d173bacb182c4224993a3d6b549076c66`. The earlier sequencing and owner
decisions are in the plan at `e09108b34`. The native execution model and value
widths come from [Doc 229](../../docs/design/229-native-lisp-values-gnu-object-words.org)
and [Doc 253](../../docs/design/253-value-width-profiles.org).

## Encoding sites

Run `python3 tools/ai/valrep-encoding-census.py` for file, line, column,
enclosing definition, encoding family and mediation. Use `--counts` to group
by file and function. Save that TSV and use `--check FILE` to reject growth in
a literal or review-candidate group. The count is per form and family. A
mask and its comparison can both appear. Source templates are counted once
where written, including generated DSL and recognizers. Named helper calls
and constants appear as well. An ambiguous candidate requires review of its
operand's owner, especially for 32-byte allocations, masks shared with
non-value flags, and zero in a field that could be an address or a status.
The census cannot see encodings computed from ordinary arithmetic or
propagated through unlabelled variables. The existing activation audit supplies
the manual source walk for those classes.

The r178 scan found 5,228 literal matches, 9,424 ambiguous candidates, 5,093
named matches and 2 profile-definition forms, in 360 source files and 4,096
file/definition groups with at least one match.

| Encoding family | Literal | Ambiguous | Named | Definition |
| --- | ---: | ---: | ---: | ---: |
| 32-byte-allocation | 0 | 1,188 | 0 | 0 |
| constant | 0 | 0 | 157 | 0 |
| emitted-literal | 0 | 6 | 0 | 0 |
| extern-helper | 0 | 0 | 96 | 0 |
| fixnum-limit | 122 | 0 | 0 | 0 |
| helper | 0 | 0 | 4,840 | 0 |
| helper-result-literal | 0 | 45 | 0 | 0 |
| kind-result | 11 | 0 | 0 | 0 |
| machine-immediate | 0 | 190 | 0 | 0 |
| mask-or-tag | 286 | 3,523 | 0 | 0 |
| masked-tag-test | 0 | 1,930 | 0 | 0 |
| object-kind | 3,183 | 0 | 0 | 0 |
| shift | 128 | 1,036 | 0 | 0 |
| short-kind-test | 0 | 478 | 0 | 0 |
| slot-arithmetic | 0 | 100 | 0 | 0 |
| slot-field | 0 | 924 | 0 | 0 |
| status | 674 | 0 | 0 | 0 |
| status-store | 0 | 4 | 0 | 0 |
| tag-definition | 38 | 0 | 0 | 0 |
| word-arithmetic | 192 | 0 | 0 | 0 |
| word-constant | 594 | 0 | 0 | 0 |
| word-profile | 0 | 0 | 0 | 2 |

The largest files by combined literal and ambiguous matches are `scripts/nelisp-standalone-build.el` (8,008), `lisp/nelisp-cc-fx-call-primitives.el` (888), `lisp/nelisp-elf-write.el` (555), `lisp/nelisp-aot-compiler.el` (476), `lisp/nelisp-cc-fxir-native.el` (410).

| Owner | Spelling to review | Existing helper |
| --- | --- | --- |
| WORD classifier and accessor forms in `scripts/nelisp-standalone-build.el` | `nl_word_payload`, `nl_word_data`, `nl_word_length` use low masks 1/3/7, literal reference tags, shift 2 and object kind mask 63 | `nl_val_tag` uses `nelisp-value-layout-word-kind`. Some reference addresses go through the LP64 width helper but pass a literal tag. |
| Compatibility views in `lisp/nelisp-cc-val-load.el`, `lisp/nelisp-cc-sexp-clone-into.el`, `lisp/nelisp-sexp-layout.el` | `nl_vci_scalar`, `nl_vci_copy32` and physical writers encode 0/1/2, 0/8/16/24 and 32 bytes | `nelisp-value-layout-kind`, the slot tag/store helpers, and the named Sexp offsets already exist. |
| Result boundaries in standalone and `lisp/nelisp-native-value-abi.el` | `nl_abi_word_to_rc`, `nl_abi_lookup_to_rc` and consumers distinguish result words, pointer vacancies and exit/miss/decline | There are adapters for the two directions. Numerous consumers still test raw 0 or 2. |
| Collector and cold arena in standalone | `nl_gc_mark_word`, weak tracing, `nl_gc_pin_imm_word`, `nl_fa_field` and `nl_cold_reloc` inspect low bits or remap addresses | The existing typed edge and width helpers mediate some arms. Raw relocation metadata owns its own format. |
| GNU native modules in `lisp/nelisp-eln-abi.el`, `lisp/nelisp-eln-objects.el` | GNU scalar word, symbol displacements, object views, import/provenance checks | The GNU producer profile and codec are separate from NeLisp's value-layout profile. |

A syntactic classification is insufficient for cutover. Read the remaining
generator templates for immediate-return and register-mask operands, inspect
the linked-unit forms, and confirm each zero/2 use against the producer's
contract. In particular, raw-zero vacant addresses, Lisp nil, exit state,
and status-zero success have different owners. Doc 253's W32-wide profile
also requires separating a Lisp word from the width of a host pointer.

## Dynamic measurements

The profile rows are `org300` (parse and verify 300 headings), `tpedit`
(200 insert-and-delete pairs in fontified text), `flel` (font-lock a
fresh 100-defun Elisp buffer), and `valrep-init` (load the repository's
clean early-init and init files and require three stock libraries).
The init row is a repeatable fixture, separate from the historical user
init. Runtime profiles use the baked dump and reinit. For all but typing, Ir and outgoing edge counts are N minus N=0 with
the same fixture preparation. For Org both counts use a client-request
window around `selfgate-run` after loading Org, and deduct the N=0
window that still builds the buffer and enters Org mode. For `tpedit`, count only the explicit
`PCF-END` window after the warm edit. Use
`SELFGATE_IR_BACKEND=callgrind SELFGATE_IR_KEEP_WORK=1` with
`tools/ai/selfgate/measure-ir.sh 1 org300 tpedit flel valrep-init` to
retain the profiles. The selfgate runner records Ir per edit pair for
`tpedit`. The tables below use the total 200-pair window unless marked
per pair.

GNU 31.1 runs the same row functions under `-Q --batch` with a private
home, no PCF instrumentation, and whole-process N minus N=0. GNU's edit
row therefore measures the slope over the paired edit iterations
with the same setup, and its package startup/preload boundary differs
from the baked NeLisp image. Instruction counts drive the decision.
Wall clock confirmation uses separate runs without Callgrind.

| Workload | Pinned Ir | r178 profile Ir | GNU 31.1 Ir | r178 / GNU |
| --- | ---: | ---: | ---: | ---: |
| org300 | 1,666,131,257 | 6,155,280,306 | 498,042,831 | 12.36× |
| tpedit | 34,931,800 | 34,940,401 | 2,234,295 | 15.64× |
| flel | 1,564,286,256 | 1,564,335,466 | 267,422,442 | 5.85× |
| valrep-init | 4,797,947,174 | 4,820,046,427 | 363,214,430 | 13.27× |

The fresh Org control is 3.69× the published r178 row. A separate
whole-process N=1 minus N=0 pair gave 6,004,707,721 Ir, confirming the
large difference against the published row. This checkout loaded `vendor/emacs-lisp/org/org.el` from source. The historical number
does not authenticate the same Org loading and tier configuration, so
interpret the view costs as shares of this rebuilt control. The typing
and font-lock rows are within +0.03% of their pinned Ir. An isolated rerun
with the toolchain's GNU 31.1 Org bytecode on the load path measured
1,670,942,258 Ir, 0.289% above the historical 1,666,131,257.
The source files match the vendored Org sources byte for byte.
In that bytecode cohort, `nl_word_data` was called 127,731 times
and consumed 11,745,156 self Ir (0.703%). `nl_ct_tag_eq_w` was called
68,148 times and consumed 1,226,052 self Ir (0.073%). The vendor
checkout was kept verbatim.

The shared self-gate measured the new init row twice at 4,797,948,427 and
4,797,945,922 net instructions. The pinned integer median is
4,797,947,174. The context and instruction-address profile used a
separate process environment, so its own measured total is the
denominator for init attribution. The profile build is the untouched
dynamic x86-64 r178 reader (SHA-256
`3e6d1f4b26bc31747c33634d96bf7b05140437d8534c818ffcbb36a4413f8c40`).

Median fresh-process wall times (seconds, three runs without Callgrind)
include startup and fixture preparation. They confirm the direction of
the cross-engine costs. Ir uses the subtracted runs or marked windows
above.

| Workload | r178 wall s | GNU 31.1 wall s |
| --- | ---: | ---: |
| org300 | 11.331 | 0.405 |
| tpedit | 0.387 | 0.044 |
| flel | 1.625 | 0.081 |
| valrep-init | 5.232 | 0.114 |

### View work and allocations

The table adds disjoint self Ir from selected materializers, copies and
view-specific arms to the allocator edge Ir at the audited 32-byte
call sites. The allocator's inclusive edge includes its normal chunk
allocation work. The allocator edge is measured independently of the ordinary
word-result store in the high-level caller. This cohort excludes
unclassified and inlined sites. Some counted instructions still have a
replacement cost, particularly destination stores and object construction.
Treat the cohort as an upper bound on removal of the counted work, with
unmeasured sites outside that bound.

| Workload | r158 premise | Selected copy/bridge/arm self Ir | Audited 32 B allocations | Allocator edge Ir | Sum as % of profile | Other literal-32 edge Ir |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| org300 | 1.9% | 97,921,348 | 244,165 | 25,881,490 | 2.011% | 12,261,974 |
| tpedit | 1.8% | 101,000 | 800 | 84,800 | 0.532% | 0 |
| flel | 1.4% | 6,652,327 | 64,751 | 6,863,606 | 0.864% | 1,039,860 |
| valrep-init | — | 24,989,254 | 560,610 | 59,424,660 | 1.751% | 23,410,100 |

The self-Ir cohort uses `nl_sexp_clone_into`, `nl_vci_copy32`, `wf_copy32`, `nl_sym_view_into`, `nl_val_load`, `nl_val_clone_legacy`, `nl_abi_word_to_rc`, `wf_word_store_out`, the aligned arm of
`nl_val_clone_into`, and the scratch arm of
`nl_ct_tag_eq_w`. The verified allocator owners are `m5_fx_word_ptr`, `nelisp_frame_local_prepend_fresh`, `nelisp_reader_p_wrap_w`, `nl_alloc_symbol_named_w`, `nl_buf_delegate`, `nl_cons_car_ptr`, `nl_cons_cdr_ptr`, `nl_ct_tag_eq_w`, `nl_record_slot_ptr`, `nl_vector_slot_ptr`, `wf_mb_kernel`.
Each included allocator site has the literal 32-byte argument and a
source-level view or OUT purpose. For example, the init reader's
`nl_alloc_symbol_named_w` allocates a physical result first and
`nelisp_reader_p_leaf_w` projects it to a symbol object. Its allocation
edge alone ran 254,001 times and consumed 26,924,106 Ir, about 0.56% of the
init profile. The typed symbol object and name table remain necessary.
The 32-byte backing object allocated by `nl_alloc_mut_str_pos` and
other unreviewed 32-byte sites receive no credit. A slot-size constant
cannot establish ownership.

### Remaining adapters and accessors

Each cell is incoming calls / self Ir. Callgrind records call edges
that survived compilation. Inlined owners require the source and
instruction-address walks. Mixed functions retain their full self
count for ranking. Their full self counts do not estimate savings.

| Function or instruction range | Org 300 | Typing | Elisp font-lock | Init |
| --- | ---: | ---: | ---: | ---: |
| `nl_word_data` | 397,795 / 37,866,050 | 1,003 / 97,493 | 141,748 / 12,933,236 | 2,439,502 / 160,122,038 |
| `nl_word_payload` | 82,717 / 1,160,264 | 206 / 2,884 | 47,449 / 664,306 | 96,731 / 1,357,960 |
| `nl_val_tag` | 1,250,425 / 17,787,289 | 810 / 9,364 | 113,706 / 1,418,416 | 637,855 / 8,407,193 |
| `nl_ct_tag_eq_w` | 136,312 / 2,452,360 | 0 / 0 | 923 / 14,768 | 391 / 6,256 |
| `nl_ct_tag_eq` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `nl_alloc_symbol_named_w` | 2 / 1,842 | 0 / 0 | 66 / 59,928 | 254,001 / 75,117,006 |
| `m5_fx_word_ptr` | 386,476 / 9,617,346 | 600 / 19,200 | 82,013 / 2,304,668 | 326,410 / 9,064,175 |
| `nl_sexp_clone_into` | 456,776 / 23,296,529 | 1,400 / 56,200 | 101,288 / 4,174,925 | 279,863 / 11,440,962 |
| `nl_val_clone_into` | 2,519,613 / 78,297,059 | 6,608 / 125,944 | 151,913 / 3,228,767 | 1,061,012 / 26,211,698 |
| `nl_val_clone_legacy` | 881,044 / 26,682,646 | 0 / 0 | 922 / 29,700 | 51,318 / 2,286,144 |
| `nl_val_load` | 3,463 / 55,408 | 200 / 3,200 | 6,240 / 99,840 | 8,435 / 134,960 |
| `nl_sym_view_into` | 104,662 / 8,052,308 | 400 / 30,000 | 21,039 / 1,599,877 | 34,980 / 2,703,047 |
| `wf_word_view` | 19,912 / 413,025 | 0 / 0 | 9,951 / 221,439 | 48,995 / 1,187,027 |
| `wf_word_store_out` | 2,257 / 41,347 | 200 / 3,600 | 8,698 / 174,267 | 2,518 / 49,909 |
| `wf_copy32` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `nl_vci_copy32` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `nl_abi_word_to_rc` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `nl_abi_lookup_to_rc` | 0 / 0 | 0 / 0 | 0 / 0 | 2,809 / 92,697 |
| `nl_cons_car_ptr` | 995,846 / 36,204,839 | 805 / 28,984 | 79,054 / 2,744,089 | 325,041 / 12,187,741 |
| `nl_cons_cdr_ptr` | 247,835 / 10,665,855 | 202 / 6,464 | 6,437 / 272,902 | 34,024 / 1,264,200 |
| `nl_record_slot_ptr` | 375,488 / 11,382,149 | 603 / 18,693 | 30,541 / 946,572 | 163,859 / 4,684,073 |
| `nl_vector_slot_ptr` | 1,074,038 / 27,925,076 | 202 / 5,252 | 22,519 / 585,494 | 203,033 / 5,284,000 |
| `nl_n4_op_view` | 4,892 / 92,948 | 201 / 3,819 | 11,827 / 224,713 | 15,491 / 294,329 |
| `nl_n4_nil_view` | 89 / 1,246 | 0 / 0 | 5,505 / 77,070 | 1,294 / 18,116 |
| `nl_n4_args_view` | 1,254 / 13,816 | 0 / 0 | 7 / 77 | 2,119 / 23,443 |
| `nelisp_eval_call` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `nelisp_eval_call_inner` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `wf_bytecode_w_view` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `wf_bytecode_w_out` | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `nl_val_clone_into` aligned arm | 1,369,817 / 39,793,110 | 200 / 8,000 | 15,877 / 573,718 | 252,150 / 8,374,232 |
| `nl_ct_tag_eq_w` scratch arm | 0 / 0 | 0 / 0 | 0 / 0 | 0 / 0 |
| `nl_word_data` view-only instructions | — / 810,239 | — / 2,000 | — / 991,693 | — / 25,510,635 |

Largest incoming edges to `nl_word_data` and `nl_sexp_clone_into` for
each profile identify where to run a follow-up copy or decode experiment.

| Workload | `nl_word_data` caller and calls | `nl_sexp_clone_into` caller and calls |
| --- | --- | --- |
| org300 | `nelisp_frame_bind` 125,797, `nl_n4_apply_raw_w` 71,593, `nl_env_pop_frame` 65,218 | `m5_fx_word_ptr` 132,174, `nl_cons_cdr_ptr` 100,368, `nl_pc_bind_one` 78,030 |
| tpedit | `nl_n4_apply_raw_w` 401, `wf_bytecode_varbind` 400, `nl_env_pop_frame` 201 | `m5_fx_word_ptr` 600, `wf_bytecode_varbind` 400, `nl_val_load` 200 |
| flel | `nl_n4_apply_raw_w` 71,585, `wf_bytecode_varbind` 17,388, `nl_apply_builtin_w` 15,601 | `m5_fx_word_ptr` 55,332, `wf_bytecode_varbind` 17,388, `nl_sb_bind` 11,226 |
| valrep-init | `nelisp_reader_dispatch` 704,170, `nelisp_reader_lex_one` 659,139, `nelisp_reader_lex_atom_finalize_span` 289,446 | `m5_fx_word_ptr` 169,596, `nl_cons_car_ptr` 18,076, `wf_vl_gen` 13,841 |

`nl_word_data` consumes 0.615% of Org, 0.279%
of typing, 0.827% of font-lock and 3.322%
of init. Its selected view-only instructions account for
0.013%, 0.006%, 0.063%
and 0.529% respectively.
`nl_ct_tag_eq_w` itself accounts for 0.040% of Org against the
historical 0.44%. Its direct equality remains; the separate scratch-arm
entries and allocator edges measure the conversion opportunity.

The x86-64 profile uses Callgrind 3.24.0 with instruction positions and
one caller of context. Function totals merge contexts, sum self Ir and
receive call counts from incoming edges. The address walk subtracts
N=0 instruction costs before summing selected arms. The build's
`nl_val_clone_into` aligned arm runs from symbol offset +0x3d through
+0x40a. The catch scratch arm is +0x5d through +0xbb. In
`nl_word_data`, the view-only ranges are +0xae through +0xea, +0x13a
through +0x13d, +0x18f through +0x192, and +0x278 through +0x280.
Ignore outgoing edge counters when adding self Ir. The allocator
audit looked at the encoded size argument of call sites targeting
`nl_alloc_bytes`. These offsets describe the hashed r178 executable.


`nl_word_data` needs caller and instruction-offset evidence before charging
it to compatibility. Its direct string branch still needs the data
pointer after a tag migration. Symbol-name extraction still needs the name
object and its data. The aligned view path's fields and mixed tests can
disappear when callers stop supplying views. `nl_ct_tag_eq_w` likewise
contains real type classification as well as compatibility handling.
Summing their full self Ir with clone and allocation cost is an optimistic
ceiling. The parent-edge Ir of a copy includes work charged to its
callees, so the parent-edge totals must never be added to per-function
self Ir.

## Memory, image, GC, and compiled code

These bounds describe incremental benefit over the current direct WORD paths.

| Kind | Current payload or field | Saving from the tag change itself |
| --- | --- | --- |
| Immediate fixnum, character, nil, t | 8 B per retained value field | 0 B per field. Nil and t are ordinary symbols at permanent offsets after cutover. |
| Cons | Two 8 B value fields, plus separate allocator metadata | 0 B per direct cons. Retire a separate wrapper only when confirmed live. |
| Direct string | 32 B header plus encoded bytes | 0 B. Backing bytes and text properties remain required. |
| Direct symbol | 48 B object plus the name | 0 B for the object and name. Symbol offsets need a stable base and validated displacement range. |
| Vector and record | 8 B per value element, 8 B vector header, and the record type word where applicable | 0 B for already-word fields. |
| Float and bignum | 16 B direct float, existing bignum header and limbs | 0 B assumed. An 8 B homogeneous float payload would be a separate layout with a ceiling of 8 B per direct float. |
| Other vectorlike kinds, buffers, markers, overlays and tables | Existing headers and backing stores | 0 B assumed outside proven wrapper and physical-field retirements. |
| Retained owned legacy view | 32 B payload, often a further 8 B arena prefix | Up to 40 B per retired allocation, counted once per object. |
| Live inline view or OUT slot | 32 B physical slot | Up to 24 B for each slot replaced by one word. Stack scratch affects high-water usage. Heap scratch affects allocation traffic and only contributes live bytes if retained. |

The existing `tools/ai/word-heap-objsize.el` probe, in fresh processes
at 4,000 and 8,000 retained objects, gave these slopes. The NeLisp column
is live arena bytes and the GNU column is the allocated-object accounting
from `garbage-collect`. Neither column is process RSS.

| Retained kind | r178 B/item | GNU 31.1 B/item |
| --- | ---: | ---: |
| cons | 16 | 16 |
| string8 | 56 | 40 |
| symbol | 48 | 48 |
| record1 | 32 | 40 |
| bignum | 24 | 40 |
| float | 16 | 8 |
| marker | 40 | 64 |
| vector-slot | 8 | 8 |

An eight-byte string costs 56 B/item on r178 and 40 on GNU in this
probe. The 16 B difference is a direct-object slope, so the tag change
gets no credit for it. The first step leaves the physical representation
unmodified.

For disjoint counts of retired boxes `B`, 8 B prefixes `H <= B` and
retired physical fields `S`, the payload-plus-prefix bound is
`32B + 8H + 24S` bytes. The same formula applied to objects surviving a
final collection bounds live savings. Applied to allocations over a run it
bounds traffic. Packed image savings apply the formula only to serialized
owners and add the format-dependent change in relocation metadata. Canonical
objects and their value fields have zero payload shrink. A million boxed
allocations can save 40 MB of traffic and contribute zero to final RSS or
image size. The bound does not assign any of r58's 250 MB live RSS gap to
layout. Compare final-GC and peak measures separately, and account for
allocator slack, generation metadata and mapped pages.

The GC stops tracing eliminated boxes and omits up to three slot words
per replaced root when the existing walker actually reads all four.
Referent edges and weak-table processing remain. Fast rejection of
fixnums has a dependency on retiring integer-carried pointer roots
(`nl_gc_pin_imm_word`). No reduction in sweep, card scanning or weak
fixpoint iterations is guaranteed. Meter the mark, conservative scan,
legacy walker, sweep and allocation paths separately on `gcl`, `gct`
and retained init, including forced relocation and callbacks across GC.

The NeLisp comp.el backend can carry a generic Lisp value in a register
or an 8 B spill and use it directly for generic argument/return paths
and root maps. That avoids four-field materialization and the clone from
a shared OUT slot when a value survives a second call. For each such
retained spill, the frame-capacity bound is 24 B. Doc 229's current WORD
edges and raw fixnum/predicate locals already obtain much of that benefit.
Direct word identity checks eliminate a decode only for canonical
classes with that identity rule. Checked arithmetic still needs overflow
and generic fallback, and a name lookup still needs binding/advice guards.
The same-unit, delegated, callback, and foreign entry paths must keep
their respective root/state contracts. GNU's comp.el already lowers to
`Lisp_Object`. Matching its low bits does not remove NeLisp's GNU symbol
table, header, relocation, import, or handler translations.

The r178 dynamic ELF is 44,413,248 B, with 32,147,306 B of `.text`.
The corresponding standalone cold image is 31,869,194 B and the
artifact boot image is 42,159,421 B. Fresh batch and terminal
runtime dumps occupy 88,507,216 B and 88,679,544 B. These are current footprint
measurements against which to meter a later candidate.

For native text the minimum expected saving is zero. A direct inlined
four-word materialization removed with its adapter can remove up to four
loads and four stores at each emitted copy, plus the specific address and
call setup it makes redundant. Some current copies use bulk operations
and some share a thunk, so compute the net from disassembly of matched
generated rows, not eight instructions times the number of dynamic
calls. The transition can grow text where both bridges coexist. Compare
`.text`, generated row bodies, prelink payload, baked images and aggregate
cache bytes separately before and after each stage.

## Steps for Doc 252 stages 5–9

Estimates count additions plus deletions of hand-maintained code and
focused tests. Generated rows and images are build outputs. Each range
after step 1 is **per commit**. Split by the named owner or boundary
before editing. Every pre-activation commit still boots v1, and can be
reverted independently on the v1 release. Exercise both sides of every
new guard with the GNU 31.1 differential corpus and disable each guard
alone to demonstrate a failing case. Count the decline against r178
with the same inputs. It must return before any side effect and may add
at most 300 Ir per call. Before any build, pass the tier precheck and
clear both runtime dumps before harvesting boot providers. Add a pin
for each newly reached hot function, and track every baseline row against
the same-host base at +0.3%. The preparatory commits need byte-identical
output or equivalent matched control evidence.


| Step | Files and changed lines | Proof and rollback | Expected benefit |
| --- | --- | --- | --- |
| 1. Name the classifier's semantic results (5) | `lisp/nelisp-value-layout.el`, `test/par-valrep.*` and harness, under 120 lines. Use the existing kind lookup at emission time. | Compare the generated v1 and isolated Doc 252 forms and the executable text. Run layout ERT, GNU golden and full self-gate. Revert one commit. | None. |
| 2. Name remaining encodings in owner-sized batches (5–9) | `lisp/nelisp-sexp-layout.el`, `lisp/nelisp-cc-val-load.el`, `lisp/nelisp-cc-sexp-clone-into.el`, `lisp/nelisp-heap-accessors.el`, standalone generator sections and the boundary modules below. 120–400 lines each. | Compare emitted forms and bytes, ratchet reviewed literal groups, boot and run all rows. Revert the batch. No extra runtime calls. | None. |
| 3. Retire a measured physical boundary (5) | `lisp/nelisp-cc-val-load.el`, `lisp/nelisp-cc-sexp-clone-into.el`, `lisp/nelisp-cc-rootstack.el`, owner-approved standalone consumers. 150–450 lines per producer/consumer pair. Keep old adapters while other producers use them. | Compare the caller/callee edge and allocations on the four workload rows. Exercise nil, integer zero, alias identity, nested calls, wrong types, throws, rebinding and advice. Revert the pair. | Per-edge self Ir and box attribution only. |
| 4. Prepare typed image fields and admission (6) | `nl_fa_*` and `nl_cold_*` in standalone, `lisp/nelisp-heap-image.el`, `tools/dev/nemacs-runtime-dump.py`, and `scripts/nemacs-runtime-dump-reinit.el`. 180–420 lines per field family, then a separate admission/check batch. Keep existing writers active. | Fresh default and terminal dumps, moved address, malformed edge, stale version, sharing/root identity. Revert reader/writer preparation together for that family. | None until retirement. |
| 5. Prepare native value admission (7) | `lisp/nelisp-native-value-abi.el`, `lisp/nelisp-eln-abi.el`, `lisp/nelisp-eln-objects.el`, emitter, registration and loader modules. 120–420 lines per literal/root/import or callback contract. Coordinate `natcall1`. | Run `nc*` rows, GNU 31.1 profile fixtures, adverse loads and unwind, pin census. Keep the old default and revert that boundary. | None for version preparation. Credit only retired adapters. |
| 6. Prepare FFI conversion (8) | Standalone FFI dispatcher and `packages/nl-ffi/src`, `packages/nl-libffi/src`. 120–350 lines per scalar/result or retained-reference/callback contract. | Signed/unsigned widths, f64 bits, ownership, GC and callback unwind, rejected arity and type before side effects. Revert the contract batch. | Usually none. C signature marshalling stays. |
| 7. Prove common classifiers and roots (9) | Standalone mark, weak, conservative and relocation walkers, `lisp/nelisp-cc-rootstack.el` and symbol layout/accessor modules after `intern1`. 160–450 lines per root or edge family. Keep the candidate symbol base and decode in isolated tests before enabling them. | Integer-address root, old-to-young stores, ephemerons, moving and pinned symbols, negative offsets, unwind/root lifetime. `gcl`/`gct`, full dump round trips and tier. Revert the family. | None from shared spelling. A future fast immediate reject needs proof that integer-carried addresses are retired. |
| 8. Activate atomically (9) | Standalone/packers, `lisp/nelisp-value-layout.el`, `lisp/nelisp-native-value-abi.el`, loaders and release manifest generation. Target 250–450 wiring lines **after** preparation. If the toggle needs new owner-specific behavior, ship another v1 preparation commit first. | One release set, all four workloads and full gate, stale-artifact rejection before pointer dereference, full GC and rebaked batch/GUI/terminal startup on every enabled platform. Roll back the executable with its matching v1 dumps and cache namespace. | Only the matched post-preparation delta counts as a layout gain. |

Budget the first switched build at roughly **3,660–7,720 changed
lines**, excluding generated outputs and wider adoption. This is an
engineering estimate, with an explicit midpoint review after the first
verified slice. Its activation minimum assumes roughly 70 for logging
and the first slice, 1,200–2,400 across at least six encoding-owner
commits, 450–900 for three physical boundary pairs, 540–1,080 for
image preparation, 360–840 for native admission, 240–700 for FFI,
and 550–1,280 for root/GC and symbol-base preparation. Add 250–450
for activation wiring. These estimates do not count each lexical
candidate as an edit. A reviewed non-value operand can stay as written,
and multiple generated copies can share one source emitter. If a
critical owner batch needs a parallel ABI remake rather than a wrapper
on v1, update the budget and the benefit estimate before proceeding.

Stage 8 is the only atomic layout step. Bump arena format to v6 and the
internal value ABI and cache identity. Invalidate old raw startup/cold
images (`target/nelisp.cold`, bootstrap and runtime cache images,
`build/nemacs-runtime.dump`, `build/nemacs-terminal-runtime.dump`,
GUI/application and saved user snapshots), prelink and native row
products, NeLisp-generated `.eln` and internal `.neln`/`.nelr` artifacts
that embed the old ABI. Recompile from source or supported bytecode.
Restore the interpreted provider before exposing a refused module. Old
GNU `.eln` files keep their GNU producer ABI and are eligible only via
an authenticated compatible bridge. Logical image v0 can keep its schema
where values are reconstructed semantically. Lisp bytecode files are
independent of the internal runtime stack representation.

arm64 and Win64 take the same LP64/W64 value rule from Doc 253 with
their own relocation, stack map, unwind, and foreign-register contracts.
First compare v1 emitted code independently on each backend. Then require
cross-target fixture coverage and real executable/dump round trips,
including forced relocation. Win64 LLP64 and its loader/FFI rules stay
separate from the value width. Hold each target on its matching v1
binary/image/ABI release until that target passes the atomic v2 release
gates. Do not use a v1 image to boot a switched binary on any target.

## Decision

**Do the v1 preparation and one measured boundary experiment. Defer
the atomic layout switch.** The audited cohort is 2.01%
of Org, 0.53% of typing, 0.86% of font-lock,
and 1.75% of init. Residual stores and required
lookups reduce the realizable gain. The tag change on its own saves
zero bytes on each already-direct cons and vector element. Those
numbers do not justify the 3,660–7,720-line switched-build estimate.

With the reader/intern owners, try returning the existing canonical
symbol directly from the hot reader edge on v1, leaving the legacy
export available. The init profile shows 254,001 view allocations and
26.9M Ir on that allocator edge. A private reprofile that removes at
least half of those allocations and at least 0.25% of total init Ir,
with the full +0.3% bound and checked nil/t/uninterned/error cases,
justifies integrating that one boundary. Stop the boundary work if
it misses. Reopen the atomic switch only when independent v1
experiments establish at least 3% removable Ir on two representative
interactive workloads, or an owner-counted reduction of at least
16 MiB in a matched live init or shipped image. The latter requires
actual retired slots and wrappers, rather than allocation traffic.

No direct-call IDs are allocated. Steps in regexp, string internals,
edit primitives, hash tables, calls, image intern tables or native call
paths must be delivered by, or sequenced after, their owners. The
encoding-only classifier change introduces no runtime function, guard,
decline, provider pin, or effect before a decline.

## First preparation result

The step uses the existing emission-time semantic kind lookup in
`nelisp-value-layout-word-kind`. The source ratchet drops eleven
literal result forms. The isolated v1 and Doc 252 profile generator
objects were each byte-identical. The full rebuilt Linux x86-64
executable had the same 32,147,306-byte `.text` as the untouched
control, SHA-256
`bd9f7ca49b6ecfcfb08c01a3bd85b346e4a9591023332ad9c92bd6df5d9b82cb`.
The two embedded build identity fields account for the 89 changed
bytes outside `.text`. The ordinary build-digest check rejects the
old raw dump with the rebuilt binary, so the verification uses a
fresh matching dump. The published encoding and format stay at v1
and arena v5. The three layout ERT cases pass, including the
crossed-profile negative control. The GNU 31.1 differential fixture
covers type and identity, fixnum endpoints, reused call results,
wrong types, nonlocal exit, dynamic and buffer-local state, and
redefinition and advice.
