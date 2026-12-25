# Dump writes and weak-table visits after reinit

The remote lane was still r104 (`af90c0045`) at the start of this
follow-up. I measured the untouched dynamic r104 reader and the first
gc-pause1 reader (`c2249a9e1`) with their separately baked runtime dumps.
Both loaded the original public fixture in a temporary HOME and reported
646 features. The dynamic r104 dump contained 2,036,058 arena blocks.

## Actual stores

I instrumented Valgrind 3.24.0 Lackey outside the checkout. The probe records
guest stores that intersect the serialized arena payload, their instruction
addresses and backtraces, and the post-store words. It logs writes even when
the value agrees with the old contents. A client request starts recording
after `nemacs-runtime-dump-reinit` and labels the three explicit GC
intervals. I mapped destination addresses back to the block starts in the
serialized arena. Counts exclude the short probe setup and post-fixture
shutdown. Bulk storage counts as one physical block, as in the first census.

The tagged column counts a store of a WORD with tag 2, 4 or 6 to a
readable target outside the dump, including typed slabs mapped below the
arena. The broader column includes pointer-looking aligned words to readable
addresses in the external arena. Readable targets identify pointer candidates
and do not independently prove exact Lisp object starts for raw or generic
stores. Encoded immediate integers and the collector's encoded weak-chain
links are excluded. Guest stores instrumented by VEX are measured here.
Kernel writes and stores hidden inside opaque VEX helpers are outside the
probe. This fixture did not need either mechanism to demonstrate bypasses.

| Window, untouched r104 | Guest stores | Distinct blocks, any | Tagged external WORD | Including raw external candidates |
|---|---:|---:|---:|---:|
| Loading the packages | 530,475 | 3,195 | 876 | 894 |
| First GC | 2,576 | 539 | 2 | 2 |
| Second GC | 934 | 469 | 2 | 2 |
| Third GC | 934 | 469 | 2 | 2 |
| Union through third GC, including between calls | | 3,632 | 878 | 896 |

The first gc-pause1 reader reproduced the three package-loading distinct
counts and the three union counts. The active write set is about 0.16% of
the dump's physical blocks during loading. An FX or regexp scratch block
can receive many stores during the same window. The package-loading totals
include 843 symbol blocks, 171 conses, 1,169 vectors, and 943 internal boxes.

| Package-loading store path | Any | Tagged external WORD | Including raw external candidates |
|---|---:|---:|---:|
| setcar, identifiable public path | 0 | 0 | 0 |
| setcdr, identifiable cons setter | 3 | 1 | 1 |
| aset, including VM vector primitive | 15 | 7 | 8 |
| puthash, including resize/reindex under the public call | 297 | 52 | 52 |
| fset / defalias, shared function writer | 416 | 403 | 403 |
| set, explicit value setter | 15 | 9 | 9 |
| put / setplist | 36 | 36 | 36 |
| plist-put | 122 | 70 | 70 |
| nconc, identifiable native path | 0 | 0 | 0 |
| nreverse, identifiable native path | 0 | 0 | 0 |
| sort path, including its callouts | 10 | 1 | 1 |
| Lisp raw ptr-write-u64 into the dump, identifiable builtin | 0 | 0 | 0 |
| Other symbol bindings and value-cell writes | 342 | 179 | 183 |
| Symbol materialization and its tables | 3 | 2 | 2 |
| Other internal hash operations | 314 | 1 | 1 |
| Bytecode and AOT paths without a more specific attribution | 164 | 136 | 136 |
| FX paths without a more specific attribution | 1,817 | 113 | 128 |
| Regexp scratch | 2 | 0 | 0 |
| Other or unresolved guest writers | 93 | 21 | 21 |

The table assigns each store to its most specific identifiable path. A block
can appear in several rows. Lisp `nconc`, `nreverse` and `sort` can go
through shared cons setters or be lowered to bytecode or FX paths. A zero
for an identifiable path does not exclude these callers of a shared store.
The raw trace also shows three nonempty dumped weak tables with runtime
index vectors. Residency of the
table header is insufficient to classify its edges.

## Writer coverage and collector choices

A complete list of writers enforceable through the named primitives is
unavailable. The fixture itself exercises the following bypass families.

- VM/AOT store paths include `wf_bytecode_w_fast_run`,
  `wf_bytecode_w_lean_bind`, `wf_bytecode_w_lean_store`,
  `wf_bytecode_unwind_step`, and `wf_aot_lean_call`. The destructive VM
  operations also have their own `wf_bytecode_nconc2` and
  `wf_bytecode_nreverse_list` paths.
- FX paths include `m5_fx_prepared_rec`, `m5_fx_globals_run`,
  `m5_fx_callout_resolve`, and generated `nc_*` functions. The runtime
  writes to restored cache storage even during nominally read-only calls.
- Symbol creation and dynamic binding go through the symbol mirror,
  `nl_symobj_cell_store`, `nl_ent_set_slow`, and the bind/restore
  routines. Function installation and the direct symbol value stores have
  separate paths. Internal hash array stores include `nl_ht_reindex`,
  general slot cloning, and hash resize publication.
- The collector writes weak-chain metadata and can unlink weak entries
  itself. It must distinguish its transient metadata from Lisp edges.
- Public `ptr-write-*`, atomic and copy operations, and the code reached
  through `ptr-call` can address dump memory without a Lisp setter.
  `syscall-direct` also permits a kernel write into a supplied destination.

The open-ended case includes mapped native code. The system ELN loader and
the in-house native loaders can enter executable code whose complete set
of stores is not represented by a fixed set of Lisp primitives. Root maps
cover roots at safepoints and impose no general write interception.
Instrumenting the ordinary setters, or the existing FX escape watchers,
would leave unobserved writers. That rules out both the permanent-liveness
barrier and a precomputed edge bit that depends on being cleared after every
write. Permanent liveness would also change how otherwise unreachable dump
objects participate in weak tables.

## Weak-table fixed point

I broke at `nl_gc_weak_finish`, its outer-pass entry, and
`nl_gc_weak_visit` in the untouched reader. The three explicit collections
all made four mark passes, then one removal pass. At gc1 the list was:

| Table storage | Tables | Key / value / key-and-value modes | Entries per mark pass | Buckets per pass |
|---|---:|---:|---:|---:|
| Dump | 465 | 462 / 2 / 1 | 23,045 | 216,215 |
| Runtime | 13 | 11 / 1 / 1 | 8 | 276 |

The dump supplies 1,860 of the 1,912 fixed-point table visits and 465 of the
478 removal visits. Of the dumped tables, 433 were nonempty. No table in
this fixture used key-or-value weakness. The first collection pruned 236
dump-backed weak entries before the steady samples.

A collection-local shortcut can use the mark result for each actual
endpoint during the stopped weak pass. An already marked, direct dump
WORD needs no second call to the generic endpoint marker. External or
unmarked endpoints and the removal pass still require their normal
processing. This uses no persistent purity state or assumed write barrier.
