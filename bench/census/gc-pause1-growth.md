# Full-GC growth after public Org commands on r107

NeLisp was built from `8e28d640b36819c2d3b341b7ed07f68ed0c10808` with
`make standalone-reader-dynamic`, then baked with `bake-runtime-dump`
from `mk/emacs-lib.mk`. The reader SHA-256 was
`bfc26e19e5988685cd4ce00f9f54a6e6527e3c8c17d46788503c77b60788adfe`.
The image SHA-256 was
`8b11b635fccb5ea59cd1802503cf1c53984eb177bd6cc2329725d201810efda4`
and its SHA-1 was `b95533fd905317e4a3030c32ab9f09576f7aa6ca`.
The GNU Emacs 31.1 reader was built with native compilation and had SHA-256
`098f63a754c9b92e2b9682793820a1a03d3c71e1ee93dec7bdcd05121fbd6c67`.
This is a cloud reproduction of the short and long cases with a locally
built image and different CPU from the coordinator's premise.

## Workload and pauses

Both readers used a fresh HOME, default TMPDIR and no user configuration.
NeLisp cold-loaded the image and called `nemacs-runtime-dump-reinit`.
GNU started with `-Q --batch`. The driver required `org`, `org-agenda`,
`org-element` and `calendar`, then called GC three times to measure and
warm the short case. It visited a generated UTF-8 Org file containing 48
headings, property drawers, lists and Japanese prose. Over 320 iterations
it cycled through the headings, switched a topic label between `cold`
and `warm` using regexp replacement, searched for `\\cj+`, and parsed the
buffer with `org-element-parse-buffer`. It checked each search and parse.
The driver discarded each parse result and left the edited buffer and its
ordinary undo list live for the next three explicit collections.

The workload used each reader's stock GC settings, including automatic
collections. The first collection after edits is the long-pause control.
The second and third measure the surviving live heap after that sweep.

| Median of three alternating CPU 4 pairs, wall ms | Short GC 1 | Short GC 2 | After edits GC 0 | After edits GC 1 | After edits GC 2 |
|---|---:|---:|---:|---:|---:|
| NeLisp | 165.8 | 200.1 | 1,699.7 | 203.3 | 291.5 |
| GNU | 18.6 | 18.4 | 61.5 | 39.3 | 39.0 |

The first NeLisp collection after edits ranged from 1,100.5 to 1,988.6 ms.
GNU ranged from 61.3 to 76.1 ms. The medians differ by 27.6×.

NeLisp also made three automatic collections while editing. In the first
untraced run, consecutive `gc-elapsed` readings with exactly one collection
between them differed by 931.3 ms and 1,200.1 ms. In a separate phase trace
on CPU 2, automatic collections elapsed in 959.0, 813.0 and 1,204.0 ms.
The explicit collection immediately after the workload took 1,110.6 ms
of process CPU time. These observed pauses came from the public workload.
The coordinator's command-suite runs use a separate workload.

## Public collection results

Snapshots show the second collection after the requires and the first
one after edits. NeLisp's public units are logical counts and widths.
Its symbol count includes name identities, and its float, interval and
buffer rows report zero. GNU's returned counts exclude pdumper objects.
Each row retains the returned width, live and optional free fields.

NeLisp, short heap

```lisp
((conses 16 76033 0) (symbols 32 57840 0) (strings 32 25943 0)
 (string-bytes 1 792424) (vectors 32 18530) (vector-slots 8 185177 0)
 (floats 0 0 0) (intervals 0 0 0) (buffers 0 0))
```

NeLisp, first collection after edits

```lisp
((conses 16 117566 0) (symbols 32 60259 0) (strings 32 34036 0)
 (string-bytes 1 1102689) (vectors 32 25439) (vector-slots 8 396026 0)
 (floats 0 0 0) (intervals 0 0 0) (buffers 0 0))
```

GNU, short heap

```lisp
((conses 16 78835 22033) (symbols 48 9938 0) (strings 32 28685 889)
 (string-bytes 1 822582) (vectors 16 13802) (vector-slots 8 134643 5117)
 (floats 8 87 11) (intervals 56 46 0) (buffers 984 4))
```

GNU, first collection after edits

```lisp
((conses 16 191607 516164) (symbols 48 21816 8) (strings 32 68049 15000)
 (string-bytes 1 1859201) (vectors 16 39283) (vector-slots 8 942563 56711)
 (floats 8 295 13) (intervals 56 62 42) (buffers 984 6))
```

## Physical heap at sweep entry

I read the stopped NeLisp process's arena header chains, dump start and
mark bitmaps, and typed-block mark bits. The byte counts include typed
cell width, string headers and aligned data records, and headers of
arena objects. The aggregate arena rows include storage that has no
separate Lisp object kind. Arena span and typed storage are disjoint.

| Storage on NeLisp | Short count | Short bytes | After edits count | After edits bytes |
|---|---:|---:|---:|---:|
| Live runtime conses | 76,033 | 1,216,528 | 117,566 | 1,881,056 |
| Live runtime symbol cells | 6,596 | 316,608 | 7,820 | 375,360 |
| Live runtime float cells | 79 | 1,264 | 98 | 1,568 |
| Live runtime string headers and data | 25,943 | 1,951,368 | 34,036 | 2,625,664 |
| Marked or pinned mutable arena blocks | 20,182 | 3,123,832 | 27,587 | 6,756,344 |
| Unmarked blocks outside the boot map | 6,798 | 174,464 | 11,616,417 | 439,042,016 |
| Already free arena blocks | 12,429 | 35,480,248 | 7 | 10,691,368 |
| Boot arena span | 1,681,458 starts | 100,450,768 | 1,681,458 starts | 100,450,768 |
| Full arena span including boot | 1 chunk | 139,229,296 | 6 chunks | 556,940,496 |
| Allocated cons slots before sweep | 532,488 | 8,519,808 | 10,974,626 | 175,594,016 |

The boot spans carried 1,678,249 and 1,677,908 marked starts respectively.
Dump strings are permanent and untraced. The typed sweeper saw about 21
times as many cons slots after edits. Around 1.1% of those slots held live
conses. Pre-collection process RSS was 182.4 and 770.6 MiB for NeLisp in
the phase trace, and 23.3 and 68.5 MiB for GNU in a separate debugger run.
RSS covers heap and non-heap mappings. In that GNU run the pdumper
contained 212,158 and 212,052 marked hot starts. GNU's portable-dump file
was 12,972,008 bytes.

## Phase split and growth

I bracketed the index, weak phase, and sweep at their native function
boundaries and read the child process CPU clock. This trace did no heap
snapshotting. Strong marking between the index and the weak phase
interleaves root enumeration and transitive marking. A separate replay
sampled PCs during that span at shuffled submillisecond intervals. I
classified samples by the nearest recognized marker or root frame, using
saved object arguments and boot bounds for shared marker bodies. There
were 271 short and 419 long samples. The subdivision below apportions the
measured strong-marker CPU time by those counts. The traced wall pause
with snapshot or sampling stops is unsuitable for a wall comparison.

| NeLisp phase, CPU ms | Short GC 1 | After edits GC 0 | Source on r107 |
|---|---:|---:|---|
| Exact start index | 3.3 | 389.7 | `scripts/nelisp-standalone-build.el:9571` |
| Root enumeration, estimated | 6.0 | 28.5 | `scripts/nelisp-standalone-build.el:13505` |
| Dump marking, estimated | 114.6 | 154.1 | `scripts/nelisp-standalone-build.el:9800`, `:10274` |
| Dynamic marking, estimated | 26.1 | 60.5 | `scripts/nelisp-standalone-build.el:9855`, `:9886` |
| Unclassified strong marking | 0.5 | 0.6 | |
| Weak tables, ephemerons and their tracing | 14.8 | 67.9 | `scripts/nelisp-standalone-build.el:10243` |
| Sweep, including conses at 3.2 and 215.5 ms | 12.5 | 409.3 | `scripts/nelisp-standalone-build.el:5578`, `:11573` |
| Finalizers and compaction | 0.0 | 0.0 | `packages/emacs-lib-core/src/emacs-cc-alloc-1.el:29`, `scripts/nelisp-standalone-build.el:13505` |
| **Total** | **177.8** | **1,110.6** | Includes the index cleanup between weak processing and sweep. |

Index construction and sweep explain about 84% of the increase in the
paired trace. The dynamic arena grew about 418 MB, and 439 MB of unmarked
arena blocks were waiting for this sweep. The previously collected heap
needed only 6.8 ms of index work and 20.9 ms of sweeping on its next
collection. The buffer held 641 undo entries versus GNU's 642. Dump
marks were nearly constant and retained conses grew by about 42,000.
Those observations point to the amount of dead allocation between
collections as the cause of the long pause.

The plain mutable-arena sweep writes a free header in each dead block and
rewrites the leading header for each extension of a free run
(`scripts/nelisp-standalone-build.el:11456`). The typed cons sweep also
writes free-list links and dead sentinels into every cell of blocks it
subsequently returns wholesale (`:5578`). These are opportunities to make
the sweep do less work without changing the root set, allocation trigger,
weak reachability or memory reclaimed. Rebuilding the dynamic start index
remains a separate cost. The existing cold graph is already a large share
of the short pause.

## Frozen regions and remembered image objects

The isolated `gcl` window on untouched r107 took 1,835,244,271 Ir. The
largest native self counts were 539,298,410 in the mutable-arena sweep,
483,655,383 in start-index preparation and its boot-chunk fill, and
247,130,899 in the typed cons sweep. That orders the work on the long
case. The short and post-sweep collections still spend much of their time
in the dumped graph.

Romacs at `54196e41612647cecafc649d542969bf5eb39494` distinguishes two
cases. Its executable image is region 0 of a region-relative value space.
The marker recognizes that tag and skips the body's pages. A nonzero
frozen region roots its resolved symbols once when reached. The region
constructor validates a closed graph, and the writable accessors reject
frozen values with the read-only error. The `PROT_NONE` tests check that
GC can run with protected pages and never touch their bodies.
[Region representation](https://github.com/romacs-org/romacs/blob/54196e41612647cecafc649d542969bf5eb39494/crates/romacs-vm/src/frozen.rs#L1-L38)
[Marking](https://github.com/romacs-org/romacs/blob/54196e41612647cecafc649d542969bf5eb39494/crates/romacs-vm/src/gc.rs#L2231-L2253)
[Page-access check](https://github.com/romacs-org/romacs/blob/54196e41612647cecafc649d542969bf5eb39494/crates/romacs-vm/src/gc_mark.rs#L865-L876)

Romacs also treats its restored, writable world image as a permanent
generation. Its VM-owned tables record stores and supply remembered
objects to every full collection. They have additional roots for lexical
cells and symbols and account separately for shared storage such as
buffer text and char-table nodes. Weak tables themselves are remembered.
Romacs considers executable-image weak endpoints always live.
[Writable image roots](https://github.com/romacs-org/romacs/blob/54196e41612647cecafc649d542969bf5eb39494/crates/romacs-vm/src/gc_image.rs#L36-L88)
[Weak endpoint rule](https://github.com/romacs-org/romacs/blob/54196e41612647cecafc649d542969bf5eb39494/crates/romacs-vm/src/gc.rs#L988-L1003)

For NeLisp, a whole-image switch needs both complete store coverage and
exact current reachability for weak endpoints. The writer census found
supported `ptr-write-*`, `ptr-call`, kernel copy-to-user via
`syscall-direct` and loaded native routes outside a setter's control.
Page protection alone changes the effect of these stores, including
kernel writes. The soft-dirty experiment also showed why remembered
sources must remain live across collections with no intervening write.
It counted 19,792 collectible dump keys in weak-key tables. A complete
store barrier would recover outgoing runtime edges and still need a way
to decide which of those keys the current strong graph reaches.
[Writer census](gc-pause1-followup1.md)
[Two-collection and weak-key controls](gc-pause1-soft-dirty.md)

The closed-region design is applicable to a separately proven private,
immutable payload, with references routed through traced external cells.
Eligibility must account for aliases, writable backing stores, exposure
to Lisp and collectible weak keys. Arbitrary mutable dump objects still
need the full trace under the current pointer contract. A future card
scheme needs a barrier enforced for every supported writer, remembered
edges that survive repeated GCs, and an exact weak-key reachability path.
The raw-cons/vector/symbol two-GC tests, dropping a dump weak key and a
forked child are concrete admission checks. The 154 ms image estimate is
material, and removing it alone would leave about 957 ms in the traced
long collection. The growth work starts with the dynamic sweep.
