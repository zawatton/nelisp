# G0 follow-up · per-type GC cost and native pressure

The stock r56 reader, stock dump and GNU 31.1 are the same artifacts as in
the [G0 report](report.md). Three fresh processes per type, runtime and
retention arm alternated order on CPU 2. Each warms the GC twice before
allocating its population. The second warm sweep is the within-process
baseline. The live and dead arms have identical root-vector sizes. They
differ in whether the vector points to the population. A cons measurement
counts each cell in four-cell lists. The user-facing unit for the other
rows is one string, vector, record, four-entry hash table, uninterned symbol
with a plist, unattached marker, or detached overlay.

Mark is the post-index interval through the start of sweep in NeLisp and
the entry-through-first-sweep interval in GNU. Sweep ends just before
elapsed-time publication in NeLisp and at dump mark-bit reset in GNU.
Mark slopes use the live arm and sweep slopes use the dead arm. The byte
denominator is incremental retained heap bytes in the live arm, including
reachable child storage where the allocator counts it. GNU's public heap
census omits some external storage, including hash arrays. A hash-table
MiB comparison is therefore a comparison of the two accounted sizes.
Signed rates near or below zero indicate noise at the scale tested. The
raw paired deltas are in [type-rates.csv](type-rates.csv).

| Type | Runtime | B/object | Mark ns/object | Sweep ns/object | Mark ms/MiB | Sweep ms/MiB |
|---|---|---:|---:|---:|---:|---:|
| cons | nelisp | 16.0 | 23.9 | 7.7 | 1.57 | 0.51 |
| cons | gnu | 16.0 | 6.5 | 3.4 | 0.42 | 0.22 |
| string16 | nelisp | 64.0 | 333.9 | 57.6 | 5.47 | 0.94 |
| string16 | gnu | 48.0 | 0.2 | 21.6 | 0.00 | 0.47 |
| string128 | nelisp | 176.0 | 422.2 | 198.4 | 2.52 | 1.18 |
| string128 | gnu | 160.0 | 2.9 | 44.6 | 0.02 | 0.29 |
| string2048 | nelisp | 2096.0 | 366.1 | 3914.9 | 0.18 | 1.96 |
| string2048 | gnu | 2080.0 | 31.7 | 109.2 | 0.02 | 0.06 |
| vector8 | nelisp | 80.0 | 72.0 | 16.8 | 0.94 | 0.22 |
| vector8 | gnu | 88.0 | 28.4 | 20.9 | 0.34 | 0.25 |
| vector64 | nelisp | 528.0 | 213.9 | 17.9 | 0.42 | 0.04 |
| vector64 | gnu | 536.0 | 270.7 | 103.5 | 0.53 | 0.20 |
| record | nelisp | 128.0 | 214.4 | 75.4 | 1.76 | 0.62 |
| record | gnu | 96.0 | 32.8 | 23.8 | 0.36 | 0.26 |
| hash | nelisp | 464.0 | 616.6 | 197.6 | 1.39 | 0.45 |
| hash | gnu | 88.0 | 55.3 | 84.1 | 0.66 | 1.00 |
| symbol | nelisp | 80.0 | 202.8 | 74.0 | 2.66 | 0.97 |
| symbol | gnu | 80.0 | 26.7 | 20.3 | 0.35 | 0.27 |
| marker | nelisp | 80.0 | 108.4 | 0.4 | 1.42 | 0.01 |
| marker | gnu | 64.0 | -1.3 | 14.9 | -0.02 | 0.24 |
| overlay | nelisp | 328.3 | 675.1 | 299.6 | 2.16 | 0.96 |
| overlay | gnu | 48.0 | -26.7 | 23.3 | -0.58 | 0.51 |

The short-list result supports the user's long-list observation. The
NeLisp/GNU mark slope was 23.9/6.5 ns per cons and the sweep slope was
7.7/3.4 ns per dead cons. Large vectors with immediate slots were a
different case. NeLisp was competitive on the vector64 mark slope and
had a cheaper sweep for this fixed shape. The table, symbol/plist, small
record and especially string rows offer additional opportunities.
The large-string sweep delta includes releasing individual large sdata
mappings. Its cost cannot be represented by the cons sweep rate.

## Image floor and Callgrind

The floor census marked 2.219 million image starts. Multiplying by the
23.9 ns short-list rate gives **53 ms**, or **62 ms** at the user's
28 ns long-list rate. This is the same order as the user's 66–86 ms floor.
The image contains strings, symbols, vectors and internal blocks with a
different cost mix. This calculation does not predict the full pause,
including index setup and other roots.

GNU also traces its reachable **hot** dumped objects. The warmed GNU
collection registered **212,443** calls to
`pdumper_set_marked_impl` in Callgrind, including calls from
`process_mark_stack`. GNU marks hot dump objects in a bitmap, always
treats cold pointer-free objects such as dumped bool vectors as live,
and clears the bitmap after sweep. Its dump objects are not ordinarily
freed. The claim that GNU reaches its low floor by skipping all dumped
objects does not match GNU 31.1 source or this call graph.

Callgrind 3.24.0 recorded user-space instructions over the measured
collection. The NeLisp capture uses start/stop client requests outside the
actual GC. Callgrind reported raw text addresses for the static reader,
which were resolved against that binary's preceding text symbols with
`nm -n`. Synthetic call sites labelled with a recursion suffix were
combined by address. The cons-live capture registered 758.3 million Ir.
The leading self costs were about 245.8 M for the image cons walker,
88.3 M for the arena/typed cons walker, 58.5 M for typed registry lookup,
50.6 M for tagged word dispatch, 45.2 M for image vectorlike marking,
and 41.1 M for probing the integer-address pin path. Registry lookup is
also called outside the cons walker. Image costs recur in the dead arm.

- In vector64-live, vectorlike mark cost 113.7 M Ir and the integer
  address pin path cost 105.9 M Ir. The latter is soundness-critical for
  raw allocations named by Lisp integers, but a small integer cannot
  name any mapped object the path accepts.
- In hash-live, exact-start checks took 30.2 M Ir and block marking
  22.7 M Ir. Word dispatch took 59.1 M Ir. The synthetic table has
  immediate keys and values, yet its backing graph needs arena checks.
- In string128-live the string-word mark path took 34.9 M self Ir.
  A heap string puts its mark in its length word and may own an
  interval tree. Compacting and unregistering string storage is
  separate from marking. OS work cannot be inferred from Callgrind Ir.
- In cons-dead, the cons sweep used 19.0 M self Ir, compared with about
  1.2 M in the large-string-dead sample. The dead-cons loop tests the
  mark word, writes dead markers and rebuilds each free link. In the
  arena, coalescing and relinking are inlined into the header walk.
  For 3 GiB of dead vectors the G0 wall trace separated the dominant
  page-discard calls and showed that only 146 minor faults landed
  during sweep. Some costs attributed to large dead heaps belong to
  the start index and to returning pages, even with no large live graph.

## Optimization order

1. **Shorten image cons and common word marking.** Reduce repeated range
   and bitmap loads and avoid a native pin call for immediate words
   that cannot encode a candidate pointer. The top two image-cons
   profile blocks were about 32% of cons-live Ir, and the immediate pin
   helper another 5%. These are ceilings on affected instructions,
   rather than predicted savings. Avoiding the pin call on small
   immediate-dense vectors targets up to roughly 106 M Ir in that
   sample, before counting any added branch.
2. **Reduce typed cons mark and sweep overhead.** Within a verified
   cons block, successive CDR cells can reuse the block class. A
   four-cell list has at most three successive cells after each first
   lookup. Each dead cell currently pays a position-to-bit shift,
   address computation, and two writes. Walking the bitmap and cell
   pointer in lockstep can remove part of that overhead. Empty-block
   release and mixed live/dead behavior still need the same invariants.
3. **Reduce general header/index checks and string-pool sweep work.**
   Removing duplicate image tests and header reads can help records
   and tables. Leave validation in place for raw and conservative
   edges. For large strings, measure batching or deferring mapping
   teardown separately from small sdata compaction.
4. **Defer heavyweight discard and sweeping when pause, rather than
   throughput or RSS, is the goal.** At 4 GiB of mostly dead vectors,
   the 3 GiB trace's discard rate extrapolates to about 0.16 seconds
   that could be shifted off the critical path. Sweeping the rest of
   the header stream removes a smaller part for this shape. With
   live-dense heaps, incrementally marking the graph has more leverage.
   Page returns improve RSS; synchronous returns consume pause time.
5. **Re-measure before the image-region project.** The two-second GUI
   freeze is much larger than the 66–86 ms local floor. The supplied
   first idle collection and 0.49 s immediate follow-up differ by
   about 1.5 s with about 2.4 GiB of accumulated garbage. This is an
   inferred composite cost, including indexing, sweeping and page
   release. It is not an isolated sweep measurement.

## Pause options for a 4 GiB garbage-heavy heap

For the synthetic mostly-dead-vector shape, extrapolating the 504 ms
detailed 3 GiB trace by another 190 ms gives a rough 690 ms full pause
at 4 GiB. Scaling the timed sweep subphases by 4/3 gives the following
ranking by the pause remaining. These are optimistic bounds for that
shape. Every option still needs to account for indexing, marking,
postponed work, and a reserve for allocation between slices.

| Change in order of pause reduction | Estimated remaining pause at 4 GiB |
|---|---:|
| Slice or defer the entire sweep, including discard | About 490 ms before scheduling and mutator-assist overhead |
| Defer empty-page return, keeping sweep synchronous | About 540 ms if discard moves off the GC critical path |
| Reduce per-object sweep and free linking, retaining synchronous page return | At least about 640 ms even if the rest of measured sweep work were eliminated |
| Keep synchronous page return and current sweep | About 690 ms. Returning pages reduces RSS and consumes pause time |

An image region only removes its own reachable traversal and associated
index work. In the supplied GUI event the 66–86 ms floor caps that saving
at about 4% of the 2 s pause. In a live-dense shape, faster marking or
slicing the mark has greater leverage than the dead-vector ranking.
The GUI's private object mix and page-residency history are unknown, so
these synthetic timings cannot predict its 4 GiB pause.

## Internal trigger and hook

The native polling candidates are bytecode and interpreter loop safepoints
and top-level form boundaries. In ordinary policy mode their common
`nl_gc_policy_poll` checks a spent poll budget, then tests logical debt
**or** virtual memory pressure. On Linux x86-64 the pressure value is
the first field of `/proc/self/statm` times 4096. When procfs is unavailable,
the fallback adds 2 GiB to reserved arenas, mapped typed groups and a
string-storage estimate. Boot and every successful sweep set the next
pressure limit to `max(6 GiB, observed usage + 128 MiB)`. Thus an ordinary
maximal Lisp consing threshold suppresses the logical-debt arm and leaves
the independent pressure arm enabled to reclaim space before a process
hits its virtual-memory limit.

The synthetic [pressure probe](pressure.el) produced zero automatic
collections with 384 MiB of allocated string payload and no artificial
reservation. A second run reserved 6 GiB of untouched address space and
triggered three automatic collections without calling `garbage-collect`.
The first crossed the 6 GiB guard at 7,979,294,720 virtual bytes while
logical debt was only 8,459,312 bytes against a 2,305,843,009,213,693,951
byte logical limit. Later collections crossed rearmed limits of
8,119,107,584 and 8,256,339,968 bytes. An RSS reading above 3 GiB cannot
identify the exact native caller in the private GUI recording.
This is a reproduced native trigger consistent with the advice bypass
and the 8 GiB address-space cap. The aggregate event remains unattributed.
The supplied session observed about 0.88 GiB of RSS growth over its 90
redisplays, followed by about 1.7 GiB reclaimed.

On stock r56 the explicit hook probe increments its callback counter
once in GNU and zero times in NeLisp. The native collector does not
dispatch `post-gc-hook`. The application image merely defines the
variable. Automatic hook execution needs a rooted Lisp re-entry point
after collection, on the main thread, with recursion and error handling
consistent with GNU. This is distinct from the speed qualification.

## Image-verification handoff (I0, deferred)

The owner parked I1 and I2. A park barrier supplies a consistent view
of the heap and does not track earlier mutations. Excluding image
traversal would therefore need remembered owners or precise dirty cards
and a full-trace verification pass. Dirty pages alone are insufficient
unless the scan maps every dirty slot to its owning live object,
including indirect storage. The existing `nelisp-gc-verify-card-table`
oracle checks the right invariant on modeled region objects. It does
not enumerate standalone tagged-word stores or native image rows.

The audit would need to cover symbol value/function/plist and dynamic
binding restoration, cons setters, vector/record/char-table slots, hash
key/value arrays and rehash publication, buffer-local bindings, text
intervals, overlays, and native/inlined/raw slot writes that implement
those operations. Table weakness must stay weak: scanning a dirty hash
table as a bundle of strong roots would retain wrong endpoints. A full
oracle must independently process weak fixed points and finalizer
eligibility before comparing young reachability. Occupied image objects
would remain nonreclaimable. Per-collection costs would scale with
remembered owners, dirty-card expansion and reachable mutable objects.
Binary size and unsafe inventory impact remain unmeasured until concrete
barrier insertion sites are audited. The current box layouts are fixed
for the mark/sweep phase.

The [mark/sweep candidate report](mark-sweep-candidate.md) records the
follow-up measurements and test results.

## Replay

Compile `types.el` with GNU 31.1 and set `G0_TYPES_ELC` to the resulting
file. Set `G0_TYPE`, `G0_COUNT` and `G0_KEEP` (1 for live, 0 for dead).
Run `types.sh nelisp trace PREFIX` or `types.sh gnu trace PREFIX` in
the repository root. Use three repetitions for `type-summary.py`.
For Callgrind install or extract Valgrind and build the client request:

```sh
cc -c -O2 -fno-pie -fno-stack-protector -fno-asynchronous-unwind-tables \
    bench/gc-measure1/callgrind.c -o /tmp/g0-callgrind.o
objcopy --only-section=.text -O binary /tmp/g0-callgrind.o /tmp/g0-callgrind.bin
G0_CALLGRIND_PAYLOAD=/tmp/g0-callgrind.bin bench/gc-measure1/types.sh nelisp callgrind /tmp/g0-cg
```
