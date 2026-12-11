# Reclaiming short-lived arena allocations

## Baseline after r108

The r107 growth census found 11.6 million unmarked arena blocks occupying
439 MB. The coordinator's r108 `gcl` window measures about 544.0 million
instructions after the regexp improvements, down from 1,911.3 million.
The previous lane head raised that r108 window to about 550.5 million
instructions (+1.21%). The window starts after the edit loop and excludes
any automatic collections during it. [r107 growth census](gc-pause1-growth.md)

In the cloud replay using the same 320 edits, 48 headings and stock
collection policy, untouched r108 still had automatic collections during
the workload. Immediately before the first explicit sweep after the
edits, the arena had 11,162,215 unmarked dynamic blocks (418,590,592 bytes)
and 29,524 marked or pinned dynamic blocks (7,127,808 bytes). The typed
cons sweep covered 10,842,054 slots, of which 122,323 (1.13%) were live.
The dump had 1,683,699 arena starts, of which 1,679,237 were marked. The
phase replay reports CPU time because the census itself stops the process
to read its heap.

The cloud r108 control's actual gate window was 1,844,977,092 Ir. The
exact-start index used 480,895,247 Ir (26.1%), arena sweep routines used
537,976,998 Ir (29.2%), and the typed cons sweep used 253,328,751 Ir
(13.7%). The image cons and image vectorlike marking routines together
used 210,244,047 self Ir (11.4%). These costs favor reducing the sweep
while preserving exact image reachability for weak keys and mutable owners.

The bounced build took 1,262,529,909 Ir in that larger cloud window. The
exact-start index alone added 30,658,276 Ir. The arena sweep and typed
cons sweep fell by 418,638,456 and 214,464,836 Ir, respectively, with
8,414,832 Ir in sparse-sweep bookkeeping. The dead spans were large
enough to repay the extra index work in that run.

On the smaller heap after the same four requires and three warm-up
collections, the full-GC window rose from 445,702,764 to 446,223,009
instructions with the bounced head. Self instructions in
`nl_gc_sparse_note` account for 506,425 instructions on that path even
though the sparse sweep needs three arena chunks and this heap has one.
The index cost was effectively flat. The arena sweep added 158,955
instructions and the typed cons sweep including its new empty-block probe
added 17,407. The counter functions took 323 instructions in both runs.

A separate diagnostic stopped after four edits to produce a smaller
post-edit heap. The r108 control, bounced build and tagged-spine
candidate measured 631,099,350, 607,725,162 and 602,329,352 Ir. The
bounced build's survivor hook used 734,325 self Ir, while its arena and
typed cons sweeps together saved 24,112,685 Ir.

## Designs and correctness

A nursery that skips old objects requires a complete old-to-young write
barrier. The runtime permits raw pointer writes, native and foreign calls,
and kernel writes into mutable Lisp-backed memory. The earlier census
counted roughly 4,800 raw stores. A barrier on Lisp setters leaves some
edges invisible, and a moving nursery would also have to repair supported
interior addresses. The weak and ephemeron phases still need current
reachability. Retain the full trace and existing weak processing for this
step. A sparse sweep needs no barrier on mutator stores. Its metadata records
the collector's own marks while the heap is stopped.
[Writer census](gc-pause1-followup1.md)

The previous lane head counted allocated headers in growth chunks during
exact-start validation and recorded survivors in a second bitmap. That
bitmap needed precise marks and all conservative pin paths, including raw
integer addresses and recorded native slots. After weak tracing the sweep
linked gaps between survivors in address order. The prototype kept the
existing size classes, free-list order, live-byte and dead-block counters
and interior page discard. Its metadata was local to one stopped-heap
collection in growth chunks. The boot prefix, checked paths and small
heaps used the existing sweep.

The lane removed that prototype on r108. In the smaller cloud replay this
recovered 557,398 Ir. Traversing the tagged cdr directly recovered a
further 4,711,205 Ir, 4,684,071 of them in the image cons marker. The tagged
spine uses the existing routines for weak metadata and non-image tails.

Exact-start construction still reads every header. The next design should
reduce visits to dead headers while retaining the small-heap cost. Measure
both the validated `gcl` window and the automatic collections during
typing. Exercise live roots between dead runs, weak keys, raw and
interior pointers, and repeated collection.

## Typing pause and RSS targets

The primary target is the worst automatic GC pause in `MAX-PAUSE`. Bring
it below 100 ms first, then to at most 50 ms for typing criterion 5. Compare
with native GNU Emacs 31.1 on the same CPU. Track command p99 and collection
count alongside the maximum. Keep `gcl` for the cost of a full collection
on the post-edit heap. Neither total instructions nor command p99 can
substitute for the worst pause.

The fixture runs 5,000 `self-insert-command` calls in a font-locked Org
buffer. Each command has an undo boundary and a post-command hook that
refreshes fontification near point and builds temporary strings and lists.
Two setup collections run before timing. Both runtimes keep their default
`gc-cons-threshold` and `gc-cons-percentage`. The row measures the largest
`gc-elapsed` delta across consecutive command boundaries, with command p99
by nearest rank. If multiple collections land in one command interval,
its delta is their sum and bounds the individual pauses from above. A run
with zero measured collections cannot exercise the budget.

Run the row with a baked dump and the native GNU reference. Set
`SELFGATE_CPUS` to the same isolated CPU across matched runs. Omit the
budget argument for measurements alone, or set `SELFGATE_MAX_PAUSE=1`
when running `lane-selfgate.sh` to include both measurements in its receipt.

```sh
tools/ai/selfgate/max-pause.sh target/nelisp build/nemacs-runtime.dump \
  /path/to/emacs-31.1 --budget-ms 50
```

For each allocator or GC candidate, compare total process RSS during the
same long session against the untouched base. Sample after warm-up, across
successive active windows, and after an idle interval. Check peak and
steady RSS and look for a rising baseline over repeated windows with
ordinary undo and automatic GC enabled. A design that defers reclamation
must show that allocation or idle work drains the backlog without moving
the pause to a later command or increasing long-session RSS.

## Arena retention target

Keep arena used bytes within twice the last post-GC live-byte count in
every sample of a 30-minute mixed soak after the first collection. Keep
the RSS trough stable against the matched base and compare GC count and
worst pause in the same run. Require `gcl`, `gcf` and `gct` to stay at or
below the matched base. The instruction gate and `MAX-PAUSE` remain
separate checks. [Arena census](gc-pause1-arena.md)

Start with the two coarse classes above 32 KiB. In the fixed churn
fixture, most new free bytes land in the class above 256 KiB. The mixed
soak also puts many different spans in the 32–256 KiB class. An actual
request can reach the scan cap in that class before reaching a fitting
span. Measure bump fallbacks in that size range with the requested size,
the largest span visited in the capped scan and the largest remaining
span. Also check whether the next larger class already satisfies that
request. This distinguishes missed reuse from capacity required by
simultaneously live objects between sweeps.

Divide each power-of-two range above 32 KiB into eight equal-width
classes. That gives 4 KiB steps from 32 to 64 KiB and 8 KiB steps from 64
to 128 KiB. Use the existing exact block totals and split larger spans
when the remainder fits a free header and link. Map the request to the
first eligible class and use the occupancy masks to skip empty classes.
Apply the exact-fit or minimum split check and the traversal bound.
Use the same class mapping in allocation, split-tail relinking, sweep
relinking, and chunk purge. Coalesce and relink spans within the current
sweep walk using the established object headers and small-block classes.

If the reuse trace shows that still-live objects pin substantial space
between large free spans, place the high-churn large backing stores in
separate growth chunks. Keep the same descriptor chain and the existing
empty-chunk release. This lets chunks containing temporary backing stores
empty together. Keep raw and interior addresses stable for the lifetime
of each object. Account for all these chunks in used bytes and RSS. Page
discard can reduce RSS within a partially live chunk. It leaves the
chunk's cursor and the arena used-byte count in place. The allocator
retains the boot chunk, so measure its trailing free bytes and interior
holes when estimating reclaimable capacity.

Verify a request whose fitting span is past the old 128-entry limit,
reuse of the tail of a split span, and reclamation of a whole empty
chunk across repeated collections. Preserve the exact-start index,
conservative interior pins, and metadata required by fork-without-exec.
With the full trace, size classes and allocation placement can use the
current mutator store paths.

Run the `ARENA-HIGH-WATER` row on the same baked image used for the
instruction gate. It reports the largest arena used-byte sample across
40 fixed allocation waves, the final post-GC used and live bytes, and any
automatic collections. The row samples before and after each explicit
full GC. With zero automatic collections, the arena cursors can advance
between samples and only the explicit GCs can release chunks. With an
automatic collection, the reported high-water is the largest sampled
value and may miss an earlier peak. The 30-minute soak remains the check
for retained capacity and RSS growth.

```sh
tools/ai/selfgate/arena-high-water.sh target/nelisp build/nemacs-runtime.dump
```
