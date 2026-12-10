# Reclaiming short-lived arena allocations

The `gcl` census found 11.6 million unmarked arena blocks occupying 439 MB.
The last two sweep changes cut instructions by 18.7%. The exact-start index
and mutable-arena sweep still account for about 888 million instructions in
the long collection. The amount of dead allocation is the immediate target.
[Growth census](gc-pause1-growth.md)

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

Use the exact-start validation walk to count allocated headers in large
growth chunks. While marking, record each surviving header in a bitmap
alongside the exact-start index. This must include precise marks and all
conservative pin paths, including raw integer addresses and recorded native
slots. After strong and weak tracing, visit the surviving headers in address
order and link their intervening dead spans as free runs. Keep the same
size classes, free-list order, live-byte and dead-block counters, and
interior page discard. Shadow metadata lives outside the dump and is valid
for a single stopped-heap collection. Growth chunks can be sparse-swept
independently of the first chunk, whose boot prefix and holes keep their
current sweep. Small heaps, checked or poison sweeps, allocation failure
for scratch, and unexpected header states use the existing header walk.

Measure the validated `gcl` window and repeat the public workload with the
stock allocation trigger. Compare fresh wall-time runs and phase CPU time
with the previous lane head. Exercise live roots between dead runs, weak
keys, raw pointers, and repeated collection with the existing allocation
stress test. Exact-start construction still reads every header in this
design. The first pause goal is 300 ms in the command suite, followed by
100 ms.
