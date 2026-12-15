# GC pause review at fea8c8d74

**Do step 0 first.** The two hotspots walk much of the same mutable heap.
Even deleting both would leave about 870 M Ir per cycle (72%, at best
1.4× on instruction count). Ir shares cannot predict wall time. GNU 31.1
parity remains unmeasured. Below, B means `scripts/nelisp-standalone-build.el`
and GNU paths are relative to the 31.1 source tree.

## Implementation order and expected return

1. **Step 0 — accept, zero direct gain.** Repeat on r139, separating the first
   GC, steady cycles and real typing. Match GNU's edits, retained buffers,
   live objects and CPU. Compare per-call wall and deltas of `gc-elapsed`
   and `gcs-done` (GNU src/alloc.c:5968–5973). Count actual collections per
   sample. Explicit GC adds mode-4 accounting and Lisp snapshot construction
   (B:9400–9431, 20917–20946). Separate these from automatic pauses.
   Attribute exclusive Ir and elapsed time to index zero/fill, precise roots,
   conservative scan/drain, transitive marking, weak passes, each sweep,
   reclaim and any finalizers/hooks (B:13533–13562, 11601–11623).
   Charge nested marking once. Rank by recoverable milliseconds before setting budgets.

2. **Step 2 — diagnose now, reject the sorted-list fix.** With boot metadata,
   both loops visit every block in recorded hole runs and the chunk-0 tail
   above the watermark (B:6537–6600). Sweep also visits other chunks.
   It clears buckets, resets live/pinned marks and links each maximal dead/free
   run once in address order (B:11460–11472, 11491–11544, 11590–11616).
   The matching ~4× fill and ~8× sweep increases favor more headers visited
   over repeated merging. Fragmentation can add headers. Count calls, bytes,
   live/pinned/dead/free headers, output runs and Ir/header by hole, tail,
   other chunk and fast/general path. If small survivors dominate, reduce
   their allocation or move the dominant kind to typed blocks. GNU
   `sweep_vectors` also rebuilds lists and coalesces (src/alloc.c:3241–3278).
   No demonstrated list gain. Halving sweep work alone saves ~7% cycle Ir.

3. **Optimize the census winner next.** If tracing dominates, measure edges,
   repeated visits and cost per slot (B:9830–9836, 9892–9913). Mirror GNU's
   `mark_stack_push_values` and `process_mark_stack` for contiguous slots
   and type dispatch (src/alloc.c:6397–6404, 6483–6495, 6619).
   Halving a phase worth 40% saves 20% Ir, illustrative only.

4. **Step 1 — replace the premise.** Dump starts already persist separately
   from cycle marks (B:6418–6457, 9693–9696, 9735–9747, 11616), as in GNU
   src/pdumper.c:5229,5272. Preparation zeroes a packed scratch index
   (B:9608–9684). Skipping fill loses mutable starts even with no writes.
   If still hot, maintain per-chunk starts and page predecessors with the
   allocator, like GNU's persistent `mem_find` plus type checks
   (src/alloc.c:4854–4898). Track bump growth, splits, coalescing, chunk
   addition/reclaim, compaction and image/hole-map replacement, including
   same-address reuse (B:6852–6869, 9433–9436, 11460–11465, 11617–11620,
   13724–13742, 65222–65223). Payload writes change edges, not boundaries.
   Ceiling ~15% cycle Ir before maintenance. Measure edit throughput too.

5. **Step 3 — defer.** GNU already does full marking and typed sweeps
   (src/alloc.c:5868–5931, 7108–7114). No defensible gain estimate without
   survival and old-to-young store rates. Minor GC needs complete barriers
   including native and dump stores, remembered roots and a weak/finalizer policy.

## Correctness gates

- Differentially check indexed interior owners against the slow walk.
  Preserve free starts as barriers, repair predecessors through following
  empty pages, validate bounds and abort before sweep on failure
  (B:11753–11804, 13549–13562). A stale start can pin a dead weak key
  or lose a live owner. Preserve pin-to-precise traversal (B:9753–9755).
- Recompute reachability even for untouched image objects. Dropping a root
  changes weak survival without mutating its target. Preserve all four modes,
  fixed point before deletion and GNU's doomed-finalizer marking order
  (B:10109–10161, 10280–10296, GNU src/alloc.c:5928–5931).
  Test rooted/unrooted strings, cycles and reverse chains across reuse.
  Require `weak-string-unrooted` = 0 (tools/ai/eqhash-semantics.expected:28)
  without clearing stale frames to hide false roots (tools/ai/smap2-progress.org:31).
