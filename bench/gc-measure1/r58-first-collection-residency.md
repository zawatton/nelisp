# First-collection residency on r58

A fresh r58 reader at `7ecdf93a1` loaded its matching NeMACS runtime
dump, called `nemacs-runtime-dump-reinit`, then collected twice. Three
fresh processes ran on one CPU with empty homes. The external tracer
read `/proc/<pid>/smaps` at the start of index construction, the start
of precise marking, the start of sweep, and the end of the native
collection. The dump file was flushed before this pass so dirty
file-cache pages would not look like copy-on-write.

| First collection, median KiB | Before index | Before mark | Before sweep | End |
|---|---:|---:|---:|---:|
| Process RSS | 76,036 | 134,620 | 142,716 | 143,296 |
| Dump mapping RSS | 26,960 | 82,344 | 84,724 | 84,724 |
| Dump file-backed clean RSS, private plus shared | 25,340 | 80,724 | 82,304 | 82,304 |
| Dump mapping private dirty | 1,620 | 1,620 | 2,420 | 2,420 |
| Dump mapping anonymous | 1,620 | 1,620 | 2,420 | 2,420 |

The jump reproduces the supplied r58 measurement. Of the **65.7 MiB**
process RSS increase, **55.6 MiB** was clean dump residency and **0.8 MiB**
was new anonymous, private-dirty residency in the dump mapping. Before the
marker started, index preparation had already made **54.1 MiB** of dump
pages resident, all clean. The second collection left the dump's anonymous
RSS unchanged in all three repeats.

The existing collector uses a side bitmap for dumped objects.
`nl_boot_build` lazily walks image headers to create a separate start
bitmap and occupied runs. That walk explains the early clean-page cost.
The mark loop can still touch additional clean pages. The 0.8 MiB private
increase comes later, and the VMA totals do not identify its writers.
The side-bitmap VMA group can share anonymous VMAs with nearby allocations.
Its aggregate RSS therefore does not measure bitmap bytes in isolation.

Keep mark bits outside the image in (b) and Stage 7. The first-collection
RSS and latency result favors profiling the header-index walk separately
from the edge walker. A dump-time start index could avoid rebuilding the
index by reading dumped headers, subject to format validation and
measurement. Tracing the reachable image can still fault in clean pages.

The supplied real-config batch run measured 895 → 655 MB RSS across a
final NeLisp collection and 404 → 405 MB on GNU. The 240 MB drop is
reclaimed RSS. The remaining roughly 250 MB is excess resident footprint.
It can contain live objects, fragmentation, allocator slack and clean
file-backed pages.

[Per-phase smaps samples](r58-first-collection-smaps.csv)
[Stage 7 design](../../docs/design/251-stage-7-generational-gc.org)
