# r58 collector remeasurement

The campaign compares stock r58, the mark/sweep and hook changes, and
those changes with the version 6 dump index. GNU Emacs 31.1 is the
control. The combined reader was built at `4e0bbefa9` and has SHA-256
`182c7051259ec7c89349373718de52b8c341bf2d06d7d4bee2a98068dbf9bd3d`.
Each NeLisp process restored the dump from its matching reader.

The independent dump-index run cut the median first pause by 32.21 ms.
The index kept 52,128 KiB out of RSS through entry to marking, then
marking brought the necessary pages in. RSS after first GC was
142,424 KiB on stock r58 and 143,980 KiB with the index. Boot time was
31.55 ms versus 30.75 ms at the median. See the
[dump-index measurements](r58-dump-index.md).

The main campaign used new processes with alternating runtime order
and clean user directories. Each comparison was pinned to one CPU.
The fresh floor immediately follows dump reinit. The loaded floor
follows loading Org and Evil from `.elc`. The 6M-cons case used the
same byte-compiled loop on every runtime at `gc-cons-threshold`
800,000 and `gc-cons-percentage` 0.1. Automatic pause timings come
from the per-collection probes. The explicit cases use `gc-elapsed`.

The two 4 GiB synthetic heaps vary live and dead vector payload
independently. Both hold the full intended population at collection.
The public batch idle replay retains 1,792 MiB of vectors and allocates
90 bursts of 25 MiB in disposable vectors and strings. It waits one
second, then requests a collection and exercises a following warm
collection. The idle replay measures a synthetic allocation
pattern. Actual GUI redisplay and the owner's real-config
post-integration measurement are separate. In the owner's r58 GUI
reference, the unadvised idle collection took 1.994 s, and the next
explicit collection took 0.49 s on NeLisp and 0.22 s on GNU.

## Pauses

Each cell gives median / maximum milliseconds, followed by the
number of observed collections. The machine also ran validation jobs.
The loaded-floor row was rerun on one CPU after correcting the
command-line library setup.

| Workload | r58 | Mark/sweep | Combined | GNU |
|---|---:|---:|---:|---:|
| first explicit collection | 118.73 / 230.47 (3) | 224.09 / 329.62 (3) | 119.57 / 183.25 (3) | 8.16 / 8.99 (3) |
| explicit collection after Org and Evil | 344.04 / 347.03 (3) | 418.66 / 428.72 (3) | 336.50 / 483.89 (3) | 17.39 / 40.89 (3) |
| automatic collections during the loop | 96.10 / 547.97 (24) | 109.86 / 696.07 (24) | 106.28 / 595.18 (24) | 6.58 / 275.98 (360) |
| explicit collection of 1536 MiB live and 2560 MiB dead | 1756.48 / 1884.80 (3) | 1817.56 / 1883.17 (3) | 1560.68 / 2226.42 (3) | 1232.75 / 1575.02 (3) |
| explicit collection of 3072 MiB live and 1024 MiB dead | 2008.58 / 2675.07 (3) | 2426.91 / 3188.58 (3) | 2374.61 / 3551.93 (3) | 2275.98 / 3217.87 (3) |
| explicit collection at synthetic idle | 1541.43 / 1630.85 (3) | 1567.19 / 1660.51 (3) | 1277.59 / 1727.83 (3) | 1100.49 / 1143.83 (3) |
| following explicit collection | 1184.96 / 1557.67 (3) | 1182.95 / 1567.60 (3) | 1258.19 / 1286.23 (3) | 1201.77 / 1232.89 (3) |

The 6M-cons loop collected 8 times per run in each NeLisp arm and
120 times on GNU. Median per-run GC time was 0.936 s on r58,
0.863 s with mark/sweep, 1.185 s combined, and 1.389 s on GNU.
Most pauses in that loop are warm. The combined reader gave no
consistent gain across the 6M, fresh and loaded floor medians.

No process collected before the explicit idle collection. The idle
median fell from 1.541 s to 1.278 s, and the observed maximum rose
from 1.631 s to 1.728 s. The following warm pause stayed near 1.2 s.
The 4 GiB cases moved in different directions with the live/dead
mix. They leave a large mark and sweep cost after the one-time
index win. A generational design still needs an explanation of how
it would limit the live and garbage populations at each pause,
including an explicitly requested collection after idle buildup.

[Individual pause samples](r58-remeasurement-pauses.csv)

## Cost and scope

The combined executable is 35,260,560 bytes versus 35,276,776 at r58
(−16,216 bytes). Counted unsafe findings went from 3,836 to 3,832.
The separately reported quoted-form findings went from 8,325 to
8,333. The absolute unsafe inventory check was already red at r58.
The native pin files and native inventory match r58. The series
contains no Rust.

## Verification

The isolated index matched all 273 stock r58 forced-GC par rows.
The combined reader matched all 275 rows, including the two new
GNU-reference rows for the threshold and hook controls. The host
GC verification and hook tests passed 53 of 53. The native pin
alias smoke exercised a live cons across collection and verified
pin-frame cleanup on error. The standalone v6 smoke included
header reconciliation and rejection of a false start bit with a
recomputed checksum on the relocation path.

The isolated index and combined reader each passed all 28 pinned
speed-gate pairs. The maximum Ir increases were 0.000644% for the
isolated index and 0.003920% for the combined reader. The combined
top-level evaluation row rose 0.002706%.
[Combined paired instruction counts](r58-combined-speed-ir.csv).

The combined 600-second standalone soak completed 528 batches under
the 8 GiB limit. Startup RSS was 64,644 KiB, sampled peak RSS was
66,136 KiB, and the process high-water mark was 69,628 KiB.

The virtual-memory trigger removal is the separate commit
`30cac9f33`. Maximum threshold suppressed automatic collections
even with over 1 GiB allocated. The synthetic idle fixture requests
the collection explicitly. The full 8 GiB-limited trigger-removal
soak passed with a 70,060 KiB high-water mark.

The image region and Stage 7 remain parked. Revisit Stage 7 if the
real GUI and synthetic measurements identify pauses that minor-sized
collections can reduce. The Stage 2 write-barrier audit must
demonstrate that the store path can meet the 0.3% Ir gate before a
generational collector proceeds.

[Per-type rates](r58-runtime-candidate.md) ·
[Trigger-removal evidence](r58-follow-up.md) ·
[Doc 251](../../docs/design/251-stage-7-generational-gc.org)
