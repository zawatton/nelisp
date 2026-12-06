# r58 dump-time object-start index

The Linux cold format is version 6. The writer walks the final
serialized object headers, checks that aligned positive block sizes
tile the image, and appends a checksummed start bitmap. The normal
fixed-base restore validates the bounded suffix and checksum. The
forced-relocation restore additionally reconstructs every bitmap word
from the object headers. The smoke test independently compares a
baked bitmap with the serialized header chain and checks that corrupt
images are rejected. A test image with a false start bit and a
recomputed checksum also failed forced-relocation validation.

The collector uses the restored bitmap, and its side mark bitmap
continues to hold all image marks. Version 6 images contain live-only
blocks and begin with zero image hole runs. Linux no longer needs
the one-time GC header walk. Portable version 4 keeps its prior
loader and its lazy index. Rebuild Linux dumps with the matching
reader after upgrading.

## Runtime dump measurements

Seven fresh pinned r58 and v6 processes per arm alternated order.
Boot time is from process launch to the marker immediately after
`nemacs-runtime-dump-reinit`. GC timings use `gc-elapsed` with one
explicit collection per window. RSS and phases are from separate
pinned tracer runs. The machine also ran builds and correctness gates.

| Measure | Stock r58 | Dump-time index |
|---|---:|---:|
| Boot median / maximum | 31.55 / 60.17 ms | 30.75 / 48.09 ms |
| First GC median / maximum | 179.74 / 216.28 ms | 147.53 / 381.19 ms |
| Following GC median / maximum | 125.78 / 158.08 ms | 133.61 / 247.14 ms |
| Whole-process RSS before first GC, median | 76,200 KiB | 79,828 KiB |
| Whole-process RSS at precise-mark entry, median | 133,940 KiB | 81,812 KiB |
| Whole-process RSS after first GC, median | 142,424 KiB | 143,980 KiB |
| Dump mapping RSS after first GC, median | 84,984 KiB | 85,172 KiB |
| Dump mapping anonymous after first GC, median | 2,500 KiB | 2,500 KiB |

First-GC median fell 17.9%, while the maximum increased. The warm
GC measurements provide no evidence of a lower steady-state floor.
Precise-mark entry had 52,128 KiB less resident memory. The image
traversal still faulted in the needed pages, so finished RSS increased
1,556 KiB. At the end of the first collection the dump mapping held
the same 2,500 KiB of anonymous pages in both arms.

A separate Callgrind pair measured 696,575,726 to 526,326,094 Ir
(−24.44%). The CPU-time trace put index preparation at 29.38 to
1.09 ms, then precise root enumeration with transitive marking at
107.55 to 91.13 ms. Conservative stack enumeration alone took 0.15 ms
in both userspace probes. Sweep and rearm used 3.27 to 3.43 ms.
The small arena walk including free-list work used 0.15 to 0.27 ms.
These phase readings are individual profiles.

## Files and compatibility

The reader is 35,272,600 bytes, 4,176 bytes smaller than r58. The
runtime dump is 109,787,825 bytes, 1,643,669 bytes larger. Counted
unsafe findings decreased from 3,836 to 3,834. The separate quoted
diagnostic grew from 8,325 to 8,337. The historical absolute inventory
check is already red at r58. Pinned native inputs are unchanged and
there are no Rust changes. The standalone cold-format smoke and
forced-relocation restore both passed. All 273 forced-GC par rows
matched stock r58. All 28 speed pairs passed the 0.3% Ir gate.
The largest increase was 0.000644% on top-level evaluation.

[Paired speed-gate counts](r58-dump-index-speed-ir.csv) ·
[Paired timing samples](r58-dump-index-timing.csv) ·
[Per-phase RSS samples](r58-dump-index-rss.csv)
