# Arena retention on r109

## Coordinator soak

The coordinator's r109 G6 soak ran for 1,800 seconds and completed 1,584
cases. Its RSS trough grew by 13.16%, within the harness's 20% limit.
Arena used bytes grew from 424 MB at 322 seconds to 809 MB at 1,794
seconds. The intervening samples were 638, 675, 704 and 788 MB. Live
bytes after collection rose from 144.0 to 145.8 MB. The final arena
size was 5.55 times the last live-byte measurement. There were 279 GCs
and 113.6 seconds of cumulative GC time. The longest explicit collection
was 0.56 seconds.

## Existing allocator paths

On `3ee2ef7d2`, `nl_alloc_large_fast` checks for an exact fit at the head
of the bin. `nl_freelist_take` and `nl_freelist_scan_large_from` can also
reuse a larger span and split its tail. `nl_freelist_scan_head` examines
at most 128 entries per chain. The last two bins group allocations above
32 KiB through 256 KiB and above 256 KiB, respectively. These paths are
at `scripts/nelisp-standalone-build.el:1811`, `:7115`, `:6918`, `:6860`
and `:6715` on the pin.

`nl_gc_sweep_merge_range` coalesces adjacent dead spans during the sweep.
`nl_gc_sweep_link_run` links the merged span and can discard eligible
page interiors. `nl_gc_reclaim_swept_chunks` can release an empty growth
chunk. It retains the head and current chunks and honors collection and
worker state restrictions. These paths are at `:11459`, `:11426`,
`:10831` and `:11114`, respectively.

`bf_arena_chunks_used` reports the region covered by chunk cursors.
Discarding free pages can reduce resident memory while the cursor stays
in place. `nl_gc_debt_rearm_for` publishes the live-byte value separately.
The census reads free headers directly. The difference between the two
public counters also reflects their different accounting domains.
These functions are at `:16308` and `:11357` on the pin.

## Fixed churn census

I ran the untouched r109 reader and dump pinned to CPU 4 with public Org,
a fresh home, and stock collection settings. Each wave allocated 1,024
mixed-size strings and vectors, changed a rotating set of live values,
and edited an undo-enabled temporary buffer. The fixture requests a full
GC after each wave. The table gives five samples after explicit GC and
the initial reading after two setup collections. There were no automatic
collections in the 40 waves. MB denotes 1,000,000 bytes.

| Wave | Arena used MB | Live after GC MB | Free at most 472 B | Free 480 B–2 KiB | Free >2–8 KiB | Free >8–32 KiB | Free >32–256 KiB | Free >256 KiB | Total free MB |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 0 | 129.882 | 106.225 | 0.831 | 2.554 | 3.222 | 2.816 | 9.346 | 7.947 | 26.716 |
| 8 | 147.103 | 107.705 | 0.843 | 2.529 | 2.886 | 2.808 | 10.070 | 23.854 | 42.990 |
| 16 | 147.761 | 107.819 | 0.843 | 2.521 | 2.812 | 2.823 | 10.341 | 24.153 | 43.493 |
| 24 | 147.897 | 107.754 | 0.841 | 2.525 | 2.853 | 2.954 | 10.005 | 24.476 | 43.655 |
| 32 | 147.897 | 107.775 | 0.841 | 2.524 | 2.869 | 2.830 | 10.148 | 24.464 | 43.677 |
| 40 | 147.897 | 107.845 | 0.841 | 2.519 | 2.825 | 2.826 | 10.161 | 24.469 | 43.640 |

Free bytes increased by 16.924 MB. Bin 350, for spans above 256 KiB,
accounted for 16.522 MB of the increase. The single boot chunk held all
the free space. At wave 40 its trailing free span held 0.318 MB and the
free spans contained 26.935 MB of complete 64 KiB interiors eligible for
the page discard calculation. No sample had adjacent free spans or a
large-bin list with more than 128 entries. Arena use plateaued at 1.37
times live bytes. This exercise reproduces the initial growth in free
space and identifies its size range. Its plateau is below the retained
footprint reported in the coordinator's soak.

For each snapshot the child stopped immediately after the completed GC
and the stats sample. The Linux parent read the chunk descriptors and
walked each `BLOCK_TOTAL` chain through its exact cursor. A free header
has mark 2. The table sums its space, including the header. The probe
also followed the actual large-bin lists, checked their ranges, and
verified that every large free span appeared exactly once. The parent
read headers and links only, then resumed the child. The workload used
stock allocation and collection policy.

An additional 180-second run of the mixed smoke workload captured the
first explicit collection at 27.6 seconds. Arena use was already at
235.795 MB and stayed there through the other four samples at 42.2, 53.0,
78.9 and 172.7 seconds. Live bytes rose from 118.618 to 119.059 MB. The
32–256 KiB bin held 48.589 MB beyond its scan limit at the first sample
and 46.882 MB at the last. This shows how early the cloud workload
reaches its retained footprint.

## Cloud mixed soak on untouched r109

I ran `tools/soak-run.sh 1800 org dired files search` on CPU 1, with
15-second RSS sampling and the harness’s 600-second warmup. A hook in
the copied workload stopped the child after explicit collections at
350, 710, 1,070, 1,430 and 1,760 seconds. Each sample falls on the next
completed collection. The Linux parent used the same read-only census
as in the fixed churn. The harness and runtime source were unmodified.

```text
PASS: 1800 s, trough 276084 -> 276804 KiB (0.26%, limit 20%), peak 282328 KiB (+2.26% over first trough), 1503 cases, 376 case errors, 96192 edits, 376 explicit GCs
```

The `files-open-save` case reported a missing backup file in this cloud
run. Its errors remain in the case count and harness evidence. Org,
Dired, Search, and the ongoing editing loop exercised the same process.

| Elapsed s | Cases | GCs | Arena used MB | Live after GC MB | Used/live | Free at most 472 B | Free 480 B–2 KiB | Free >2–8 KiB | Free >8–32 KiB | Free >32–256 KiB | Free >256 KiB | Total free MB |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 353.1 | 264 | 66 | 235.753 | 118.961 | 1.982 | 2.726 | 9.301 | 9.951 | 9.263 | 56.786 | 36.364 | 124.391 |
| 712.0 | 580 | 145 | 235.753 | 118.986 | 1.981 | 2.730 | 9.292 | 9.957 | 9.263 | 56.786 | 36.364 | 124.391 |
| 1071.3 | 904 | 226 | 235.753 | 119.002 | 1.981 | 2.724 | 9.292 | 9.962 | 9.263 | 56.786 | 36.364 | 124.391 |
| 1434.7 | 1272 | 318 | 235.753 | 119.019 | 1.981 | 2.725 | 9.297 | 9.956 | 9.263 | 56.786 | 36.364 | 124.391 |
| 1762.2 | 1484 | 371 | 235.753 | 119.030 | 1.981 | 2.725 | 9.292 | 9.962 | 9.263 | 56.786 | 36.364 | 124.391 |

| Elapsed s | Chunks | All-free growth chunks | Free chunk tails MB | Bin 349 entries | Bin 349 MB after entry 128 | Largest bin 349 span after entry 128 B | Largest span in first 128 B |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 353.1 | 1 | 0 | 0.469 | 727 | 47.420 | 260,672 | 227,376 |
| 712.0 | 1 | 0 | 0.469 | 727 | 47.420 | 260,672 | 227,376 |
| 1071.3 | 1 | 0 | 0.469 | 727 | 47.420 | 260,672 | 227,376 |
| 1434.7 | 1 | 0 | 0.469 | 727 | 47.420 | 260,672 | 227,376 |
| 1762.2 | 1 | 0 | 0.469 | 727 | 47.420 | 260,672 | 227,376 |

The two classes above 32 KiB held 93.150 MB, or about 75% of all free
bytes, in each 30-minute snapshot. All five had zero adjacent free
headers and one partly live boot chunk. The largest span beyond the
32–256 KiB scan limit was 33,296 bytes larger than the largest span
within it. That size interval supplies a concrete test for a missed
fit. Actual bump requests and the availability of a fit in the next
larger class still need to be measured.

Arena use plateaued by the first sampled collection and held at 1.981
or 1.982 times the last live-byte count. The cloud workload therefore
shows substantial retained free capacity and a coarse-bin search limit.
The coordinator's run shows continued growth with a different workload
and live set.

## Independent mixed soak with zero case errors

I ran `tools/soak-run.sh 1800 org dired search` on CPU 4 with the same
sampling points, policy and arena census. Dired exercises filesystem
operations while the shared editing loop runs throughout.

```text
PASS: 1800 s, trough 266204 -> 268108 KiB (0.72%, limit 20%), peak 273944 KiB (+2.91% over first trough), 1778 cases, 0 case errors, 113792 edits, 593 explicit GCs
```

| Elapsed s | Arena used MB | Live after GC MB | Used/live | Total free MB | Free >32–256 KiB MB | Free >256 KiB MB | Bin 349 MB after entry 128 |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 350.3 | 224.326 | 116.079 | 1.933 | 115.166 | 53.618 | 31.344 | 44.049 |
| 712.7 | 224.326 | 116.102 | 1.932 | 115.166 | 53.618 | 31.344 | 44.049 |
| 1072.2 | 224.326 | 116.126 | 1.932 | 115.166 | 53.618 | 31.344 | 44.049 |
| 1430.2 | 224.326 | 116.151 | 1.931 | 115.166 | 53.618 | 31.344 | 44.049 |
| 1760.4 | 224.326 | 116.168 | 1.931 | 115.166 | 53.618 | 31.344 | 44.049 |

The boot chunk held all free spans in this run as well. The coarse
32–256 KiB bin retained 44.049 MB beyond the scan bound. Its first
128 entries reached 227,432 bytes and the remainder reached
260,672 bytes. The same capacity pattern appeared with every
case completing successfully.
