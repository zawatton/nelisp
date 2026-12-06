# G0 · Garbage collection on NeLisp r56

## Decision

Keep the current collector policy for batch workloads while testing an
image-excluded trace with a sound remembered-set protocol. Tune the threshold
as a local throughput trade-off. A higher threshold reduces the frequency of
collections and increases retained garbage between them. It leaves an
individual full pause intact. The editor's idle collection needs a second
line of work on large mutable heaps. The dominant cost depends on how much
of the heap is live.

The production collector, allocator, object layout and build inputs were
untouched. The measurement tool places breakpoints only in the private
process it starts. The executable and runtime image were the stock r56
artifacts in every arm.

## Setup and counter parity

- Base `54104048f2594470da2b72d301d0b2c72ad9d712`. Reader SHA-256
  `ea053d5fe68d1b2b111f6d836eb52759f9edc38595555186b298d4a6644426d5`.
  NeMACS runtime dump SHA-256
  `d318c14b896520d360b5c9862ffb5032874d8112b2dff67cc7953d5f9e679af5`.
- Linux x86-64, GNU Emacs 31.1, fresh reader processes and empty user
  directories. Load, threshold and large-heap arms alternated order on the
  same CPU within each comparison. Independent campaigns used separate
  guest CPUs. The four-CPU cgroup throttled during concurrent runs.
  Timing variation is visible in the receipts and the wall-time results
  carry no sub-percent precision.
- Org and the 50-library corpus use the GNU 31.1 installed .elc of the
  vendored libraries named by `bench/top-level-eval.el`. Evil and goto-chg
  were compiled with the same GNU Emacs, from
  `76e094309f615594ced89afa7b32c2051715b402` and
  `72f556524b88e9d30dc7fc5b0dc32078c166fda7`, respectively. The corpus runs
  ordinary load in order, including its dependency loads and already
  preloaded libraries. Fontification validates that face properties were
  produced. Org printed an optional `ol-eww` load warning.
- `gcs-done` advanced by one per explicit collection on GNU and NeLisp
  and matched automatic sweeps in the traced windows. The standalone
  smoke passed all five checks. Both runtimes accumulated seconds in
  `gc-elapsed`. GNU printed start and completion messages with
  `garbage-collection-messages` enabled. NeLisp bound the variable in the
  application image and printed neither message. The bare reader left it
  unbound.
- Pauses are index entry through completed sweep and policy rearm,
  immediately before the collector publishes the updated elapsed value.
  The tracer subtracts time spent handling its stops. Public GC totals
  and GC shares in the workload table come from the timing traces.
  The threshold comparison and explicit pause-floor results use plain
  runs. The full census is a separate, heavier pass and its public
  wall and GC times are omitted from comparisons.
- [Collection receipts](collections.csv) include timing passes and the
  separate heap census. Arena span is the sum of used chunk extents and
  can include holes. Reserved bytes are mappings, and sweep-live bytes
  include image and typed objects. The census reads occupied mutable
  arena blocks and independently allocated typed storage. Add the
  image bytes to estimate total occupied heap. These measures exclude
  external mappings and allocator metadata where indicated, and differ
  from RSS.

## Workloads and editing

| Workload | Policy | Wall s | Collections | Median / p95 / max ms | GC s | GC share |
|---|---:|---:|---:|---:|---:|---:|
| org | 1.0 | 1.544 | 0 | — | 0.000 | 0.00% |
| org | 0.1 | 2.460 | 2 | 242.2 / 259.1 / 259.1 | 0.487 | 19.81% |
| evil | 1.0 | 0.785 | 0 | — | 0.000 | 0.00% |
| evil | 0.1 | 0.941 | 1 | 195.7 / 195.7 / 195.7 | 0.197 | 20.97% |
| libraries | 1.0 | 2.771 | 0 | — | 0.000 | 0.00% |
| libraries | 0.1 | 3.577 | 3 | 195.5 / 338.0 / 338.0 | 0.719 | 20.11% |
| fontify | 1.0 | 4.285 | 0 | — | 0.000 | 0.00% |
| fontify | 0.1 | 8.708 | 4 | 520.7 / 717.6 / 717.6 | 2.234 | 25.66% |
| config | 1.0 | 0.209 | 0 | — | 0.000 | 0.00% |
| config | 0.1 | 0.189 | 0 | — | 0.000 | 0.00% |
| edit | 1.0 | 10.950 | 1 | 558.3 / 558.3 / 558.3 | 0.561 | 5.12% |
| edit | 0.1 | 14.017 | 9 | 261.9 / 328.1 / 328.1 | 2.476 | 17.67% |
| soak | 1.0 | 600.013 | 19 | 544.1 / 2292.2 / 2292.2 | 13.831 | 2.31% |

The default soak used the repository's existing create/insert/search/kill
fixture 1,497,120 times in 600 seconds. All 19 pauses exceeded a frame
budget. Sweep and rearm took 7.04 s of 13.73 s of adjusted pause time, and
index construction took 2.68 s. The tail includes one 2.29 s pause. The
census pass at 0.1 shows survival for 31 adjacent cohorts. The 30 s
default-policy census captured one volume snapshot.

The batch arm used the runtime defaults of 800,000 bytes and 1.0. The
0.1 stress arm exercises GNU's non-batch percentage with the same batch
runtime. A 64 MiB floor suppressed the stress-arm collections for Org,
Evil and the 50 libraries and dropped the fontification count from four
to one. Its headroom cost matters in a real session with the user's
reported memory footprint. The fixed-work rows support a throughput gain
roughly equal to the GC share removed, about 20 percentage points in the
0.1 Org, Evil and 50-library fixtures. Batch load rows already collected
zero times.

The editor loop visits successive lines in an already fontified 300-heading
Org buffer, inserts a character, moves point back and refreshes the edited
region without redisplay. The 300-edit timing trace recorded one collection
at 1.0 and nine at 0.1. Each hit a different edit. Every pause exceeded
16 ms. The one batch pause was 490 ms and the 0.1 pauses had a 262 ms median
and 328 ms max. A separate 3,000-edit batch run, before the default fixture
length was reduced for repeated sampling, hit seven edits and spent
6.29 s of 175.47 s in GC. Mechanical edits run back-to-back here, so the
rate per operation is more relevant than the rate per wall-clock second.

## Survival of new allocations

An address absent immediately after collection N, occupied before N+1 and
still occupied after N+1 is a survivor in the next cohort. Cons, symbol and
float cell allocation totals and string allocation bytes are checked
against the allocator's cumulative counters. Arena scratch can be popped
and reused between snapshots, so its denominator represents new arena
blocks still present at GC entry. It includes internal blocks as well as
Lisp storage. String object counts use occupied header identities. The
first observed collection of a process has no preceding cohort snapshot.
These are short-term survival ratios, with no claim about promotion age.

| Workload | Arena bytes / objects | Cons bytes / objects | String bytes / objects | Symbol bytes / objects | Float bytes / objects |
|---|---:|---:|---:|---:|---:|
| Org | 3.53% / 1.28% | 13.67% / 13.67% | 17.24% / 14.18% | 99.26% / 99.26% | 71.74% / 71.74% |
| 50 libraries | 9.13% / 1.20% | 11.93% / 11.93% | 14.47% / 11.34% | 89.86% / 89.86% | 91.89% / 91.89% |
| Fontify | 2.45% / 1.10% | 4.68% / 4.68% | 13.53% / 7.55% | 94.96% / 94.96% | 32.95% / 32.95% |
| Edit | 0.30% / 0.15% | 0.17% / 0.17% | 3.85% / 6.79% | 35.71% / 35.71% | 0.44% / 0.44% |
| Soak at 0.1 | 0.01% / 0.01% | 0.00% / 0.00% | 0.00% / 0.00% | — / — | 100.00% / 100.00% |

The short life of conses, strings and arena blocks supports the weak
generational hypothesis in these fixtures. Interned symbols persist much
more often. A nursery could help these allocations, but survival by itself
does not tell us what portion of current GC time a nursery would remove.

## Pause floor and trigger

Three plain explicit post-reinit measurements came to **139–165 ms** on
NeLisp (median 150 ms) and **21–37 ms** on GNU (median 24 ms). After loading
Org and Evil they were **288–348 ms** on NeLisp (median 333 ms) and
**39–60 ms** on GNU (median 42 ms). The user's local r56 measurements were
85.7 versus 6.5 ms fresh and 109 versus 12.5 ms after library loading.
The workloads and host conditions differ.

The diagnostic floor trace saw 228 ms overall. Index construction took
42 ms and marking took 185 ms including about 0.15 ms at the conservative
register/stack scanner. Sweep and rearm needed 0.89 ms, with about 0.48 ms
clearing the image mark bitmap. In the separate census, 2,219,157 of
2,221,666 image start bits were marked (99.89%). The settled image
accounted for 113,699,808 bytes, of 113,767,216 sweep-live bytes in the floor
trace. The occupied image is already excluded from reclamation by
`nl_gc_sweep_merge_chunk0_boot`. That pass walks the recorded holes and
the suffix beyond the image, then adds the cached image-live bytes. The
whole-image costs are traversing marked image objects and clearing
mark/index metadata. Precise root enumeration and graph traversal are
interleaved. The trace can time them together and count the image marks,
but cannot attribute their wall time exactly without a more intrusive
probe or a verified alternate collector.

The exact r56 ordinary Lisp policy is in `nl_gc_lisp_bytes`,
`nl_gc_policy_limit`, `nl_gc_policy_due` and `nl_gc_policy_poll`.
Let D be logical Lisp bytes allocated since policy reset. It counts
typed conses, symbols, floats, strings, and charged vector/record storage.
It is distinct from physical arena debt and excludes raw evaluator scratch
that did not create a Lisp object. The collector can run at a safepoint
after a physical budget poll when

```text
D > max(floor, truncate(p × (L + floor(D / 2))))
```

Here L is the live bytes from the last sweep, or the image-span seed before
the first sweep. The floor is at least 80,000 bytes. The percentage arm
applies to float percentages and is saturated at the runtime integer cap.
Linux also checks virtual memory pressure, starting with a 6 GiB limit
under the 8 GiB process cap. Explicit collection and diagnostic switches
have distinct entry conditions.

With the percentage arm dominant and ignoring rounding and safepoint
overshoot, the crossing is at `p × L / (1 − p/2)`. At 0.1 it is about
10.53 MiB per 100 MiB of L. At 1.0 it is roughly **2 × L**. This image
seeded L at 101,255,000 bytes and the floor sweep updated it to about
113.77 MB. The percentage crossings are about 10.66 MB and 11.98 MB at
0.1, and about 203 MB and 228 MB at 1.0, respectively. Neither crossing is
a function of RSS. GNU 31.1 applies the same half-debt estimate but its
ordinary live-pool accounting excludes its dump, so the two runtimes can
cross their percentage limits at different rates.

| Byte-compiled 6M conses | NeLisp collections / GC s | GNU collections / GC s |
|---|---:|---:|
| 800,000 / 0.1 | 8 / 1.698 | 120 / 1.466 |
| 800,000 / 1.0 | 0 / 0 | 120 / 1.470 |
| 8,000,000 / 0.1 | 8 / 1.462 | 12 / 0.194 |

The 8 MB floor is below NeLisp's percentage arm in both 0.1 cases.
The local addendum's 8, 0 and 8 counts reproduced. The local absolute
GC times and GNU 1.0 count differed. GNU's custom build, live-pool
population and host can affect this result. Threshold advice should
separate allocation rate, collection rate and cost per collection.

| 300k iterations, explicit `while` | NeLisp gross charged physical B/iter, control / cons | GNU observed cons cells/iter, control / cons |
|---|---:|---:|
| Top-level global assignments after image reinit | 577.5 / 593.5 | 0.00007 / 1.00010 |
| Byte-compiled after image reinit | 1.48 / 17.48 | 0.00002 / 1.00004 |
| Top-level global assignments in bare reader | 0.47 / 16.47 | — |
| Byte-compiled in bare reader | 0.47 / 16.47 | — |

In the image top-level test, both arms repeatedly assign a global loop
variable and a sink. The counter delta was about eight extra typed cons
allocations per iteration in the control. It also includes transient
physical arena charges, including scratch popped before collection. That
number measures gross allocator traffic. It differs from the user's net
memory-growth observation and does not identify `cons` as the source of
the overhead. The consing arm adds 16 B per iteration across tiers.
GNU's `memory-use-counts` supplies a separate object-count measure.
There is no top-level `dotimes` in this fixture.

## Multi-GiB pauses

The heap fixture allocates 256 KiB vector payloads with 8-byte words and
keeps only the requested live vectors rooted. It checks for zero collections
during allocation, then explicitly collects once after the producer has
returned. A strongly rooted vector needs its slots traversed even when
they all contain `t`. These rates are specific to the object mix and machine.

| Live MiB | Dead MiB | NeLisp median / max ms | GNU median / max ms |
|---:|---:|---:|---:|
| 0 | 0 | 212.3 / 227.5 | 15.6 / 34.7 |
| 0 | 512 | 268.4 / 390.6 | 97.3 / 490.5 |
| 0 | 1024 | 421.5 / 423.4 | 134.5 / 194.4 |
| 0 | 3072 | 783.2 / 1343.0 | 389.2 / 607.2 |
| 512 | 0 | 350.5 / 1017.8 | 483.2 / 584.2 |
| 1024 | 0 | 888.7 / 1342.2 | 984.1 / 1414.7 |
| 2048 | 0 | 1204.8 / 2226.3 | 2388.5 / 4057.5 |
| 1024 | 2048 | 1425.8 / 1589.7 | 2552.5 / 2974.3 |

Subtracting the zero-payload medians gives about **0.190 s/GiB dead**
for NeLisp and **0.125 s/GiB dead** for GNU at 3 GiB.
The analogous 2 GiB live slopes are **0.496 s/GiB live** and
**1.186 s/GiB live**, respectively. These are end-to-end marginal pause
slopes. The phase trace places nearly all of the 2 GiB live increment in
indexing and marking. GNU's number is the live-shape increment.
The 1 GiB live plus 2 GiB dead measurements demonstrate that isolated
slopes are approximations when heaps combine the two populations.

For the all-garbage arm at 3 GiB, a separate detailed NeLisp trace spent
about 50 ms constructing the index, 299 ms in marking and post-mark
processing, and 155 ms sweeping and rearming. The arena sweep used about
155 ms. Approximately **117 ms** was spent in 101 calls to the OS page
discard helper. The default mark/sweep path already discards eligible
coalesced 64 KiB-aligned interiors. The trace saw 15,562 minor faults
through index construction, another 3,853 before sweep, and 146 in
sweep/rearm. There were zero major faults. The host wall-clock figures
varied substantially across passes. Fault counts describe where new
pages were touched and cannot price fault servicing time in isolation.
Returning pages also invalidates mappings and can consume time with few
new faults during that phase.

The coalescing and free-list rebuild happens in the same pass as arena
sweep. The inlined relink sequence prevented separate breakpoint timing.
The pass visits block headers through the used ranges, with one link
operation per surviving hole/run. It does not scan the payload of every
dead vector or iterate over unused reserved pages. Typed pools have
per-cell or per-mark-word sweeps. The conservative start index allocates
and clears a bitmap over occupied address spans and walks headers for
non-image ranges. Thus a large sparse span can incur costs even for
large objects that use few headers. On the 3 GiB dead shape the difference
between arena sweep and page discard, about 38 ms in the detailed trace,
bounds the combined remainder including header work, run merging and
relinking for that shape. Small-object heaps can produce many more
headers and free runs at the same byte count.

The GUI measurements supplied by the user are a separate observation.
At init both runtimes collected zero times with the threshold left at
`most-positive-fixnum` and percentage 0.6. Peak RSS was 1.85 versus
0.55 GiB. After 90 redisplays and about 65 seconds idle, the high-water
marks were 4.2 versus 0.8 GiB. NeLisp's idle collection took 1.994 s and GNU
ran none. The immediately following explicit collection took 0.49 versus
0.22 s. The batch config similarly reported zero collections and peaks of
903 versus 402 MB. No private config was used in this campaign. The large
synthetic fixture explains why an image-only change has limited leverage
on a pause of that scale. The separate redisplay allocation work can
reduce the rate at which that heap accumulates.

## Options and expected gains

| Option | Expected effect on the measured workloads |
|---|---|
| Keep defaults | Batch load rows that never collect have zero GC wall-time gain available. Editors can still hit 0.49 s pauses in the batch edit fixture, and the supplied GUI idle pause was 1.99 s. |
| Raise or adapt the trigger | At 0.1, a 64 MiB floor reduced the short-load counts to zero. Heap headroom grows. Shorter collection intervals reduce garbage swept per collection, but with the current image trace they can pay the full pause floor more often. |
| Exclude the preloaded image and its bytes from minor collections | Addresses the quiescent floor and makes percentage 0.1 scale with mutable live data. On the floor trace, up to 185 ms of marking and 42 ms of index work are the upper envelope, with under 1 ms of direct image bitmap cleanup. A low-dirt steady-state target in the tens of milliseconds is a hypothesis. The data cannot predict a 5 ms pause or establish a 16 ms bound until remembered edges, mutable traversal, index work and first-pause behavior are measured. |
| Incremental mark and/or lazy sweep | With a modest fixed mutator-assist budget, it can cap the long mark slices in the 1–2 GiB live rows. It shifts work over time and can add barrier, rescan and synchronization costs. At 3 GiB dead, deferring only the measured discard work would move about 117 ms out of that detailed pause and leave about 387 ms. Deferring all sweep would still leave about 349 ms in that run. |
| Generational copying | Strongest throughput ceiling on the high-churn workloads is the fraction of wall spent in GC, about 20–26% in the 0.1 load and fontification traces. Actual gains depend on remembered-edge scan, promotion, mature collections and the copying cost on survivors. On a multi-GiB idle full collection it still needs a mature-heap plan. |

`cloud/rc-drop1` closed without the layout change. Removing eight bytes
from affected boxes in a future change would alter bytes per iteration,
objects per GiB, and the image or mutable-heap proportion. Re-measure
the byte and RSS slopes if that layout changes.
Doc 146 orders refcount removal and tagged-immediate representation before
the moving-collector stage. A non-moving image can be useful independently
of copying. Its age/owner checks still have to reflect the actual object
layout and store routes. Doc 199's park barrier provides a stopped world
for the synchronous trace. It supplies no list of pre-park old-to-young
stores, which an image-excluded trace would need.

## Verification and replay

Collector source, generated native rows and default launch paths are
identical to the base. Four existing reader speed rows were exercised in
alternating stock and tracer-absent runs. Both arms ran the same stock
ELF, and all rows completed. The noisy wall samples do not resolve small
changes. Zero disabled overhead is structural: no tool or hook runs in
either arm. The standalone performance gate passed its first four
source-cache/fallback rows. It was stopped when its mid-gate rebuild
started, to preserve the independently identified benchmark artifacts.
The broader check passed its 1,401-file parentheses scan, and reported
compile failures in existing GUI code plus a stale partial-inventory
entry. Its mutation phase was stopped and restored after it collided
with the dump input snapshot. No full gate pass is claimed.

From a clean checkout, build `make standalone-reader` and
`make -f mk/emacs-lib.mk bake-runtime-dump EMACS="emacs --batch"` with
GNU 31.1. Prepare the two workloads using `generate.py config` and
`generate.py org`, and compile Evil, goto-chg and the tier fixture with
GNU Emacs `-Q --batch`. Set `G0_CONFIG`, `G0_ORG_FILE`, `G0_GNU_LISP`,
`G0_EVIL`, `G0_GOTO_CHG`, `G0_TIER_ELC` and `G0_CPU`. The optional
`G0_BIN` and `G0_DUMP` select the two artifacts.

```sh
bench/gc-measure1/run.sh plain org /tmp/org-base
G0_PERCENTAGE=0.1 bench/gc-measure1/run.sh trace org /tmp/org-time
G0_PERCENTAGE=0.1 bench/gc-measure1/run.sh census org /tmp/org-objects
python3 bench/gc-measure1/summarize.py /tmp/org-base /tmp/org-time /tmp/org-objects
bench/gc-measure1/run.sh trace soak /tmp/g0-soak
G0_ITERATIONS=6000000 G0_PERCENTAGE=0.1 bench/gc-measure1/tier.sh nelisp byte cons /tmp/g0-cons
G0_DEAD_MIB=3072 G0_SWEEP_DETAILS=1 bench/gc-measure1/heap.sh trace /tmp/g0-heap
```

The trace uses Linux x86-64 child ptrace and ELF symbols with offsets fixed
to this r56 layout. It checks finished trace counts against `gcs-done`.
Perf software sampling was unavailable on this host (`EPERM`). The
image mark bitmap and phase timings provide independent evidence about
the pause floor without changing the runtime.
