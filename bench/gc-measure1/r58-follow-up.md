# GC follow-up on speed-base r58

The r56 mark/sweep and explicit hook changes are on the report branch as
`c005fca2b` and `95877440c`, with r58 `7ecdf93a1` in its history. Stage 7
has a [proposed design](../../docs/design/251-stage-7-generational-gc.org).
I1 and I2 remain parked.

## Native trigger

The former Linux guard read the first field of `/proc/self/statm`
in 4 KiB units. It ran after a spent allocation-poll budget and after
successful GC. Its limit was `max(6 GiB, VSZ at rearm + 128 MiB)`.
Missing procfs used an estimated footprint. The trigger OR-ed that
condition with logical consing debt, which is why a maximal Lisp
threshold could still collect. See the original pressure reproduction.
[Source and evidence for the r56 guard](object-rates.md#internal-trigger-and-hook)

Commit `30cac9f33` removes the sampler, fallback estimate, rearm and
pressure branch. Normal safepoints check logical Lisp debt against
`gc-cons-threshold` and `gc-cons-percentage`. The Lisp pressure statistic
reports logical-debt progress. Diagnostic forcing and pre-policy
bootstrap checks are separate. Under ordinary Lisp policy there is
no independent VSZ trigger. Allocations can exhaust an 8 GiB virtual
limit while Lisp automatic GC is inhibited.

GNU 31.1 uses the allocation counter `consing_until_gc`. Evaluator and
bytecode safepoints call the collector once the counter is negative
and GC is allowed. The ordinary threshold is the larger of its minimum
and the user and percentage arms, capped at `HI_THRESHOLD`. On an
actual allocation failure, `memory_full` can release reserved spare
memory, tighten the counter and signal the failure. GNU does not poll
process address-space size to decide when to collect.
[GNU 31.1 alloc.c](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/alloc.c)
[GNU 31.1 lisp.h](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/lisp.h)

The threshold row retained 1,152 MiB of string payload while the maximal
threshold was bound and observed zero collections. Its normal-threshold
control collected. Both outputs matched GNU 31.1, including with the
rebuilt NeLisp runtime dump. Under an 8 GiB virtual limit, adding a
6 GiB untouched mapping and allocating 384 MiB of Lisp strings changed
from three collections on the stock bare reader to zero after removal.
The removal-stage reader was 35,256,208 bytes against 35,276,776 bytes
for stock r58. Unsafe inventory was 3,834 versus 3,836 unquoted and
8,323 versus 8,325 quoted. The repository's absolute unsafe gate was
already above its checked-in limit on r58.

The removal build matched all 273 stock r58 parity outputs under a
forced poll plus trailing explicit collection, except for the intended
explicit-hook row inherited from the r56 port. Its new large-threshold
row matched GNU. All runs used fresh reader processes. The 53 GC verify
and hook ERT cases passed on the GNU host. The repository standalone soak
survived 600 seconds under the 8 GiB virtual limit and completed 456
batches. VmHWM reached 70,060 KiB. Sampled RSS rose from 65,180 to
66,620 KiB. This fixture stayed far below the address-space limit.

## First-collection residency

Heap conses and other dumped objects already use a separate mark bitmap.
In the cold image the header start bitmap is built on demand by walking
image headers. This touches file-backed pages even before the mark
traversal. The smaps probe samples whole VMAs intersecting the runtime's
image ranges, separately identifying the file mapping and bitmap VMAs.
These snapshots run in separate processes from the pause measurements.

The supplied batch configuration measured 895 → 655 MB across a final
NeLisp collection and 404 → 405 MB on GNU. The 240 MB drop is reclaimed
RSS. The remaining approximately 250 MB is excess resident footprint,
which may include live objects, fragmentation, allocator slack and clean
file-backed pages. RSS alone does not establish the difference in live
object bytes.

[Per-phase r58 smaps measurements](r58-first-collection-residency.md)

## Stock r58 floor profile

One detailed fresh-image trace measured 144.4 ms of collector CPU.
Index preparation used 27.2 ms. Precise root enumeration plus its
transitive traversal used 89.3 ms. The conservative stack scan
itself used 0.17 ms. Conservative drain and weak/post-mark work used
22.5 ms, then sweep and rearm used 5.2 ms. Within sweep, the small
headered arena walk including free-run linking used 0.14 ms, the
three typed cons/symbol/float sweeps with free-list rebuild used
0.15 ms in total, and the image-side bitmap clear used 2.06 ms.
The detailed sweep trace is from a fresh image with little garbage.

The precise traversal timer includes recursive marking. It cannot
attribute the full 89.3 ms to root enumeration. Callgrind provides
a separate self-cost view of that work. In a separate first collection
of 696.57 M Ir, the image cons walker consumed 239.00 M self Ir
(including its checks for falling back to heap conses). The image
vectorlike walker and its claim helper consumed 56.31 M self Ir.
The lazy boot header/index walk consumed 153.40 M self Ir.
These image-specific counts alone are about 64% of all instructions.
Other marking includes cross-domain tagged-word dispatch and
weak processing. This ranking prioritizes the image cons walker and
the boot index over free-list optimization for the fresh floor.

## Candidate inner loops

1. Reuse the word already loaded from the image mark bitmap and read
   the vectorlike header once. The image cons walker reuses its car
   load between weak-table classification and marking.
2. Once the same free-cell reserve is met, return a fully dead 32 KiB
   typed cons block without writing per-cell dead markers or free links.
   Mixed and retained blocks still rebuild their existing free list.
3. The marker already runs compiled native helpers. A non-recursive
   work stack could reduce native dispatch and call-frame overhead, but
   must preserve root pinning, weak convergence and precise/indexed
   fallback paths. Its gain and storage cost are unmeasured.
4. Headered arena sweep already coalesces contiguous dead ranges and
   links once per run. For multi-GiB garbage workloads, async or lazy
   page discard is a separate experiment.
5. A provably pointer-free image leaf can avoid a child scan. A mutable
   object that happens to lack outside-image references in a particular
   dump cannot safely skip the trace. Its image descendants can acquire
   outgoing references too.

The changes avoid modifying buffer text, marker, undo and interval
scanners in the lane coordinated with the owner.

## Evil load-boundary survivor cohort

A fresh stock r58 process loaded Evil from the G0 bytecode distribution
between two explicit collections. Automatic debt collection was
inhibited by a maximal threshold. The arena had 1,519,352 surviving
bytes of 21,251,864 present at GC entry. Typed pools retained 36,134 of
387,770 new conses, 5,720 of 57,272 new string headers, 2,286 of
2,454 new symbols, and seven of eight new floats. This estimates
survival across the completed load boundary. The original Evil stress
replay had only one collection and could not supply adjacent cohorts.

[Survival rates across workloads](../../docs/design/251-stage-7-generational-gc.org)

## Inner-loop trial, before qualification

The trial at `7ef881048` included the trigger and hook changes plus the
image mark and cons sweep loops. Five fresh pinned pairs measured each
pause workload, alternating the role order. The type table uses three
test-minus-floor phases per arm. This component trial was not the final
hook or gate build. A separate Callgrind pair measured 696.60 M to
693.02 M Ir on the first full collection, a 0.52% reduction. Inclusive
function costs moved between symbols when helper code was inlined.

The wall-clock samples ran during shared-host build activity. Read
the table as observed variation. The candidate's warm loaded maximum
and 6M-cons maximum did not establish a consistent pause improvement.
In the shape fixtures, a closure includes a captured cons. The interval
fixture subtracts a matched unpropertized 128-byte string and reports
per logical interval. The buffer-text row subtracts an empty-buffer
control and normalizes by inserted payload bytes. Its estimate is
below the resolution of this run on NeLisp. Killing a buffer releases
its text eagerly, so the subsequent sweep is not a buffer-text sweep.
Negative deltas are sampling noise around the reference.

| Scenario | r58 median / max ms | candidate median / max ms | GNU median / max ms |
|---|---:|---:|---:|
| floor | 453.80 / 515.53 | 321.35 / 536.17 | 24.53 / 30.09 |
| floor-loaded | 351.17 / 929.73 | 559.61 / 898.53 | 36.72 / 40.67 |
| cons6m | 241.84 / 471.64 | 241.70 / 586.26 | 10.25 / 116.67 |

| Type | Mark ns/object r58 / candidate / GNU | Sweep ns/object r58 / candidate / GNU | Mark ms/MiB r58 / candidate / GNU | Sweep ms/MiB r58 / candidate / GNU |
|---|---:|---:|---:|---:|
| cons | 40.04 / 48.74 / 11.02 | 10.42 / 5.13 / 4.83 | 2.624 / 3.194 / 0.722 | 0.683 / 0.336 / 0.316 |
| vector64 | 586.14 / 589.31 / 285.53 | 23.29 / 12.56 / 134.08 | 1.164 / 1.170 / 0.559 | 0.046 / 0.025 / 0.262 |
| string128 | 778.15 / 388.19 / 0.39 | 220.95 / 218.88 / 70.73 | 4.636 / 2.313 / 0.003 | 1.316 / 1.304 / 0.464 |
| symbol | 261.32 / 209.79 / 47.83 | 130.73 / 71.42 / 25.28 | 3.425 / 2.750 / 0.627 | 1.713 / 0.936 / 0.331 |
| closure | 260.59 / 239.08 / 111.98 | 33.80 / 15.83 / 26.74 | 2.009 / 1.843 / 1.129 | 0.261 / 0.122 / 0.270 |
| hash | 966.34 / 600.78 / 55.28 | 222.44 / 273.82 / 103.54 | 2.184 / 1.358 / 0.659 | 0.503 / 0.619 / 1.234 |
| marker | 27.08 / 398.28 / -1.09 | 0.71 / 1.30 / 23.14 | 0.355 / 5.220 / -0.018 | 0.009 / 0.017 / 0.379 |
| interval | 3945.73 / 4629.39 / 42.19 | 626.79 / 420.13 / 43.18 | 11.964 / 13.756 / 0.503 | 1.901 / 1.248 / 0.514 |
| buffer-empty | 5611.18 / 119203.75 / -9842.75 | n/a / n/a / n/a | 2.802 / 59.459 / -4.853 | n/a / n/a / n/a |
| buffer-text | -2647717.05 / -41884.60 / 59683.30 | n/a / n/a / n/a | -2.648 / -0.042 / 0.060 | n/a / n/a / n/a |
