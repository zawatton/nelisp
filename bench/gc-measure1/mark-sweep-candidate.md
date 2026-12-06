# GC mark and sweep candidate on speed-base r56

The candidate keeps the full trace and the r56 trigger. It removes duplicate
image membership probes, hoists image bitmap state out of a cons-chain walk,
reuses the current typed-cons block while following a cdr chain, avoids address
pinning calls for small fixnums, and walks the typed-cons sweep bitmap in cell
order. It adds no write barrier or object field. The image-region and
image-excluded trigger stages remain parked.

The runtime changes are on local branch `cloud/gc-mark-sweep1`. Mark and sweep
changes are in `f90fe7b84` and the explicit hook fix is in `15af9c8ef`. Both
were included in the measured candidate. Baseline and candidate binaries were
built with the same toolchain from the r56 runtime source and used their own
freshly baked dumps. The reference is GNU Emacs 31.1. Each pair ran in fresh
processes pinned to the same CPU, with r56 and candidate order reversed across
repetitions. All homes were empty.

Callgrind in the collection window recorded 758.32M to 689.09M instructions
for retained short cons lists (−9.13%), 565.30M to 564.00M for dead conses
(−0.23%), 764.64M to 667.50M for retained vector64 (−12.70%), and
548.35M to 553.52M for dead vector64 (+0.94%). The dead vector result is a
collector-window measurement. Speed-gate region results appear below.

The type table uses three fresh process samples per arm and the median of
paired test-minus-floor deltas. Sweep uses the unreachable population and
mark uses the retained population. Bytes are the retained cohort's attributable
live bytes, used as the corresponding dead arm's denominator. Negative values
mean the sampled marginal rate was below the measurement resolution. CPU
timings exclude tracer descheduling, but the runs still share the host's
memory system. See [the r56 type profile](object-rates.md) for populations
and phase definitions.

## Correctness and build gates

- All 270 `par-*.el` fixtures completed on r56 and the candidate. Each run armed
  one debug safepoint collection before loading its fixture, allowed ordinary
  collections, and requested one explicit collection at the end. The normalized
  outputs matched except the intended parity row, which changed from nil to t
  and matches GNU. Two slow candidate rows passed on retry with a longer timeout.
- The GC verification and hook ERT suites passed 53/53 under GNU Emacs.
- The additional precise-roots VM stress recipe with a budget of ten polls
  segfaulted on both r56 and the candidate, with and without the runtime
  dump. That stricter recipe remains a baseline failure.
- The repository's standalone soak passed 120 seconds and 100 batches.
  Peak sampled RSS was 51,304 KiB from a 48,944 KiB start.
- ELF size was 35,194,760 bytes, down 16,384 from 35,211,144.
- The unsafe inventory stayed at 3,842 unquoted and 8,325 quoted entries.
  The absolute gate was already red on r56 (2,656 unquoted limit, four files
  outside the checked kernel). The candidate adds no unsafe entries.
- The pinned native rows were kept and no Rust was added.
- The explicit `post-gc-hook` row tests that the hook runs once after
  `garbage-collect`. The measured runtime candidate has the explicit fix.

## Automatic hook prototype

Local branch `cloud/gc-post-hook-auto` at `75997bd3b` tests delivery
from rooted native safepoints. Its own rebuilt dump produced 10 hook
calls for 10 allocation-triggered collections and 3 for 3 pressure-triggered
collections at a maximal Lisp threshold. The same explicit row passed.
The prototype matched the 270 forced parity fixtures and passed the
120-second standalone soak (91 batches, 66,628 KiB sampled peak RSS).
Its speed rows were not part of the instruction-count qualification.
The prototype reader was 35,199,048 bytes with the same unsafe counts as
r56. It has no delivery path for a collection while a parallel section is
active. The measured mark/sweep candidate has the explicit fix only.

## Speed instruction gate

All 27 `bench/read-speed.el` rows passed. The largest signed change
was −0.000025% (`skip-then-list`). The largest reduction was −0.01595%
(`subr-x.el` buffer stream). The separate 50-library top-level evaluator
row ran 29,379,275,865 to 29,372,287,012 instructions (−0.02379%).
Both runs completed after increasing the initial profiling timeout.
An additional sequential Cachegrind pair reproduced the direction
at −0.00730%.

## Explicit pause floor

| Scenario | r56 median / max ms | Candidate median / max ms | GNU median / max ms |
|---|---:|---:|---:|
| floor | 236.14 / 377.38 | 250.01 / 290.52 | 12.07 / 12.45 |
| floor-loaded | 423.28 / 458.00 | 383.61 / 490.00 | 24.48 / 120.78 |

## Matched type measurements using phase CPU time

| Type | Mark ns/object, r56 / candidate / GNU | Sweep ns/object, r56 / candidate / GNU | Mark ms/MiB, r56 / candidate / GNU | Sweep ms/MiB, r56 / candidate / GNU |
|---|---:|---:|---:|---:|
| cons | 47.88 / 32.83 / 11.10 | 11.32 / 10.59 / 6.23 | 3.14 / 2.15 / 0.73 | 0.74 / 0.69 / 0.41 |
| string16 | 639.57 / 1007.54 / -3.28 | 85.49 / 89.97 / 33.43 | 10.48 / 16.51 / -0.07 | 1.40 / 1.47 / 0.73 |
| string128 | 719.56 / 900.30 / 11.12 | 247.65 / 249.96 / 90.90 | 4.29 / 5.36 / 0.07 | 1.48 / 1.49 / 0.60 |
| string2048 | 676.66 / 98.43 / -11.57 | 6412.98 / 5306.72 / 166.72 | 0.34 / 0.05 / -0.01 | 3.21 / 2.65 / 0.08 |
| vector8 | 255.02 / 97.55 / 30.48 | 27.29 / 21.85 / 30.84 | 3.34 / 1.28 / 0.36 | 0.36 / 0.29 / 0.37 |
| vector64 | 339.23 / 406.24 / 272.16 | 32.22 / 17.97 / 136.83 | 0.67 / 0.81 / 0.53 | 0.06 / 0.04 / 0.27 |
| record | 255.44 / 134.40 / 51.21 | 116.34 / 96.32 / 38.51 | 2.09 / 1.10 / 0.56 | 0.95 / 0.79 / 0.42 |
| hash | 1473.69 / 883.24 / 77.26 | 256.80 / 241.83 / 97.52 | 3.33 / 2.00 / 0.92 | 0.58 / 0.55 / 1.16 |
| symbol | 265.36 / 179.93 / 59.88 | 116.98 / 104.86 / 26.43 | 3.48 / 2.36 / 0.78 | 1.53 / 1.37 / 0.35 |
| marker | 89.21 / 129.76 / 5.27 | 1.04 / 0.21 / 19.75 | 1.17 / 1.70 / 0.09 | 0.01 / 0.00 / 0.32 |
| overlay | 1457.89 / 106.03 / 1.97 | 312.95 / 353.76 / 27.73 | 4.66 / 0.34 / 0.04 | 1.00 / 1.13 / 0.61 |

## Workload pauses at 0.1

| Workload | r56 count / median / max ms | Candidate count / median / max ms |
|---|---:|---:|
| org | 2 / 242.75 / 249.02 | 2 / 263.54 / 286.18 |
| evil | 1 / 466.76 / 466.76 | 1 / 282.64 / 282.64 |
| libraries | 3 / 247.48 / 389.53 | 3 / 292.78 / 317.08 |
| fontify | 4 / 298.55 / 307.99 | 4 / 324.47 / 392.18 |
| config | 0 / — | 0 / — |
| edit | 9 / 623.69 / 821.26 | 9 / 335.98 / 483.81 |
| soak | 12 / 235.92 / 427.65 | 15 / 204.93 / 379.05 |

## Byte-compiled 6M-cons loop at 800,000 / 0.1

| Engine | Collections per run | Total GC seconds per run | Pooled median / max ms |
|---|---:|---:|---:|
| base | 8 / 8 | 1.617 / 1.288 | 114.71 / 740.16 |
| candidate | 8 / 8 | 0.862 / 1.480 | 108.15 / 597.89 |
| gnu | 120 / 120 | 1.589 / 1.547 | 7.57 / 236.57 |

The samples establish instruction savings on some retained shapes. They do
not establish a lower fresh-image pause floor or a uniform improvement
across object types. The fresh floor took 696.40M to 703.19M Callgrind
instructions (+0.98%), including the explicit Lisp entry and statistics.
The loaded median fell, but its maximum rose. Strings and markers have
higher marginal mark estimates in some arms. In particular, r56 and
candidate small-string rates vary enough between repeats to avoid
attributing a precise regression to the string hot path from these
samples. The candidate still exceeds a 16 ms edit budget on every traced
collection in this replay.

The repository workload table is one matched pair per workload with the
0.1 stress setting and a 30-second run of the existing soak body. The
soak completed 49,408 iterations on r56 and 62,656 on the candidate. The
6M-cons table pools two pins per engine in forward and reverse order.
The phase tracer records native pauses and its results include host
descheduling, so the maxima should be read as observations on this host.
The floor uses five fresh paired runs per scenario and `gc-elapsed`.
GNU's largest observed cons pause was also much higher than its median.

For the reported 4 GiB GUI freeze, the fresh floor change offers no
evidence of a material improvement. With redisplay allocation work in
the GUI lane, separately measure index building, string storage teardown,
and synchronous page discard on the reduced garbage volume. The initial
profile of 3 GiB dead vectors put about 117 ms inside page discard, while
the all-dead-cons instruction count barely moved here. Leave I1 and I2
parked pending a new floor measurement in the GUI session.

The raw tables contain [type deltas](candidate-type-rates.csv),
[workload pauses](candidate-workload-pauses.csv), and
[speed row instruction counts](candidate-speed-ir.csv).
