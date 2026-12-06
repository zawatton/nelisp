# r58 mark and sweep candidate

The paired reader includes the r56 ports, the virtual-memory trigger
removal, completion-based automatic and mid-form hooks, and two inner
loop changes. It reuses the image mark word and image cons car, and
passes completely dead typed cons blocks to existing block reclamation
before it writes their cells. I1 and I2 stay parked. The persisted
cold-index change is a separate r58 branch.

The measured runtime at `3fec5cabf` has the same source and tests
as the pushed candidate at `927c3ace6` on `cloud/gc-measure1`. Its reader SHA-256 starts with `0c58aa242b4a0`.
The executable was 35,264,728 bytes versus 35,276,776 on stock r58.
The counted unsafe totals were 3,834 and 3,836 respectively. The
quoted diagnostics were 8,321 and 8,325. Native pinned row data
matched r58, and the change contains no Rust.

The automatic boundary, mid-form, and explicit nonlocal-exit rows
matched their GNU output. An existing parked-roots test performed
one actual collection with two registered workers. The single hook
was delivered on the owner thread at the end of the parallel
section. A 120-second standalone soak completed 105 batches and
reached 70,140 KiB VmHWM under the 8 GiB virtual limit.

All 275 forced-collection par rows matched after running the
automatic hook fixture through the standalone driver's top-level
load boundary. The 273 existing rows matched the r58 reference,
with the intentional explicit-hook parity change accounted for.
The two new rows matched GNU. The host GC verification and hook
tests passed 53 of 53. The independent unsafe inventory command
fails its historical absolute limit on r58 and on this candidate.
Its counted total decreased by two.

All 28 pinned, alternating Cachegrind pairs stayed within the
0.3% Ir budget. The largest rise was 0.000016% on the
`skip-then-list` row. Top-level evaluation fell from 29,418,245,483
to 29,414,933,820 Ir (0.0113%). See the
[paired instruction counts](r58-runtime-speed-ir.csv).

The fresh-image collection profile was 696.61 M to 693.03 M Ir,
down 0.51%. The all-dead cons profile was 587.55 M to 546.27 M Ir,
down 7.03%. Cons sweep self cost was 37.81 M to 0.37 M Ir there.
The test released whole blocks with the same free-cell reserve.
Self Ir excludes OS work and does not predict in-place sweep costs
for mixed live/dead blocks.

Pause summaries use five fresh pinned pairs with alternating order.
The allocations loop used the same GNU-compiled fixture. At 0.1
NeLisp collected eight times per run with both readers, while GNU
collected 120 times. Their median total GC times per run were
2.036 s, 2.013 s, and 1.899 s. The host also ran builds and gates.
The warm loaded and cons medians moved down in the replay. The
fresh wall median moved up, with a lower maximum, and the stable
fresh-image Ir gain is small.

## What the dumped objects explain

The stock r58 FLAT payload has 2,220,983 headers in 101,306,776
bytes. A dump walker counted 1,960,152 blocks of 24 bytes, the
serialized size of an ordinary cons. Block size alone does not
identify the Lisp type. Charging those blocks the measured r58
short-list rate of 34.75 ns per cons gives 68.1 ms. Charging that
rate to the whole image gives 77.2 ms. This puts the traversal in
the range of the owner's 66–86 ms floor. The estimate leaves out
mixed-type rates, index construction, roots and sweep, and does
not explain the 112 ms mark phases measured on this host by itself.

GNU Emacs 31.1 does traverse reachable hot dumped objects, such as
conses and mutable vectors. In `src/alloc.c`, `cons_marked_p` and
`set_cons_marked` use side marks for dumped conses. The vector path
checks the cold address range before reading the header of a dumped
bool vector, and the float path skips dumped cold floats. GNU clears dump side
marks in `gc_sweep` and does not sweep that dumped object storage.

The type results use CPU phase deltas from three matched warm-floor
runs per arm. The cons rate counts cells. A closure includes its
captured cons. The interval fixture subtracts a matched plain string
and normalizes by two logical intervals per string. Buffer text
subtracts an empty buffer and normalizes by inserted bytes. The
small-population buffer deltas were unstable, and killing a buffer
releases its text before sweep. Negative marginal timings indicate
measurement noise. These are fixture costs, including backing
objects as described, and do not isolate a type tag in a vacuum.

| Scenario | r58 median / max ms | candidate median / max ms | GNU median / max ms |
|---|---:|---:|---:|
| floor | 281.57 / 716.66 | 333.99 / 532.05 | 13.89 / 69.96 |
| floor-loaded | 506.91 / 1065.46 | 391.75 / 753.13 | 19.91 / 60.84 |
| cons6m | 248.62 / 647.61 | 224.28 / 629.67 | 10.54 / 133.95 |

| Type | Mark ns/object r58 / candidate / GNU | Sweep ns/object r58 / candidate / GNU | Mark ms/MiB r58 / candidate / GNU | Sweep ms/MiB r58 / candidate / GNU |
|---|---:|---:|---:|---:|
| cons | 34.75 / 20.66 / 11.25 | 10.18 / 5.51 / 4.54 | 2.278 / 1.354 / 0.737 | 0.667 / 0.361 / 0.298 |
| vector64 | 302.28 / 378.69 / 249.40 | 23.14 / 11.61 / 128.35 | 0.600 / 0.752 / 0.488 | 0.046 / 0.023 / 0.251 |
| string128 | 582.49 / 572.49 / -13.65 | 221.02 / 266.98 / 70.03 | 3.470 / 3.411 / -0.089 | 1.317 / 1.591 / 0.459 |
| symbol | 225.27 / 129.39 / 44.12 | 85.62 / 68.41 / 23.10 | 2.953 / 1.696 / 0.578 | 1.122 / 0.897 / 0.303 |
| closure | 522.90 / 145.89 / 32.71 | 25.10 / 15.27 / 24.84 | 4.032 / 1.125 / 0.330 | 0.193 / 0.118 / 0.250 |
| hash | 693.30 / 570.39 / 26.73 | 234.70 / 266.54 / 87.68 | 1.567 / 1.289 / 0.319 | 0.530 / 0.602 / 1.045 |
| marker | 148.83 / 201.43 / 1.37 | 1.08 / 1.66 / 17.28 | 1.951 / 2.640 / 0.023 | 0.014 / 0.022 / 0.283 |
| interval | 3163.39 / 4325.99 / 47.82 | 568.18 / 415.30 / 32.35 | 9.592 / 12.808 / 0.570 | 1.723 / 1.230 / 0.385 |
| buffer-empty | -1249.47 / 90550.07 / -12609.73 | n/a / n/a / n/a | -0.624 / 45.188 / -6.218 | n/a / n/a / n/a |
| buffer-text | 813430.40 / -151408.10 / 18495.08 | n/a / n/a / n/a | 0.813 / -0.151 / 0.018 | n/a / n/a / n/a |

[Per-type phase samples](r58-runtime-type-rates.csv)
