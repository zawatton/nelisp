# Full GC after loading public packages on r104

The NeLisp reader was built from `af90c0045b78af79118ba54671327cc4e82b5363`
and used a fresh `make -f mk/emacs-lib.mk bake-runtime-dump` image. The reader
SHA-256 was `afabfdaa27b25411635a37fa7bac1154216263709df6b77ca7a621ecf6fb5a90`.
The dump SHA-256 was `45ac02351e5a45558589cc9f362079f710b0993e0f9012b1d852f9c450016007`.
The GNU reference was Emacs 31.1 built with native compilation from release
`a360712c9d272d950d8d8255ef74570f7e90b7d9`, configured without X. The cloud
host exposes CPUs 0–4. The wall samples alternated engines on CPU 4 with a
fresh temporary HOME for every process. NeLisp used `--cold-load-from` and
`nemacs-runtime-dump-reinit`. GNU used `-Q --batch`. Both ran the same driver.

```elisp
;; -*- lexical-binding: t; -*-
(dolist (f '(org org-agenda org-element tramp eshell gnus calendar cc-mode
             python js css-mode sgml-mode flymake project vc-git diff-mode
             dired-aux ibuffer erc rmail eww shr url ert cl-lib seq map subr-x rx))
  (condition-case nil (require f) (error nil)))
(princ (format "features %d\n" (length features)))
(dotimes (i 3)
  (let ((t0 (float-time)))
    (garbage-collect)
    (princ (format "gc%d %.3f\n" i (- (float-time) t0)))))
(kill-emacs 0)
```

| Runtime | Features | gc0 (s) | gc1 (s) | gc2 (s) |
|---|---:|---:|---:|---:|
| NeLisp 1 | 646 | 0.295 | 0.173 | 0.200 |
| NeLisp 2 | 646 | 0.298 | 0.172 | 0.168 |
| GNU 1 | 290 | 0.028 | 0.027 | 0.023 |
| GNU 2 | 290 | 0.052 | 0.025 | 0.039 |

The median steady pause was 172.5 ms for NeLisp and 26 ms for GNU (6.6×).

## Live objects at gc1

GNU returned the following rows. The counts exclude portable-dump objects.

```lisp
((conses 16 222619 74707) (symbols 48 25460 1)
 (strings 32 76650 3609) (string-bytes 1 2246416)
 (vectors 16 36885) (vector-slots 8 341087 22557)
 (floats 8 296 26) (intervals 56 120 9) (buffers 984 5))
```

NeLisp's public snapshot reports 171,715 conses, 74,681 symbols and name
identities, 55,101 strings with 1,687,248 payload bytes, and 33,423
vectorlike objects with 365,051 slots. Its float, interval and buffer
rows print zero. This interface mixes logical counts and synthetic byte
widths, so physical sizes below come from the stopped heap.

I read the arena header chain, the dump start and mark bitmaps, and the
typed block lists just before `nl_gc_sweep` using debugger breakpoints.
The trace and the public snapshot ran in separate processes, so roots
from the two drivers differ slightly. Runtime string bytes include
32-byte headers and aligned sdata with its back-pointer. Arena bytes
include block headers.

| Runtime storage at sweep entry | Live | Allocated bytes for live objects |
|---|---:|---:|
| Cons cells | 171,733 | 2,747,728 |
| Symbol cells | 15,072 | 723,456 |
| Float cells | 252 | 4,032 |
| String headers and sdata | 55,104 | 4,149,248 |
| Headered arena blocks, marked | 35,846 | 3,560,904 |
| Headered arena blocks, pinned | 142 | 4,041,056 |
| Additional permanent blocks below the reinit watermark | 2,186 | 12,441,936 |

A second trace also recorded the arguments to `nl_gc_mark_vectorlike`
and joined their exact addresses to the live arena blocks. These rows
are a breakdown of the arena rows above. The remaining arena blocks
include legacy views, backing buffers and raw storage.

| Runtime vectorlike kind | Live | Allocated bytes |
|---|---:|---:|
| Vector | 21,038 | 2,740,016 |
| Char-table | 4 | 352 |
| Cell | 263 | 6,312 |
| Record | 726 | 38,424 |
| Interpreted closure | 9,821 | 621,792 |
| Hash table | 1,596 | 51,072 |
| Internal box | 195 | 9,360 |

The dump's packed relocation table gives the type of targets reached
through a typed pointer field. The table counts each destination once,
then joins it to the physical header size and gc1 mark bit. Raw pointer
fields carry no Lisp type. The string headers and sdata occupy two bulk
blocks and account for 161,134 individually addressable strings with
15,558,496 payload bytes.

| On-disk dump content | Blocks | Allocated bytes | Mark bits set at gc1 |
|---|---:|---:|---:|
| Cons | 1,774,366 | 42,584,784 | 1,771,906 |
| Symbol | 47,027 | 2,633,512 | 47,020 |
| Float | 548 | 13,152 | 547 |
| Vector | 79,203 | 23,286,368 | 78,859 |
| Record | 6,420 | 450,328 | 6,417 |
| Interpreted closure | 12,767 | 809,512 | 12,767 |
| Native subr | 347 | 11,104 | 347 |
| Hash table | 1,192 | 38,144 | 1,189 |
| Char-table | 17 | 1,496 | 17 |
| Bignum | 5 | 120 | 5 |
| Cell | 674 | 16,176 | 664 |
| Internal box | 9,305 | 449,088 | 9,294 |
| String header and sdata blocks, plus footer | 3 | 22,754,856 | 0 |
| Raw or reached without a type-bearing relocation | 107,685 | 4,256,864 | 107,522 |
| **Total** | **2,039,559** | **97,305,504** | **2,036,554** |

The GNU pdumper bitmap immediately before `pdumper_clear_marks_impl`
contained 246,629 marks, including 162,356 conses. Its cold region had
547 additional object starts. Including the GNU runtime counts and the
hot dump marks gives about 609,000 physical live objects. NeLisp had
2,319,894 live blocks and cells, using one count per boot bulk block.
NeLisp's dump alone has 4.6× as many conses as GNU's runtime and dump
combined. The NeLisp fixture also adds 172,000 live cons cells at runtime.

## Instructions in one steady full collection

Callgrind 3.24.0 recorded the second explicit call. The repository's
`tools/ai/word-heap-frames-ir-probe.el` loaded the requires via `PCF_SETUP`.
`PCF_INTERVALS` ran a warm-up `garbage-collect`, `pcf-ir-request 0`, one
`garbage-collect`, and `pcf-ir-request 1`. I used `--dump-instr=yes`,
`--compress-strings=no` and `--compress-pos=no` and resolved native
instruction addresses against `nm -n target/nelisp`. The Linux reader's
function symbols have zero size, so Callgrind's function-name trigger
recorded nothing for that binary. The client request delimited the
working window without changing its code.

| Phase | Ir | Share | Source at r104 |
|---|---:|---:|---|
| Prepare exact object-start index | 4,161,181 | 0.63% | `scripts/nelisp-standalone-build.el:9556` |
| Root enumeration, including native stack scan | 10,845,949 | 1.64% | `scripts/nelisp-standalone-build.el:10423`, `:12273`, `:13401`, `:71024` and `lisp/nelisp-cc-rootstack.el:973` |
| Trace from roots | 452,177,968 | 68.30% | `scripts/nelisp-standalone-build.el:9840`, `:10244` |
| Weak processing and ephemeron fixed point | 143,878,457 | 21.73% | `scripts/nelisp-standalone-build.el:10175`, `:10213` |
| Sweep and clear dump marks | 50,850,546 | 7.68% | `scripts/nelisp-standalone-build.el:6456`, `:11548` and `lisp/nelisp-cc-string-blocks.el:540` |
| Finalization and compaction | 0 | 0.00% | `scripts/nelisp-standalone-build.el:13480` and `lisp/nelisp-cc-string-blocks.el:509` |
| Wrappers, stats and client request | 144,984 | 0.02% | `scripts/nelisp-standalone-build.el:9352`, `:20835` |
| **Total** | **662,059,085** | **100%** | |

Root enumeration includes direct costs and the intern-name lookup,
with outgoing calls to the transitive marker assigned to trace. Calls
made during the weak fixed point count in the weak phase. The standalone
`make-finalizer` compatibility record supplies no callback queue to this
collector (`packages/emacs-lib-core/src/emacs-cc-alloc-1.el:29`). The
explicit path is nonmoving. Small-string sweep took the pinned branch
that frees empty blocks.

Marking cost **195 Ir per live block or cell** (2,319,894). Sweep cost
**30.8 Ir per visited slot or block**, including free entries (1,649,613
arena blocks and typed slots, excluding the immutable dump spans). For
comparison, GNU's whole gc1 took 92,608,347 Ir. At these physical counts,
the whole-collection normalization is about 285 Ir per NeLisp unit and
152 Ir per GNU unit. This crude normalization combines types with different
edge counts and handling, so it establishes both a larger traced heap and
room to reduce work per object.

NeLisp clears and re-marks reachable dump conses and vectorlike objects
on each full GC, while dump strings are already live. The bitmap had
2,036,720 marks including 166 beyond the file content. The `nl_gc_mark_cons`
body alone costs 216.7 million Ir across its call contexts. The image arm
accounts for 173.0 million self Ir over 1,868,039 encounters, including
repeat visits to conses with their bit set. This excludes child calls and
the preceding range test. `nl_gc_sweep_merge_chunk0_boot` skips the permanent blocks
and sweeps recorded holes and the mutable arena tail
(`scripts/nelisp-standalone-build.el:6549`). The whole-image bitmap clear
costs 552,997 Ir. GNU also clears its hot-region marks and traces hot dump
objects while keeping dump object bodies out of sweep (`src/alloc.c:3983`,
`:4023`, `:7103` in GNU 31.1).

## First-collection page residency

The r58 `cloud/gc-dump-start-index` findings (`ba268231e`,
`bench/gc-measure1/r58-dump-index.md`) compared a lazy start-index build
with a serialized index. First-GC median fell from 179.74 to 147.53 ms,
while the following median moved from 125.78 to 133.61 ms. Index setup
fell from 29.38 to 1.09 ms in one phase trace. The new reader faulted
in pages during mark and reached essentially the same dump residency
after GC. That branch used a format change.

On r104 I stopped fresh processes at the first timed GC, and alternated
untouched page tables with reading only the dump-file mappings via
`/proc/PID/mem` before resuming. The image was already in the file cache.
The timed interval excludes the prefault and uses the child CPU clock
as well as wall time. Across five pairs, median dump mapping RSS grew
11,776 KiB during normal gc0 and 0 KiB when prefaulted. Median fault counts
were 19,366 and 19,182 minor faults, respectively, with zero major faults.
The paired median was 17 ms less CPU time with prefaulting, with individual
pairs ranging from 143 ms slower to 47 ms faster under concurrent builds.
The timing spread makes this a rough estimate of the file mapping's
first-touch contribution. It measures page table prefaulting with a warm
file cache.

Callgrind showed 212.1 million Ir of index preparation on gc0 against
4.2 million on gc1, including 140.9 million in the first `nl_boot_build`
header walk. Sweep also fell from 141.5 to 50.9 million Ir as the first
collection removed the setup garbage. These instruction deltas account
for work beyond page fault handling.
