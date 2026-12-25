# Soft-dirty tracking and dump reachability

The latest lane when the experiment started was r104 (`af90c0045`).
The public fixture ran from the first follow-up's reader and dump
(`3fb7cce6e`, 646 features) on the cloud's x86-64 Linux 6.18.64 kernel.
The proposed collector change fails two correctness checks independently of
kernel support.

## Kernel and cost census

`/proc/self/clear_refs` and `/proc/self/pagemap` exist and are owned by
the process. The filesystem sandbox mounts proc read-only. A standalone
process outside that mount successfully wrote `4` to its own clear_refs,
but pagemap bit 55 stayed zero after explicit stores into both private
file-backed and anonymous mappings. It also stayed zero after `pread`
copied a byte into each mapping. `/proc/config.gz` shows
`CONFIG_HAVE_ARCH_SOFT_DIRTY=y`, `CONFIG_PROC_PAGE_MONITOR=y`, and
`# CONFIG_CHECKPOINT_RESTORE is not set`. The full configuration has no
`CONFIG_MEM_SOFT_DIRTY` entry. Linux requires checkpoint/restore for
that setting. A successful write and the existence of both files therefore
provide no feature detection. [Linux mm/Kconfig](https://github.com/torvalds/linux/blob/v6.18/mm/Kconfig#L1033-L1041)

The serialized arena spans 23,677 pages of 4,096 bytes, including its
partially covered first and last pages. One `pread64` of 189,416 bytes
covered their pagemap entries. At sample end, 21,765 entries were present
and none had bit 55 set. I faulted in the read buffer before timing. The
clear path took a whole-address-space syscall. The proc API accepts no
range for command `4`. [Linux clear_refs implementation](https://github.com/torvalds/linux/blob/v6.18/fs/proc/task_mmu.c#L1799-L1822)

Two fresh readers on CPU 4 loaded the public fixture and warmed up with a
full GC. Each ran 16 alternating pairs. Each arm used a new undo-enabled
text buffer, ran a full GC, optionally wrote `4`, read the pagemap,
and inserted 320 characters through `self-insert-command`. Timings use
`clock_gettime(CLOCK_MONOTONIC)`. Faults are `getrusage(RUSAGE_SELF)`
deltas.

| Measurement | Clear arm median (range) | Control median (range) |
|---|---:|---:|
| clear_refs write (ms) | 0.337 (0.260–1.240) | — |
| pagemap pread (ms) | 0.747 (0.584–1.160) | 0.788 (0.634–2.969) |
| 320 post-GC insertions (ms) | 42.44 (32.39–76.61) | 44.24 (32.04–78.57) |
| Minor faults during the write interval | 0 (0–0) | 0 (0–0) |
| Minor faults during typing | 3 (3–56) | 3 (3–3) |

The write latency is for the disabled kernel path. These samples do not
measure the page-protection or first-write fault cost of active tracking.
The latency difference between the two typing arms is within their spread.

The Lisp mark/start bitmaps are allocated outside the image in
`nl_boot_build`. The weak-table list currently stores its transient next
link inside table metadata. In the steady fixture, linking and unlinking
the 465 dump-backed tables accounts for 930 stores across that pass.
Clearing after all collector writes would exclude those stores from the
next epoch. A design that samples during collection would have to account
for them or move the links.

## Retained marks mask required tracing

The executable probe creates a small dump with a cons, vector, symbol,
and weak table. After a first full GC, it uses `ptr-write-u64` to put a
fresh string into the dump cons, `aset` to put another into the restored
vector, and `set` to install a third in the restored symbol. It checks
the values after another two GCs with conservative stack retention off.
It also runs that workload in a fork-without-exec child and checks that
the parent still sees its old cons contents.

The injected controls set only the selected owners' previous mark bits
after the real collector prepares its index and before it traces roots.
The probe verifies that these owners were marked before the prior sweep.
The remaining collection runs through the unchanged collector. This
models the effect of a clean-page result on retention and does not depend
on bit 55.

| Experiment | Raw cons / vector / symbol values |
|---|---|
| Normal full trace | All three survive |
| Forked child, normal full trace | All three survive and parent is isolated |
| Inject all-clean immediately after the stores | Cons and vector values are lost |
| Trace the stores normally, then inject clean owner pages on the following GC | All three values are lost |

Even when the preceding collection correctly traced every dirty page,
the next collection starts with fresh runtime mark bits. A clean dump
owner still supplies an edge to its mutable off-dump value. Remembering
only dirty owners loses that edge on the next clean cycle. Preserving
runtime marks also fails to account for changes made entirely in runtime
storage.

The fork test exercises the existing full trace on this machine. If
pagemap descriptors were cached in a fork-without-exec reader, the child
would need to reopen its own descriptor. Linux's `pagemap_open` attaches
the opened `mm_struct` to the file. Inheriting the fd does not reopen
`/proc/self/pagemap` for the child. [Linux pagemap_open](https://github.com/torvalds/linux/blob/v6.18/fs/proc/task_mmu.c#L2274-L2283)

## Weak keys make old marks observable

The previous census found 465 dump-backed weak tables, of which 433 were
nonempty. Three nonempty dump tables had runtime index vectors. The
steady removal pass in the public fixture inspected 19,792 entries with
collectible dump keys in dump-backed weak-key tables and 8 more in
runtime-backed weak-key tables. Another 3,082 entries had permanent dump
string keys, and 19 dump collectible keys were in value-weak tables.
Before the first removal pass, 24 collectible dumped keys in weak-key
tables had clear mark bits. They were absent from the corresponding
steady count.

The small-dump weak control first keeps a vector key strongly reachable,
then drops that root. The next normal GC makes the table count zero.
Preserving the vector's old bitmap bit across that collection leaves the
table count at one. The cut edge can dirty its referrer's page without
changing the weak key's page. The weak pass uses the key's current
reachability to decide whether to keep its pair. Marking weak keys as
roots would itself change the result, and a full trace every Nth GC
would expose different counts between those collections.

The parity suite exercises weak pruning of runtime keys in
`par-alloc-gc-stress`. I found no par golden that explicitly loads a
dumped weak key, drops its last strong root, and checks its immediate
removal. The executable probe covers that case directly.

## Post-GC row and reproduction

The collector remains on the full trace. The added `gct` self-gate row
warms a text buffer and runs one full GC at both N=0 and N=1. N=1 types
a batch of 320 characters in an undo-enabled buffer and validates the
content. The difference isolates the edit workload from the collection
and startup. Three paired untouched r104 samples gave 235,351,882,
235,356,772, and 235,362,658 Ir. The middle value is the pinned baseline.

Run the executable proof with a built Linux x86-64 reader:

```sh
python3 test/standalone-gc-soft-dirty.py target/nelisp
```

The test treats the three injected failures as successful negative
controls. It does not modify the reader on disk or require soft-dirty
support. The fork arm performs two collections in the child before its
parent checks the child status and retained original value.
