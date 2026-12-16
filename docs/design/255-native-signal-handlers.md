# Native signal handlers and an opt-in write-fault tracker

Status: experimental implementation for review; Linux x86-64 only. No GC integration.
Owner decision: 2026-12-16. Base: ba97b3cb82cebbfa4644a6a2f1a5a040d36c17b8.

## Compiler and safety boundary

Add an isolated native compiler entry for signal-safe integer expressions. It
uses the existing x86-64 assembler, not the Lisp evaluator, bytecode dispatcher,
FFI, C, or Rust. Its output is a closed SysV AMD64 leaf function: arguments are
signo in RDI, siginfo pointer in RSI, ucontext pointer in RDX. A naked
10-byte adapter loads a process-local control pointer into RCX (the fourth
internal argument) and falls through to the compiled body. Integer and raw
pointer locals live on the alternate native stack. Callee-saved registers are
preserved; there is no Lisp environment, binding stack, allocation or safepoint.
The compiler entry `nelisp-signal-compile` validates the entire input before
calling the existing raw `nelisp-aot-compile-to-link-unit` path with runtime
entry parameters disabled. It also rejects any resulting import, relocation,
writable data or additional definition. The compiler accepts integer literals,
lexical locals, let*, setq, seq, if,
fixed-width integer arithmetic/comparison and explicit raw loads/stores. Direct
syscalls are restricted to an enumerated signal-safe OS set. All other forms,
unknown locals, arbitrary calls, recursion, and user macros are rejected before
emission. There is no indirect call or escape to the general compiler. This is
an intentionally small verified allowlist, not an assertion that arbitrary
native-compiled Lisp is signal safe. Compile-time allocation is allowed; emitted
code cannot allocate. Raw pointers remain a trust boundary: accepted code can
fault or corrupt memory. It is reviewed system code, not a sandbox.

The allowlist has no loop form. A reviewed body has finite native stack usage
and straight-line/conditional execution; only its explicit syscalls can block.
This first version allows syscall numbers 10, 13, 14, 39, 186, 231 and 234.
The body can still misuse mprotect or pointers: safety here means no entry
into Lisp/GC/bindings, not semantic memory safety.

Compilation runs on host GNU Emacs, before publication. The source contains no handler-time call to this compiler.
`tools/nelisp-signal-codegen.el` emits the checked-in optional code constants.
Regeneration equality is tested. The standalone tracker does not load the host
compiler, and loading the optional module performs no syscall.
The same module emits a separate **naked restorer**, exactly `mov eax,15;
syscall` on Linux x86-64. There is no prologue, push, pop, call, ret, or stack
adjustment. rt_sigreturn consumes the kernel frame at its original stack
position. Returning from the handler's ordinary SysV epilogue reaches this
restorer via the kernel-supplied return address. ucontext is borrowed only for
the lifetime of the invocation; no pointer to it is retained or Lisp-boxed.

## Kernel ABI and lifetime

Use raw Linux syscall numbers, not libc struct layouts. x86-64 rt_sigaction
(number 13) takes an 8-byte signal-set size. Its 32-byte action is handler,
flags, restorer, mask (four u64 words). Install SIGSEGV with SA_SIGINFO (4),
SA_ONSTACK (0x08000000), SA_RESTORER (0x04000000), and SA_NODEFER
(0x40000000); mask blocks every blockable signal except SIGSEGV. SA_NODEFER is deliberate: a synchronous fault in
the handler must enter its recursion guard rather than depend on the behavior
of a blocked synchronous SIGSEGV. Save the complete previous action.

Allocate code RW with mmap, copy bytes, then mprotect RX (never RWX). Allocate
all control data, dirty bits and a 128 KiB alternate stack with independent
anonymous mmap, outside the GC heap and outside tracked ranges. Give the stack
a PROT_NONE guard page at each end. sigaltstack (number 131) uses ss_sp at 0,
ss_flags at 8 and ss_size at 16. Save and restore the previous alternate stack.
Nothing is installed at load/startup. Install only on the first explicit API
call. There is no new reader builtin or native dispatch arm. Code mappings and
control data are process-local and must not be serialized into a heap image.

## Thread and recursion contract

A synchronous protection fault runs the handler on the faulting thread.
There is one owner and one active range. Control/epoch/bitmap APIs require
owner-thread execution with quiescent writers. Native foreign-thread stores
use atomic bit recording; this does not make Lisp or GC thread-safe. Only
the owner uses the recursion flag and installed altstack. Foreign threads
need sufficient native stack and may not enter Lisp. Register and fork only
from a single-threaded process. The explicit child hook closes inherited
tracking before child-side Lisp work. See the detailed contract below.

An external control word at offset 88 counts entries for subprocess checks
(the test maps the control page MAP_SHARED to let the parent read it after
SIGSEGV). No printing or allocation is needed for this instrumentation.
Set in-handler before reading siginfo or range/bitmap memory. A nested invocation
restores SIG_DFL and re-raises SIGSEGV to the current thread using tgkill (234),
with SIGSEGV unblocked via rt_sigprocmask (14); exit_group (231) is an emergency
fallback if a fatal syscall unexpectedly returns. No printing, allocation,
Lisp error signaling or cleanup runs there. The normal exit clears the flag.

## Fault policy and chaining

Only SIGSEGV with si_code == SEGV_ACCERR (2), si_addr in the registered
half-open page-aligned range, and a write page-fault error bit in Linux x86-64
ucontext is handled. siginfo si_code is at offset 8 and si_addr at 16;
ucontext mcontext.gregs[REG_ERR] is at offset 192 (40 + 19*8). Exclude instruction
fetches as well. A handler must never turn a read or execute fault into success.
For an accepted write, set the corresponding bit in an external bitmap, call
mprotect(page,4096,PROT_READ|PROT_WRITE), clear the recursion flag and return.
The original instruction retries and completes, including cross-page/bulk writes.
If mprotect fails, take the fatal default path, never retry endlessly.

Outside the range or for a non-write fault, restore the previous complete action
and re-raise SIGSEGV on the faulting thread. The re-raise is a synthetic SI_TKILL delivery; it cannot preserve the
original siginfo/ucontext. For a previous user handler, return after delivery and leave the previous disposition installed; a genuine hardware
fault retries under that disposition. A previous SIG_IGN is replaced by SIG_DFL
because ignoring synchronous faults is undefined. Previous custom handlers remain
responsible for making progress; this tracker does not silently swallow faults.
SIG_DFL therefore still kills with SIGSEGV, not a Lisp error or arbitrary exit.
After chaining the tracker is disarmed: explicit teardown is needed, and no
further tracked writes are promised. Tests observe wait status, not stderr.

## Consumer API and epochs

Provide explicit install/register, protect, dirty-p, clear/reprotect and close
operations. Require positive page-aligned addresses/sizes and reject overlap
with internal mappings and integer overflow. One range is sufficient for the
proof consumer; unsupported extra ranges fail explicitly. Registration never
assumes ownership of or unmaps caller memory. Before publishing a registration,
all side data is allocated/zeroed; publication and protection happen on the owner
thread with no concurrent writers. Dirty query is valid between stores. Clear
and re-protect are one owner-thread epoch operation: protect dirty/released
runs, then clear bits after protection succeeds. Clean spans stay protected.
All writers must be quiescent during this operation. Close
makes the range writable before restoring disposition/stack and releasing any
mapping. On setup failure unwind installed state before releasing referenced
memory. Preserve mappings if a restoring syscall fails rather than leave the
kernel with dangling pointers. Close marks the object disarmed before restoring
the action, so a partial close is retry-only and cannot be re-protected. No destructor runs implicitly during GC.

## Kernel writes and future runtime rule

Linux copy_to_user does not deliver this user handler to repair write-protected
buffers. read(2) into a protected destination can return EFAULT (raw syscall -14),
or a partial count if an earlier part was writable. It does not mark dirty bits.
Future runtime rule: kernel I/O uses unprotected staging buffers, then user-mode
copy into tracked memory; alternatively explicitly mark/unprotect every output
page before the syscall, conservatively retaining dirty bits on short/error
returns. This lane changes no runtime I/O or GC behavior.

## Other platforms

Linux aarch64 needs the AArch64 AAPCS64 entry (x0,x1,x2), a naked rt_sigreturn
sequence (mov x8,139; svc #0), arch-specific sigaction/restorer and ucontext/ESR
parsing, page-size discovery (4/16/64 KiB), and instruction-cache publication.
Do not reuse x86 offsets or SA_RESTORER assumptions. macOS requires Darwin
sigaction/sigaltstack layouts and syscall conventions, the Darwin signal
trampoline/sigreturn contract and arm64 exception context, plus executable-memory
and instruction-cache policy. Neither port is cheap enough to claim without an
execution environment. Reject unsupported OS/architecture before any syscall.

## Validation and review

Record an untouched r146 self-gate first, then focused compiler rejection tests
and isolated speed-line subprocess tests under the 8 GiB virtual-memory limit.
Test native store, ptr-write-u64, cross-page bulk copy, real out-of-range death,
induced handler recursion, read EFAULT, repeat protect/clear, and teardown.
Demonstrate red on the unmodified implementation, not merely test API presence.
A fault-test timeout is a failure, not success. Benchmark at least three runs on
an observed idle allowed CPU: batched first-write faults minus a writable-store
control; separately time clearing/protecting a 64 MiB range. Report medians and
artifact identities. Run the mandated formal build and full self-gate, report
exact unsafe-inventory and size deltas without changing baselines. Keep the
receipt alone in the final commit. No shared primitive is changed; its unused
fast path has zero added instructions. This is the development-loop improvement:
the isolated compiler/consumer can be reloaded and exercised against the pinned
runtime without a bundled rebuild on each edit (measure the focused loop).

References: [sigaction(2)](https://man7.org/linux/man-pages/man2/sigaction.2.html),
[sigaltstack(2)](https://man7.org/linux/man-pages/man2/sigaltstack.2.html),
[signal(7)](https://man7.org/linux/man-pages/man7/signal.7.html), and
[read(2)](https://man7.org/linux/man-pages/man2/read.2.html).
The x86-64 offsets were checked against the installed GNU/Linux
`sys/ucontext.h` and exercised by the subprocess tests.

## Exact control layout

All offsets below are bytes, and all fields except the ABI structs are u64.

| Offset | Meaning |
|---|---|
| 0 | owner Linux tid |
| 8 | owner recursion flag |
| 16, 24 | start, exclusive end |
| 32 | external bitmap base; one bit per 4096-byte page |
| 40, 48 | saved action pointer, all-zero SIG_DFL action pointer |
| 56 | armed (zero after chaining/fatal fallback) |
| 64 | reserved |
| 72 | diagnostic fault address (zero unless an explicit test sets it) |
| 80 | pointer to the SIGSEGV unblock mask |
| 88 | atomic diagnostic handler entry counter |
| 96 | protected-page ownership bitmap pointer |
| 104 | test-only ENOMEM injection (zero in production) |
| 112 | logical all-dirty flag following ENOMEM |
| 120 | reserved; subprocess test completion counter |
| 128, 160, 192 | saved, default, installed 32-byte kernel actions |
| 224, 256 | saved and installed 24-byte stack_t |
| 288, 296 | SIGSEGV bit mask, queried initial thread mask |

The 4096-byte control mapping, two page-rounded bitmaps, 139264-byte guarded
stack mapping, and 4096-byte code mapping are separate allocations. The
compiled code is 16-byte aligned internally by the AOT compiler, but the
adapter's fall-through entry needs no code alignment for correctness.
Code is positioned independently of the tracked range. The restorer is
placed immediately after the compiled function; its address goes in the action.
The synthetic fourth argument never changes the platform's three-argument ABI.

Before installation reject a blocked SIGSEGV, unsupported platform, duplicate
tracker, non-page alignment, zero size, end >= 2^47, multiple existing threads,
and overlap with any newly allocated control mapping. The caller must provide
an owned anonymous range; registration does not acquire ownership. The first
protect snapshots writable mapping spans from /proc/self/maps and skips guards
and pre-existing read-only mappings. Only pages successfully protected by the
tracker have ownership bits. Changing mappings or permissions externally while
armed is forbidden; close before installing a new guard. The handler cannot
query the VMA tree asynchronously to detect external mprotect races. Explicit
writer and kernel-write helpers preserve excluded guard spans. Close/disarm
releases every page protected by the tracker, retaining excluded guard spans.
The raw handler uses a page-count-bounded bitmap walk to coalesce release
runs; its final sentinel also releases the last run. The signal compiler
introduces this bounded loop internally; arbitrary loops are still rejected.
No arbitrary executable/file-backed mapping permission abstraction is provided.
Dumping the heap while active remains forbidden.

## Public use example

```elisp
(add-to-list 'load-path (expand-file-name "lisp")) ; checkout root
(require 'nelisp-write-tracker) ; optional: does not install anything
(setq area (syscall-direct 9 0 8192 3 34 -1 0))
(setq tracker (nelisp-write-tracker-register area 8192))
(nelisp-write-tracker-protect tracker)
(ptr-write-u64 area 0 42)
(nelisp-write-tracker-dirty-p tracker 0) ; t
(nelisp-write-tracker-dirty-p tracker 1) ; nil
(nelisp-write-tracker-clear-reprotect tracker)
(nelisp-write-tracker-close tracker)
(syscall-direct 11 area 8192 0 0 0 0) ; caller releases its own mapping
```

`register` does not protect until requested. It saves the old alternate stack
and action, so nested use with an existing signal owner is observable and
restorable. A second tracker is rejected; the module does not build a hidden
range registry or silently replace its own previous object. A tracker that
chains is permanently disarmed until explicit close; protect refuses it.
Query/clear/close are normal Lisp operations and may allocate. They are never
called by the emitted handler. `clear-reprotect` must be run only when all
writers are quiescent; it is not a concurrent bitmap snapshot operation.
The registered range must remain mapped until after close.

Neither SIGBUS nor non-access-error SIGSEGV is treated as a dirty-page event.
A corrupted control page, exhausted/invalid alternate stack, external mutation
of signal disposition, forbidden concurrent writer, or direct munmap of the
range can still crash the process. This is a deliberately raw OS API.
The recursion guard prevents re-entering the body; kernel inability to create
a second signal frame is independently fatal and cannot be repaired by user
code. It is not a general crash-recovery facility.

## Reproduce and iterate without a runtime rebuild

From the checkout root (with the pinned speed-line binary/dump already present):

```sh
ulimit -v 8388608
emacs --batch -Q -L lisp -L src -l tools/nelisp-signal-codegen.el
emacs --batch -Q -L lisp -L src -l test/nelisp-signal-compiler-test.el \
  -f ert-run-tests-batch-and-exit
python3 test/nelisp-write-tracker-test.py --cpu 1
python3 test/nelisp-write-tracker-test.py --cpu 1 --negative-control
python3 test/nelisp-write-tracker-test.py --cpu 1 --mutation no-recursion-guard
python3 test/nelisp-write-tracker-test.py --cpu 1 --benchmark
```

Both control commands must exit nonzero. The disabled-handler control must
make all eight behavioral rows fail; the missing-recursion-guard mutation
must fail the recursive row even though its eventual termination is still
SIGSEGV. A shared control-page entry counter distinguishes immediate guarded
termination (two entries) from alternate-stack exhaustion after many entries.
The parent also verifies the OS wait status and timeout, and normal rows
verify disposition/alternate-stack restoration byte for byte after close.
The compiler tests additionally show the allowlist rejects allocation and
indirect calls, and that install rollback and retry-only close preserve live
kernel references. A disabled compiler check and a missing close disarm are
negative controls used during this lane.

Every subprocess is capped at 8 GiB virtual memory. Evidence, generated helper
code and shared counter files stay under `.lane-tmp`. Benchmark mode observes
at least 95% idle on the chosen CPU before each run, uses three fresh fault
processes and three fresh writable controls in alternating order, and checks
16,384 versus zero entries. Pages are demand-zero-prefaulted before timing.
The reported fault cost subtracts the native writable-loop control; epoch
cost includes making the range writable, clearing the external bitmap and
protecting the full 64 MiB read-only again. Neither metric includes code
compilation, mmap, registration or dump startup. Exact sample values and
binary/dump hashes are saved with the evidence; the lane receipt records the
results and gate limitations.

The focused regeneration plus eight child checks took 1.103 s in
this lane; the required formal two-pass build took 1285.2 s.
An installed tracker retains its existing RX mapping. Close it before replacing
code constants; regeneration affects only a subsequent registration.

## GC writer protocol (API only)

The owner can `nelisp-write-tracker-mark-dirty` a byte range or
`nelisp-write-tracker-mark-all-dirty`. `nelisp-write-tracker-find-next-set`
scans bitmap words starting at an inclusive page index and returns nil at end.
`nelisp-write-tracker-unprotect-for-writer` preserves the bitmap. The caller
must mark tracked writes before releasing protection, and re-protect before
mutators resume. All these operations require quiescent writers. Mark and
forwarding metadata should live outside image pages. No GC code uses this API yet.

## Bounded epochs and kernel writers

Epoch reset protects dirty runs only, plus explicit GC-private released spans;
clean protected spans stay untouched. ENOMEM while changing protection sets a
logical all-dirty flag, restores the entire range RW and permanently disarms
tracking. Iteration honors this flag; the caller must close and register again.
Offset 104 is a test-only ENOMEM injection; production leaves it zero.

Kernel copies bypass SIGSEGV delivery. Call `nelisp-write-tracker-prepare-kernel-write`
before any read-style syscall, or use `nelisp-write-tracker-read`. The helper
pre-dirties and unprotects the intersection of the requested destination with
the registered range. Bits remain conservative on EFAULT and short reads;
untracked invalid destinations retain the kernel's raw error behavior.

## Thread and fork contract

Register on a single-threaded process. Setup, epoch begin/end, bitmap API,
protection changes and close remain OWNER-THREAD operations with all writers
quiescent. This does not make the Lisp runtime or GC thread-safe. Native
foreign-thread stores may fault: the raw handler atomically ORs bitmap bits
via inline LOCK CMPXCHG and unprotects the page. The entry counter uses LOCK
XADD. Only the owner uses the recursion diagnostic and registered altstack;
foreign threads need sufficient native stack. Async signals are masked
in the handler. Only the CAS retry and bounded ownership release generate loops; arbitrary
user loops remain rejected by the signal compiler. No reader native added.

Fork only while single-threaded and quiescent; immediately call
`nelisp-write-tracker-after-fork-child` in the child. It releases the range,
restores the inherited action/altstack and frees the child's side mappings.
The parent retains its tracker and bits. The runtime's fork/thread primitives
are unchanged; callers must apply this hook explicitly.

## Code supply chain

The signal compiler now instruction-decodes its result and rejects calls,
indirect jumps, RIP-relative operands, invalid/truncated instructions and
branches outside instruction boundaries. The ERT scan includes hostile
encodings and forbidden byte values inside a legal immediate (a byte-substring
scan would be incorrect). Arbitrary user loops remain forbidden; atomic OR
lowers to a fixed inline CAS retry. The general decoder/compiler are unchanged.

GNU host loading regenerates both byte lists and rejects stale data. Standalone
load cannot require the HOST compilation environment: this optional raw-loader
module intentionally does not load the host compiler, assembler and link-unit
graph (nor require an installed GNU Emacs). Deployed installations can ship
only this module and its byte lists, without compiler sources. It copies
precompiled lists, so the
required pre-deployment ERT `generated-handler-matches-source`, `generated-byte-scan`
and stale-list rejection tests are the trust boundary there. This is a documented
limitation, not a claim of standalone attestation. Run the ERT file before formal
build and again against the final source tree. No external code is downloaded.

## Dirty-page provider protocol

`nelisp-dirty-pages-open` selects a trusted vtable registered through
`nelisp-dirty-pages-register-provider`. Operations are epoch-begin/end,
find-next-set (inclusive page index), mark-dirty (byte range), and close.
Begin returns `tracking` or conservative `all-dirty`; end retains bits.
The providers are mprotect, pagemap-scan and conservative all-dirty.
Registration, epochs, iteration and explicit marks remain owner-thread/quiescent
operations. No GC consumer has been added at imgdirty1 Stage 1.

## Unsafe inventory approval required at landing

The r147 comparison counts **files**, not calls: 8 outside-kernel files
versus 4 on the control. The four added files are listed below. They use
existing raw OS/memory primitives (native-surface clause 3); none adds a
reader builtin. This is an approval request with an exact inventory, not
an exemption from call counting or an aggregate baseline increase. The four raw-memory
owners are classified in `tools/unsafe-kernel.txt` for that landing review.

| Added file | Unquoted / quoted findings | Justification |
|---|---:|---|
| `lisp/nelisp-write-tracker.el` | 52 / 2 | Explicit resource ownership: mmap/munmap, signal actions and alternate stack, protection changes, owner/fork checks, raw state/bitmap reads and stores, and bounded kernel-write preparation. These operations cannot be expressed without the existing raw-memory/OS interface. |
| `lisp/nelisp-write-tracker-source.el` | 0 / 53 | Quoted general-compiler input for the signal worker. Raw siginfo/ucontext/state loads, bitmap CAS and writes, unprotect, chaining and fatal syscalls execute in the generated leaf, without managed allocation or Lisp callbacks. |
| `lisp/nelisp-signal-compiler.el` | 3 / 4 | Compiler lowering emits bitmap CAS and range-unprotect loops. The findings are generated raw loads/stores/syscalls, not extra work in the mutator or a new native primitive. |
| `lisp/nelisp-pagemap-scan.el` | 29 / 1 | Open/close UFFD and pagemap descriptors, raw ioctl UAPI buffers, bounded result reads and owner/fork identity checks. The OS returns these records through raw memory. |

Total added findings: **84 unquoted and 60 quoted**, across four files.
The provider facade itself has no unsafe findings. It requires the pagemap
module only on the first `pagemap-scan` open; neither module is loaded by
ordinary baked startup. Keep the four file identities visible until the
owner reviews their kernel placement when landing. New per-file call pins are
52/3/29; no aggregate count baseline is raised. Pre-existing inventory drift
remains a global gate failure.

Stage 1 comparison must use a matched harness and identical fixture pathname.
An unused provider is absent from ordinary startup, including both of its
features; no extra native unit is baked. In the c3 diagnosis, ld1's extra
`nelisp--lh-record`/`assoc` work came from 14 baked history names accidentally
matching the fixture filename's byte length. A shared, longer fixture root
removes that asymmetry. The primitive repeat macro also used two different
call sites for warming and counting; it now performs its existing N+1 calls
at one site. The call count, sink writes and result checks are preserved.
`control-ir.py capture BASE_TREE OUTPUT.json` records a complete fresh base
with the current harness; `SELFGATE_CONTROL_IR=OUTPUT.json` asks the lane gate
to use it. Artifact/source identities, inputs and every raw counter row are
validated before and after the gate. The +0.3% cap remains unchanged, applies
to every row in this mode, and the complete control is embedded in the receipt.
The historical machine snapshot remains the default when no control is given.

The facility has **55 counted unsafe calls**: 52 in `nelisp-write-tracker.el`
and 3 in `nelisp-signal-compiler.el`. This is +28 in c2 over the original
27, and +55 relative to the pre-facility base ba97b3cb8. No aggregate inventory count
baseline is changed. These are raw memory/OS access (native-surface
clause 3); no reader native or dispatch arm is added. The owner must approve
the growth at landing. The table accounts for every counted call:

| Function (tracker prefix omitted) | Count | Reason for every call |
|---|---:|---|
| --sys | 1 | Raw setup/teardown syscall gateway with errno checking |
| --owner | 2 | gettid and owner-tid load at state+0 |
| register | 22 | gettid; initial-mask load at +296; 17 u64 writes: state +0/+16/+24/+32/+40/+48/+56/+80/+96/+288 for bounds, ownership and disposition pointers, code+2 for the state adapter, state +192/+200/+208/+216 for the action and async mask, state +256/+272 for altstack; 3 byte writes for the two adapter opcodes and generated code copy |
| --mark-bitmap | 3 | Full-word fill; edge-byte read and write to avoid tagged positive-u64 bignum stores |
| --protect-span | 3 | mprotect; set all-dirty at +112 and disarm at +56 on ENOMEM |
| protect | 2 | Armed load before protection and armed load before each span |
| --reprotect-owned | 1 | Armed load before each owned intersection |
| dirty-p | 2 | All-dirty flag load and dirty word load |
| mark-all-dirty | 1 | Fill bitmap words with all-one bits |
| find-next-set | 2 | All-dirty flag load and bulk dirty-word load |
| read | 1 | read(2) after conservative destination preparation |
| clear-reprotect | 5 | Four armed loads (entry, dirty-run loop, released spans, commit/clear) and bitmap-word zeroing |
| status | 1 | Armed load for the provider's conservative mode |
| after-fork-child | 4 | getpid, inherited owner-tid load, gettid, and child-owner publication before close |
| close | 2 | Publish all-dirty and disarmed before even a partially failing unprotect |
| signal-compiler--lower | 3 | Generated CAS old-word load; bounded ownership-mask load; generated mprotect for each contiguous owned release run. These are compilation templates, not host pointer dereferences |

The quoted handler source has 53 additionally reported primitive forms; the
compiler reports 4 quoted data forms. The inventory intentionally does not
gate quoted forms. The generated leaf scan, regeneration equality and actual
fault subprocess tests cover these paths; the quoted tally is not included in
55 and is not claimed to be an exhaustive native-instruction count.

## Handler-free comparison (c2, kernel 6.12.107+deb13-amd64)

Run `python3 test/nelisp-dirty-pages-bench.py --cpu 0 --repeat 3`.
The 27 samples each use a fresh NeLisp process, the same prefaulted 64 MiB
anonymous range (16384 pages), MADV_NOHUGEPAGE, and the permutation
`page = i*7919 & 16383`. Dirty sets contain 164, 819 and 1638 pages.
All 16384 page memberships are validated exactly. The negative control asks
for one extra dirty page and fails for all three mechanisms. Backend order
rotates; each sample requires at least 95% CPU idle beforehand. Children use
ulimit -v 8388608. This is a benchmark, not production integration.

Medians in milliseconds (total is median of per-sample sums):

| Dirty | Mechanism | Stores | Collect/iterate | Reset | Epoch total |
|---|---|---:|---:|---:|---:|
| 1% | mprotect | 1.597 | 9.447 | 7.511 | 18.571 |
| 1% | soft-dirty | 0.207 | 1.008 | 1.025 | 2.163 |
| 1% | pagemap-scan | 0.221 | 0.429 | 0.000 | 0.650 |
| 5% | mprotect | 7.587 | 22.033 | 19.711 | 49.035 |
| 5% | soft-dirty | 0.830 | 1.342 | 1.073 | 3.271 |
| 5% | pagemap-scan | 0.849 | 0.545 | 0.000 | 1.394 |
| 10% | mprotect | 15.424 | 40.754 | 33.224 | 89.589 |
| 10% | soft-dirty | 1.572 | 1.333 | 1.061 | 3.982 |
| 10% | pagemap-scan | 1.630 | 0.598 | 0.000 | 2.228 |

The mprotect column measures the actual provider's public bulk iterator and
reset, including interpreted Lisp API overhead. Handler-free collection uses
native validation of pagemap entries or returned regions. These are integration
costs for this harness, not isolated kernel syscall or per-fault latency claims.
A native bulk iterator could narrow the mprotect gap; no such speed work is
claimed here. Setup and first full protection are excluded from steady epochs.

Soft-dirty uses clear_refs=4 and a 128 KiB pagemap pread (bit 55). Clearing
covers the whole benchmark process, not just the image; a larger resident
process can change that cost. PAGEMAP_SCAN uses userfaultfd USER_MODE_ONLY,
UFFD_FEATURE_WP_UNPOPULATED | UFFD_FEATURE_WP_ASYNC, WP registration, and
PM_SCAN_WP_MATCHING | PM_SCAN_CHECK_WPASYNC. PAGE_IS_WRITTEN results are
collected and re-protected together, so its separate reset column is zero.
The scan resumes at walk_end until the whole range is covered; this kernel
can return early even with spare vector capacity. Writers are quiescent
through collection. No signal handler is installed during these alternatives.

Historical c2 recommendation: investigate PAGEMAP_SCAN as the next Linux provider. It wins
this scattered 1–10% workload and avoids a user-mode signal per dirty page.
Its USER_MODE_ONLY benchmark is not evidence for kernel-origin writes: those
need separate validation and an appropriate UFFD policy. Keep mprotect as the
current explicit opt-in provider and portable-OS design starting point. Soft-
dirty is a simpler Linux fallback candidate when process-wide clearing is
acceptable. Availability, larger heaps and production GC behavior still need
consumer-specific verification; no automatic backend selection is added.

Protocol references: [kernel pagemap documentation](https://docs.kernel.org/admin-guide/mm/pagemap.html)
and [kernel userfaultfd documentation](https://docs.kernel.org/admin-guide/mm/userfaultfd.html).
Raw sample evidence: `.lane-tmp/dirty-bench-r7paeajz/results.json`; negative
control: `.lane-tmp/dirty-bench-ce4v8m7c/results.json`. The measured artifact
identities (before the required final formal rebuild) are:

- binary SHA256: `324c19308b00ae22f93c8c949e2eb3465ffefeb2df8bb0e96b9ee2df6acf10c8`
- dump SHA256: `d30a248481feff8820d78e2e40ef4a600df55586bf410d144461bf7dc707d388`

## Focused development loop

`test/nelisp-write-tracker-test.py --case NAME` can select repeatable focused
rows. Previously the CLI always launched all eight original children; asking
for a single row was unsupported. On the same pre-formal artifact in
`.lane-tmp/signal-test-rjol7ybp/results.json`, their summed child wall times
were 0.579 s versus 0.072 s for the selected raw row (8 launches -> 1).
Helper compilation/startup shared by both modes is excluded from these sums.
The complete suite still runs by default, including the 512 MiB alternating-
page stress with 196608 total faults. Focused selection does not weaken it.

In the persistent development REPL the old API raised void-function for
mark-dirty. Reloading only --mark-bitmap, --range and mark-dirty returned
`:status ok :phase publish`, generation 1. The existing registration remained
usable, preserved state stayed 7, and dirty-p returned t/nil for pages 0/1.
This proves by-name API publication only; installed native handler mappings
are immutable for their lifetime and were not replaced in place.

## imgdirty1 Stage 1: Linux PAGEMAP_SCAN provider

Owner decision 2026-12-16 selects PAGEMAP_SCAN. Open with
`(nelisp-dirty-pages-open 'auto start bytes)` to probe pagemap-scan, then
mprotect, then all-dirty. Explicit provider names remain available for tests.
Invalid ranges fail before probing. Probe errors remain in `:fallback-errors`.
The provider is opt-in; this stage changes no collector or default GC policy.

`nelisp-pagemap-scan.el` uses only existing syscall-direct and pointer primitives
(native-surface clause 3, raw OS/memory access); it adds no reader native, C,
Rust, handler, helper thread, or unsafe-inventory exemption.
The unsafe inventory reports 29 active primitive call forms and one quoted
form in this new provider file. This growth remains visible in the receipt;
the aggregate inventory count baseline is unchanged. Its raw-memory ownership is
classified with the other three files in the landing review above.
Setup uses
userfaultfd with O_CLOEXEC, O_NONBLOCK and UFFD_USER_MODE_ONLY; UFFDIO_API
requests WP_ASYNC and WP_UNPOPULATED; registration uses MODE_WP. The successful
API result is checked for both features. Initial PAGEMAP_SCAN protects the
whole range with WP_MATCHING | CHECK_WPASYNC. Each end uses the same flags and
PAGE_IS_WRITTEN for atomic collect/re-protect. A 256-entry region vector
resumes from walk_end until the entire range has been processed. Any incomplete,
invalid or failed scan closes the registration and permanently reports every
page dirty. Partially successful open unwinds descriptors and metadata too.

Metadata is a 12 KiB anonymous mapping (argument/path scratch and bounded output
vector), a Lisp bool-vector with one bit per image page, and a small handle
plist. At 64 MiB this is 12 KiB + 2 KiB plus Lisp headers. No cached image edge
set exists yet. Control memory must never be dumped; close before image save.
The caller keeps the tracked mapping private, mapped and at a fixed address.
Remapping/restore requires closing and reopening, with a consumer-level full
rescan; shared aliases are outside this provider's contract.

Protection starts at open and each preceding end. Begin clears the returned
bitmap but does not clear the kernel's current dirty set. Thus OS-observed
writes after end (including GC housekeeping) survive into the next epoch.
Explicit `mark-dirty` calls describe the current returned epoch; begin clears
those marks. The mprotect provider still uses its original begin-time reset.
A GC consumer copies the end result and begins its next epoch before any
housekeeping writes, with writers stopped throughout that gap. That epoch
then stays active through the collector and following mutator interval. It
must not assume the two providers' reset points match.

Mutator threads may write; control and iteration remain on the opener thread
with all writers stopped. No EVENT_FORK is requested: on the first child
control call, pid mismatch closes inherited descriptor copies and switches
that child handle permanently to all-dirty. The inherited pagemap descriptor
must never scan the parent's mm. Child COW writes before that call are safe;
the parent keeps its own registration and exact set. A new child registration
requires closing this conservative handle and opening a fresh one.

`python3 test/nelisp-pagemap-scan-test.py --cpu 0` exercises compiled/raw/bulk
stores, direct read(2) across a protected page boundary, epochs and collector
writes, more than 256 dirty regions, fork isolation, sixteen native writer
threads, userfaultfd denial, both backends unavailable, scan EIO and cleanup
after failure between registration and pagemap open. The raw read(2) test uses
no mprotect writer preparation and no user-mode repair store. It verifies the
kernel resolves async WP and reports both destination pages. This removes the
mprotect provider's EFAULT hazard on the tested Linux kernel; fallback users
still need the existing mprotect writer protocol for kernel writes.

The negative control suppresses scan output after reprotection:
`--case raw --negative-control` must exit nonzero with a failed assertion.
Focused `--case` selection keeps the feedback loop bounded. On the formal
imgdirty1 artifact the 12 child runs took 0.880 s total versus 0.080 s for raw alone
(12 launches to 1, excluding shared helper compilation). This measured saving
is the accompanying development-efficiency improvement, without weakening the
default full acceptance suite.

The formal build and its control require the generated vendor `.elc` inputs,
as well as the source, binary and dump. Copying only source and artifacts into
a fresh worktree is insufficient: missing bytecode reproduced a seed-bake
`first-change-hook` failure on both the candidate and the r147 control. Restoring
matching-source generated inputs allowed seed bake, 877-row baked harvest,
META-FIT (2,255,871 / 2,456,797 bytes) and both final dump targets to complete.
Use `NELISP_KEEP_ELC=1` when running the common check in this retained build
workspace, so its compile cleanup preserves generated inputs for later bakes.

For paired Ir measurements, set the existing `NELISP_SCRATCH` option to the
same absolute `.lane-tmp` directory on both sides. A relative `TMPDIR` makes
the unchanged `drd` fixture fail after Dired changes `default-directory`:
`insert-directory` tries to create its error file beneath a duplicated relative
scratch path. Keeping the same binary and fixture and changing only `TMPDIR`
to its absolute form changed exit 1 / file-missing to exit 0 /
`IR-ROW-COMPLETE`, including the 200-file assertion. This fixes the runner
input; it is not a collector performance result.
The runner now normalizes its scratch root before exporting fixture paths.
Its `skn` and `skjs` rows also preflight `SELFGATE_DDSKK`, prepared once with
`tools/ai/selfgate/stage-skn.sh`. The generated autoload source deliberately
has no-byte-compile set, so source or bytecode autoloads are accepted alongside
`skk.elc`. Missing staging was rejected only after 2.916 s in a selected-row
probe; the new preflight rejects it in 0.007 s, before fixture setup or a target
launch. Both staged SKK rows and Dired's 200-file assertion pass. Selected
unrelated rows and explicit allow-missing diagnostics retain their contracts.

UAPI references: [Pagemap scan](https://docs.kernel.org/admin-guide/mm/pagemap.html#pagemap-scan-ioctl)
and [async write protection](https://docs.kernel.org/admin-guide/mm/userfaultfd.html#write-protect-notifications).

The r147 development REPL reproduced the old API's unknown-provider error,
then published the new open definition at generation 1 (`ok`, `publish`).
The preserved value and raw mapping still held 7, and the new provider reported
page 0 dirty. Explicit registry access avoids an unbound module variable when
only that definition is reloaded. This replay explicitly preloads the new
provider module: the bare compiled require path cannot discover that additional
feature by itself. It proves by-name definition replacement, not general bare
lazy loading or replacement of native direct callers. The ordinary dumped
runtime acceptance suite exercises the normal require/auto-selection path.
