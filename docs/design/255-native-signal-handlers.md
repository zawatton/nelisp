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
intentionally releases the whole registered range, as required by its lifetime
contract; callers needing guards beyond close should keep them outside it.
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
in the handler. A CAS retry is the sole internally generated loop; arbitrary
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
load cannot reproduce the HOST compilation environment: this optional raw-loader
module intentionally does not load the host compiler, assembler and link-unit
graph (nor require an installed GNU Emacs). It copies precompiled lists, so the
required pre-deployment ERT `generated-handler-matches-source`, `generated-byte-scan`
and stale-list rejection tests are the trust boundary there. This is a documented
limitation, not a claim of standalone attestation. Run the ERT file before formal
build and again against the final source tree. No external code is downloaded.
