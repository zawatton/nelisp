# sighand1 review · cc4d4fa0a

**Keep opt-in. Block GC dependence.** The r146 census makes image traversal a good target. A page
records a write, not whether its owner is reachable. Changing the OS detector cannot fix that
distinction.

Paths below use S for `lisp/nelisp-write-tracker-source.el`, T for `lisp/nelisp-write-tracker.el`,
GC for `scripts/nelisp-standalone-build.el`, and GNU for Emacs 31.1 `src/`.

## Mechanism and failure modes

- **Entry and return — sound for these bytes.** T:82–102 installs the Linux action with an 8-byte
  mask size. The adapter preserves RDI/RSI/RDX and loads RCX before fall-through. Disassembly of
  `lisp/nelisp-write-tracker-code.el:4–5` is consistent with Linux SysV entry RSP ≡ 8 mod 16, saved
  RBP, four argument pushes, 240 bytes reserved, RBX saved/restored, R12–15 untouched. Temporaries
  use pushes, no calls or red-zone spills. RCX/R11 can die at syscall. Linux preserves the
  interrupted red zone. Balanced RET reaches naked `mov eax,15; syscall` with the kernel frame
  intact. No evaluator, allocator or user-space locks in the leaf.
- **Compiler — useful restriction, incomplete guarantee.** `lisp/nelisp-signal-compiler.el:12–84`
  checks scoped forms, arities and literal syscall numbers before raw AOT, then unit metadata.
  Neither that nor regeneration equality (`tools/nelisp-signal-codegen.el:5–16`,
  `test/nelisp-signal-compiler-test.el:21–38`) excludes a backend-introduced indirect call or bounds
  stack depth. Gate decoded control flow, syscall sites and maximum stack including nested kernel
  frames. Trust only reviewed pointers and immutable published code. Raw mprotect is Linux-specific
  and can block. No portable POSIX async-safety claim.
- **Fault and recursion — conditional pass.** S:7–42 correctly filters ACCERR, range and REG_ERR
  write/non-fetch, sets the bit before granting RW and fails fatally on mprotect error. Require
  exclusive, stable RW mappings. No protected-phase check distinguishes another protection owner.
  SA_NODEFER plus empty mask permits nesting. Counter, state and prologue precede the guard, so
  damaged state or stack can recurse past it. Mask unrelated signals during handling and serialize
  transitions. Test read, execute, failed mprotect and nested delivery.
- **Lifetime — partial.** T:48–68,98–119,153–169 guards 128 KiB and restores action then per-thread
  stack before freeing. Other SA_ONSTACK users share the replacement. Refuse conflicts or coordinate
  them. Failed install rollback can strand mappings without a handle. Late unmap failure makes retry
  repeat earlier unmaps against possibly reused addresses. Track each completed step and quiesce
  handlers before release.
- **Chaining — unsafe for transparent use.** S:39–58 restores the action but tgkill delivers
  SI_TKILL at the handler PC. A returning handler can see a second real fault, consume SA_RESETHAND
  or leave protected pages without tracking. Close can overwrite its new disposition. The test
  repairs a hardcoded page (`test/nelisp-write-tracker-test.py:50–52,179–201`). For synchronous
  faults restore and return to refault with original context, or reject competing handlers. Preserve
  GNU `sysdep.c:1917–1962` stack-overflow discrimination and fatal GC policy. Default delivery can
  core with misleading context. exit_group(139) loses signal status and core. Tests disable cores
  (lines 25–27).
- **Threads and process lifetime — insufficient.** T:23–27,48–49 samples tasks once. A foreign fault
  takes process-wide default, possibly on an ordinary stack. Forbid thread creation or provide
  per-thread stacks/guards, atomic bit updates and parked epochs. Close before fork and image dump.
  A child inherits RO pages, action and stack with stale TID, even before a failed exec. Successful
  exec resets caught actions, mappings and altstack but preserves the mask. Reinitialize after load.
- **Kernel outputs — the proposed rule is right**
  (`docs/design/255-native-signal-handlers.md:134–142`). Stage then user-copy, or pre-dirty and
  unlock all outputs even on short/error returns. Test partial copies alongside EFAULT
  (`test/nelisp-write-tracker-test.py:153–168`).

## Implementation order and expected gain

1. **Establish the full-trace oracle first.** GC:6504–6511,9740–9757,11664 already has external
   marks like GNU `pdumper.c:5247–5277`. GNU rotates reachability bits each GC. Only proven cold
   leaves get shortcuts (`alloc.c:3982–3994`). Profile typed batches like `process_mark_stack` and
   `mark_stack_push_values` (`alloc.c:6482–6489,6619–6659`, GC:9876–9936). Expect fewer dispatches
   on hot edges, zero gain from duplicating bitmaps.
2. **Prove persistent edges in shadow mode.** Store the sole reference to X in a live image vector,
   collect twice without another store. Dirty-only loses X on GC2. Rooting all cached targets
   instead retains dead owners' children, changing weak removal and finalizer timing
   (GC:10129–10137,10300–10322, GNU `alloc.c:5684–5693,5920–5960`). Seed from full trace, refresh
   typed edges for every overlapping object including large continuations and reused holes
   (GC:6388–6391,6508–6527). Replay edges only for currently reachable owners, invalidate deletions
   and relocation, preserve weak fixpoint. Compare marks before sweep under root loss, cycles and
   mutation. Shadow costs time. Skipping clean traversal entirely needs a proven live closure.
3. **Make epochs fail closed.** Park all writers across snapshot, GC writes, refresh and rearm in
   both collectors (GC:12848–12872,13581–13617). Keep stacks and metadata outside protection. Treat
   a stack-scan read fault as fatal, never a dirty event (GC:12191–12193,12374–12392). Forbid GC on
   the alternate stack. T:131–150 permits disarmed queries and clears evidence before protection
   succeeds. Invalidate on any gap, include collector writes, rebuild by full trace or skip sweep.
   Safety only.
4. **Benchmark detectors before enabling skips.** Try Linux clear_refs=4 plus pagemap bit 55 first
   (process-wide reset, kernel write faults, procfs availability, remap/huge-page noise), Windows
   MEM_WRITE_WATCH at allocation plus GetWriteWatch with reset. Both avoid user handlers. All report
   pages, including non-pointer stores. Keep full trace on uncertainty. Linux arm64 needs page size,
   ESR, ABI and I-cache work for signals. Darwin needs its own trampoline, context and
   executable-memory policy (design:144–153).
5. **Enable only on measured wins.** Receipt `bench/selfgate/receipt.txt:263–274,281–282` reports
   +27 unsafe calls and a failed gate. Resolve before promotion. For 64 MiB budget 1.191 ms + 3.645
   µs per distinct page, about 4.84 ms at 1,000 or 60.9 ms dense, plus lookup, replay and rescan.
   Measure sparse random VMA splitting too. Eliminating all 68–97% image work gives at most 3.1–33×
   on marking alone. Require identical semantics and compare total mutator plus GC time and tail
   pauses against full trace and GNU on the same workloads.
