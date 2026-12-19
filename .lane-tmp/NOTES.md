# vmproto1 notes
## Contract (decided from reading wf_bytecode_w_fast_run + dispatcher at ~32628)
Prototype loop `wf_vmproto_run(data,len,mem,depth,cdata,nconst)` replaces the call of wf_bytecode_w_fast_run
in the dispatcher when the mode word nl_vmproto_mode+0 is nonzero (set by builtin nelisp--vmproto-mode N).
Same return contract: -1 error, else pc<<17|sp. Unsupported op / non-fixnum => return state, the present
dispatcher continues (decline before the op runs). Extra inputs through the data block (nl_vmproto_mode):
+8 pc, +16 sp, +32 curfp(cell), +40 rare word (thread registry | pin control==2 | env+168 | env+112&(4|2^21)),
+48 table ready, +56 backward-branch budget, +64.. dispatch table (256 x 8, filled lazily at first entry).
Registers (all callee-saved or data, so scanned/irrelevant to GC; no Lisp word lives in a register across a call):
 rbx = operand stack pointer (next free slot, words live in the rooted mem frame = published sp),
 r12 = pc pointer, r13 = code base, r14 = mem base, r15 = data block, rbp = constants base.
Dispatch (3): movzx eax,[r12]; add r12,1; jmp [r15+rax*8+64].
Frame layout: the activation (mem frame, foot, cell) stays the present one; in-loop call/return not done (see report).

## Results (quick build NELISP_VMPROTO=1, bin/vp-; base = quick build of untouched tree, bin/base-)
Method: `LANE=$PWD .lane-tmp/meas.sh BIN CASE [1]`: pmcrun2 under setarch -R, taskset -c 24, N=100000 and 200000, per-trip=(I(200k)-I(100k))/100000.
Functions: .lane-tmp/fns.el (compiled by emacs-31.1, same bytes on both sides). GNU: `.lane-tmp/measg.sh CASE`.
 case1 empty trip (6 ops)  : present 149 | prototype 59-60 | GNU 110 | budget 80  -> MET
 case3 cons loop (12 ops, includes GC at default threshold, cons via the present allocator wf_bytecode_w_cons2): present 384 | prototype 184 | GNU 794 (GNU GC on) | budget 130 for the cons step alone
 case2 call0 (c2): present 1977 | prototype 2455 (WORSE: the call op declines, the loop exits and re-enters) | GNU 497 | budget 260 -> NOT IMPLEMENTED
 Correctness: 1,000,000 trips, gc-cons-threshold 20000, results equal to present loop (c1 1000000, c3 length 1000000 car 999999 last 0, c2 1000000).
 Cases 4 and 5 not started.

## Case 2 test function (corrected)
The earlier c2 callee was hand-written with arglist nil (not an integer argdesc), so the present loop took the slow call path (1977). Callee now compiled by emacs-31.1 (`#[0 ... ]`, lexical): present loop 668 per trip, GNU 325 (design said 712 / 343). Command: `.lane-tmp/meas.sh .lane-tmp/bin/base- c2`, `.lane-tmp/measg.sh c2`.
## In-loop call design (implemented in scripts/nelisp-vmproto.el, op 32 argc 0, op 135, ops 8..13)
Caller state record: 64 bytes on the machine stack per depth (r13 code base, rbp constants, r14 mem, rbx sp, r12 pc ptr, state ptr, rootstack next, callee footer). Depth counter at block+8. Activation: eval-depth word, N4 record (same 7 fields), root frame with magic header, nil clear, footer; cell+16=7 so the dispatcher reloads the frame on exit at any depth. Declines use the present reload protocol (frames live in memory); exit drops the records.
 vp3 (first in-loop call build): results equal to present loop for c1 c2 c3 c4(gc in callee, small threshold) cerr cthrow cquit (checks.sh), but c2 per-trip 1511 (present 668): the call still declines every trip (reason unknown, vp4 adds decline reason ids at block+2112, read through nelisp--vmproto-mode's return value).

## Correction (vp3 numbers were wrong) and bug log
- vp3's "case 1 = 59-60" was measured with two swapped compares: the back-edge budget (and with it the GC poll hand-off) was never executed. Fixed in e219ef435, then an imm8 bug (255 built as 127+128 with 128 = -128) made every backward branch exit; fixed in the next commit.
- vp7 (budget correct, poll hand-off every 255 trips): case 1 = 64 per trip (present 149, GNU 110, budget 80). cmd: `.lane-tmp/meas.sh .lane-tmp/bin/vp7- c1 1`. c3 = 189. c2 = 1084 (present 668): call arm no longer declines (decline reason stays 0), about 2 exits per trip remain, suspected varref (hm 772 not accepted) -> vp8.
- Exits and reason id: builtin nelisp--vmproto-mode returns reason + count<<8 (count = exits of wf_vmproto_run since the last (nelisp--vmproto-mode 5)).

## State at stop (vp9)
Measured (pmcrun2, CPU 16, two trip counts): c1 64 (present 149, GNU 110, budget 80); c3 189 (present 384); c2 1087 (present 668, GNU 325, budget 260) -> case 2 NOT met.
c2: the loop exits about twice per trip (2004 exits / 1000 trips); the last decline reason was id 201 (return at depth 0, expected once at function end), so the per-trip exit is not identified. The per-id counters returned garbage (id13=2^45, id104 pointer-like), which suggests the data block is overwritten or read at a wrong offset; treat the counters as unreliable.
checks.sh (20000 trips, gc-cons-threshold 20000): c1 c2 c3 results SAME as the present loop; c4 (garbage-collect in callee), cerr, cthrow, cquit CRASH silently in prototype mode (present loop fine). So the in-loop call path leaves a bad state when a callee runs a declined op at depth 1. Not fixed.
Counted (not measured) straight-line path, from objdump of the emitted text: call op 32 about 125-130 instructions (181 listed from the label to the dispatch jmp, minus about 54 of out-of-line decline stubs placed inside the range), varref 21, return 33, goto 12 including dispatch.
