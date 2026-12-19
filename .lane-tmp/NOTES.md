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

# vmloop1 R1 plan (2026-12-19)
## Prepared bit
Byte-code object = vectorlike kind 17, header word at fn-6: bits 0-5 kind, bit 6 (64) = AOT-registered (set by scripts/nelisp-aot-bytecode.el:1360, tested at standalone-build.el 28988, 29816, 30709 and vmproto.el:223),
bit 7 (128) = SPARE for kind 17, length = hdr>>8. New bit: header bit 7 (128) = "prepared" (passed wf_bytecode_verify_run). Fresh objects (nl_alloc_record*) write a whole new header, so the bit starts clear;
a copy (copy-sequence) allocates a fresh header too (40679). GC mark/compaction/relocation copy the header word unchanged and decode it with logand 63 / sar 8 only (13845-13860, 10347, 10462).
## Audit of header-word readers (file:line in scripts/nelisp-standalone-build.el unless noted); none looks at bit 7 of a kind 17 header
- kind decode, all masked with 63: 7488, 10987, 20206, 22375, 23104, 27355, 28820, 29036, 29302, 29787, 29811, 30671-30688, 35487, 35556, 35684, 36267, 38712, 43046, 43266, 75382, 75637, 77428; lisp/value-layout 133/143.
- 23041 masks 127 and tests ==22 (tables), not kind 17.
- length reads (sar/shr 8): 7513, 7516, 28988, 29189 (id = (hdr>>8)&255, subr only), 35749, 77105; bits 6/7 are below bit 8.
- full-word compares: 36000 and fxir-native 806 (== 1047, kind 23), 77153 (&255 == 12: frames), 72895/72941 (frames, kind 12), 28851/30118/30159/30174/30193/30549/30608/37153/44550/74216 (symbol/cell flag masks, other kinds).
- subr descriptors read hdr>>33, hdr>>8 (kind 20 only): 29196, 49457, 49494, 75255, 75385, 75412, 76021, 76985, fxir-native 1588/1697, fx-call-primitives 2160.
- bits 6/7 of vectors/tables are FX watch flags (18637, 36064, 36106, 43580): not kind 17; nl_word_data (7492) returns 0 for kind 17 before looking at them.
- AOT code touching kind 17 headers: nelisp-aot-bytecode.el 1359-1360 (sets bit 6 with a u8 read-modify-write of byte 0: keeps bit 7), 1486.
Result: bit 7 is safe.
## When set / cleared
- Set by `wf_vl_prepare' (verify ok -> byte 0 |= 128): (a) in the bake, for every byte-code function reachable from a symbol function cell (mapatoms) before the dump is written; (b) lazily, when the runtime switch is on and the fast loop is about to be entered for a first frame whose function has no bit.
- Never cleared in R1 (cleared by writing a new header only). Code string / constants aset after the check: section 6 point 2 is NOT in R1 (see report).
## Runtime switch
(nelisp--vmproto-mode N): word nl_vmproto_mode+0, default 0 = present loop. In execute_frame the gate becomes: mode=0 or fn not ready or frame not the activation's first frame -> wf_bytecode_w_fast_run (present loop); else wf_vmproto_run. fn comes through a new 15th parameter VFN of wf_bytecode_execute_frame (0 when unknown). The prototype call arm declines unless the callee header has bit 128.
## R1 results (quick build r1-, commits 5a9d44b30 8e0520e45 + the PRE-parameter fix)
- execute_frame is at the 14-argument limit of the compiler (:too-many-args); the function word travels in PRE (low bits 110 = fn word, else a real cell address); decoded only in the mode-on gate and in prez.
- switch off vs base (cx/vmproto1 base-), `LANE=$PWD .lane-tmp/meas.sh BIN CASE`, delta I200k-I100k: c1 14,910,936 vs 14,909,517 (+0.010%); c2 66,834,439 vs 66,833,279 (+0.002%); c3 38,424,383 vs 38,423,206 (+0.003%).
- mode 1: c1 65/trip, c2 670 (unchanged, call arm still exits), checks.sh 20000 trips gc-cons-threshold 20000: c1 c2 c3 c4 cerr cthrow cquit all SAME.
- bit test .lane-tmp/bit.el: prepared-p 0 -> prepare 1 -> 1; make-byte-code 0; make-closure 0; copy-sequence of byte-code signals an error here (no copy exists).

# vmloop1 R1b/R2 state (2026-12-19, turn limit reached once)
## Item 1: calls stay in the loop (committed, build m1 pending)
Cause of c2=670: the proto call arm declined (reason 11) on an unprepared callee; the present loop then ran the whole rest of the trip, calls included, without execute_frame, so nothing ever prepared the callee (nelisp--vmproto-mode 5 then 1000-trip c2 gave 16 exits, reason 11, callee unprepared).
Fix: call arm jumps to stub c-prep: calls wf_vl_ready2 (checker + prepared bit), then re-runs the call op; refusal declines (reason 11) once. wf_vl_ready2 keeps a 256-slot refusal table (block +6144, key address bits 4..11): refused object costs one load+compare, no re-check. Stale/colliding slot = skip only, never an unchecked run. Gate in execute_frame also uses wf_vl_ready2. Emitted stub disassembled (objdump) and matches: sub rsp,16; mov rdi,rsi; call; add rsp,16; test eax,eax; je dx11; sub r12,1; dispatch.
Relaxation of "first frame only": not done (c2 does not need it). Limit: after an exit at depth>=1 the rest of that activation runs in the present loop.
## Item 2: the 27 unprepared named functions (cmd: .lane-tmp/lost2.el / lost3.el / lost4.el with target/nelisp --cold-load-from build/nemacs-runtime.dump)
After the round trip: 11,468 named, 11,437 prepared, 26 unprepared without reinit (27 with nemacs-runtime-dump-reinit, which redefines system-name). 10 = refused at bake (checker code 2, old dynamic binding): nelisp--path-split nelisp-current-buffer nelisp--fx-env-ok-p nelisp--fx-macros-used nelisp--prn-chunks-add nelisp--fx-arglist-shape nelisp-cl-macros--struct-lookup-slots nelisp--fx-special-p nelisp--prn-chunks-string nelisp-stdlib--digit-value. 16 pass the checker but carry no bit: 9 nemacs-runtime-dump-reinit* functions, custom-initialize-reset, custom-handle-keyword, custom-add-to-group, do-after-load-evaluation, substitute-in-file-name, set-default-toplevel-value, (system-name is redefined at reinit). Cause not proven: they are defined/redefined after the bake's prepare pass or are not byte-code objects at that moment; they get prepared on first call now. Wrong bit: all 11,437 prepared objects re-verify OK after the round trip (lost4.el: prepared-but-reverify-fails=0); the dump copies headers verbatim. A wrong bit can only come from aset on a prepared code string/constants (R3), not from the dump.
## Item 3: counting build
NELISP_OPCOUNT=1 quick build -> bin/cnt- (batch loop bypassed, every op through the full arm, counters at block+4096, read with (nelisp--vmproto-mode (+ 1000 op))). Dump for it: .lane-tmp/tmp/cnt.dump (bake cmd in job bakecnt). Workloads .lane-tmp/wl/{init,org,compl,fl}.el (synthetic).
## Item 1 result (build m1, commit "call arm prepares ...")
c2 mode 1: 288 per trip (mode 0: 668); cmd `LANE=$PWD bash .lane-tmp/meas.sh .lane-tmp/bin/m1- c2 1` (mode 0: ... c2 0). c1 65 vs 149, c3 189 vs 384 (same build, same cmd with c1/c3).
checks.sh (MCPU=17 bash .lane-tmp/checks.sh .lane-tmp/bin/m1- 20000): c1 c2 c3 c4 cerr cthrow cquit all SAME (callee GC/error/throw/quit at depth 1 no longer crash).
## R2 opcode table (counting build cnt-, workloads .lane-tmp/wl/*.el, totals init 169,519 / org 22,822,842 / completion 8,945,640 / font-lock 12,358,420 executed ops; mean of the four shares)
constant 14.8, goto-if-nil 9.0, dup 8.0, stack-ref1 6.9, call 6.9, stack-ref(byte, op 6) 4.9, stack-ref2 4.5, car 3.8, return 3.4, goto-if-not-nil 3.0, cdr 2.9, goto 2.7, stack-set 2.6, stack-ref3 2.5, stack-ref4 2.0, varref 1.7, goto-if-nil-else-pop 1.6, discard 1.3, stringp 1.3, stack-ref5 1.25, consp 1.1, discardN 1.1, eq 0.9, lss 0.8, add1 0.8, cons 0.75, symbolp 0.7, aref 0.6, eqlsign 0.5, goto-if-not-nil-else-pop 0.5, switch 0.5, memq 0.4, min 0.4, diff 0.4, nth 0.4 -> 95.0% (cum). Present-loop handlers cover: constant dup stack-ref1-5 call(0 args) return goto goto-if-nil stack-set varref(plain special fixnum) discard add1 lss cons.
Group A emitted (build m2): op 6 stack-ref byte, 61 eq, 63 not, 132/133/134 branches, 182 discardN; disassembled and compared before the build.
Not yet: car cdr stringp consp symbolp aref eqlsign min diff nth memq switch (need tag/layout checks), call with arguments (R3).
## Group A result (build m2; cmd `LANE=$PWD bash .lane-tmp/meas3.sh .lane-tmp/bin/m2- gN MODE`, functions .lane-tmp/fns3.el from emacs-31.1)
g1 (not, eq, goto-if-nil) 407 -> 135; g2 (else-pop jumps) 409 -> 151; g3 (stack-ref byte, eq, not, discardN) 1374 -> 377; g4 (goto-if-not-nil-else-pop) 306 -> 111. Results equal in both modes. c1 65, c2 288, c3 189 in mode 1 on m2; checks.sh all SAME. Mode 0 rows on m1: c1 149, c2 668, c3 384 (unchanged from base).

## Group B (build gb1, commit "vmloop1 R2 group B")
Handlers added in scripts/nelisp-vmproto.el: car 64, cdr 65, consp 58, stringp 59, symbolp 57, eqlsign 85, gtr 86, leq 88, geq 89, sub1 83, plus 92, diff 90, max 93, min 94, nth 56, nthcdr 155, memq 62, aref 72 (vectors kind 8 not length 7/8, unibyte strings). lss/add1/cons were already there.
Layout sources: tags word&7 (2 cons: car w-2, cdr w+6; 4 string; 6 object, header w-6, kind hdr&63, length hdr>>8; 0 legacy view; odd = immediate, nil 3, t 7, fixnum word&3==1): lisp/nelisp-cc-fxir-native.el:547-548 (car/cdr), 563-568 (consp), 590-592 (symbolp), 604-606 (stringp), 618-660 (min/max/memq/nth/aref), nc_pred6 1922-1935, nc_memq_fast 1953, nc_nthcdr_fast 1969, array-fast 462-500, nc_aref_fast 1847-1873 (unibyte string: length [w-4]&2^63-1, flag = sign of [w+4], data pointer [w+20]). Present loop: scripts/nelisp-standalone-build.el wf_bytecode_w_fast_run 31408-31730, wf_bytecode_predicate 28082, wf_bytecode_w_memq_fast 28601, nth/nthcdr_fast 28669/28685.
Rules: every handler declines (jump to exit1) before rbx or memory changes; positioned symbols (kind 19) decline in symbolp and eq (present loop declines them too); a multibyte string, a legacy view (tag 0), a non-symbol element in memq, n outside 0..4096 decline.
FIX of group A eq (61): it compared words only; the present loop declines on tag 19 and views. New eq: equal words -> t, both odd -> nil, else cold stub: tag 0, string (tag 4) or kind 19 decline, otherwise nil (wf_bytecode_w_eqw/eqv).
Emitted forms were disassembled (.lane-tmp/dh.py h61 h63; h64 h135) and checked (cmp64 reg,rm computes rm-reg; cmov condition per op) before the build.
Checks: `MCPU=17 bash .lane-tmp/checks.sh .lane-tmp/bin/gb1- 20000 300` -> all 7 old cases and 21 edge functions (e-*, .lane-tmp/gen4.el -> fns4.el, run4.el: nil, wrong type, fixnum overflow +-2^61, bignum, float, out of range, multibyte string, unibyte non-ASCII, vectors of length 7/8, bool vector, dotted list) SAME in mode 0 and 1. Edge functions are not vacuous: reason/exit counts show thousands of declines; bench functions exit 3 times per 300 trips.
Per-trip instructions (cmd `LANE=$PWD bash .lane-tmp/measall.sh .lane-tmp/bin/gb1- .lane-tmp/res-gb1`; each row = whole loop incl. the 6-op loop overhead; b0 = loop with no op):
 row       mode0 mode1 GNU31.1
 b0          263    94   165
 car         318   109   189
 cdr         317   109   189
 consp       333   109   188
 stringp     354   109   188
 symbolp     346   117   188
 aref vec    465   139   218
 aref str    416   140   234
 =           328   123   215
 >           329   123   217
 <=          328   123   217
 >=          329   123   217
 1-          307   105   187
 +           311   122   220
 -           337   122   220
 min         323   121   217
 max         320   121   215
 nth         329   119   205
 nthcdr      317   109   189
 memq        395   175   276
 eq          385   116   203
No row above GNU. (lss/add1/cons/switch not re-measured.)
## Item 2 switch: left to the present loop (no handler, op 183 exits before any effect). Reason: the jump table is a hash table that aset/puthash can change after the check; a run-time check would need the hash lookup in asm. Cost: each switch executed leaves the loop and re-enters (about 0.5% of executed ops); not measured.
## Not done: item 3 (calls with arguments, &optional/&rest, varbind/unbind/varset, design note), mode 0 +0.3% re-measure of c1-c3 on gb1 (group B only adds handlers to the loop text; execute_frame is unchanged since R1b).

# vmloop1 R3 design note (calls with arguments, 2026-12-19)
- Where arguments live: the caller's operand stack holds `fn a1..an` (fn at rbx-8-8n). The call copies a1..an into slots 0..n-1 of the callee's root frame (r11+32, all slots pre-cleared to nil) and sets the callee sp to r14+8*isp, isp = maxargs+rest (= n for the exact case). The caller's operand words are left in place (stale, below the saved sp, inside a rooted frame).
- Saved caller state: the 64-byte machine-stack record keeps the caller's sp as rbx-8n (address of the function slot + 8), so the return handler (op 135) is unchanged: it stores the result at [saved sp - 8] = the function slot and resumes with sp = saved sp. Footer+8 (the present loop's fi) and the N4 record (src<<16 + argc) are written with the same rbx-8n, so the present loop reads the same state after an exit.
- What the collector sees: no Lisp word lives in a register across a call. The arguments are copied before the callee runs; the &rest list is built by wf_vl_rest (compiled Lisp, conses onto the nil in the callee frame's rest slot) after the frame is committed, so the partial list is rooted by the frame. argc travels in xmm0 (a raw integer, caller-saved: spilled around nl_n4_state and nl_eval_depth_limit).
- Exit at depth >= 1: unchanged from call0. Footer fields (fi, resume pc, code, constants, ref=3) and the N4 record describe the callee, so the dispatcher reloads from cell+16=7 and the present loop finishes the activation and returns to the caller with the result in the function slot. Nothing about the arguments is needed after the copy.
- 14-argument limit of execute_frame: not touched. No new parameter: the foot at depth 0 travels through the data block (+2128, written in the gate form), at depth >= 1 it is record+56.
- Fixed argc 0..5 (ops 32..37): exact template word compare ([fn+10] == 1+(n<<10)+(n<<2)) and stack size >= n. Everything else (optional, rest, arity errors) jumps to op 300, the general arm: template decoded (mandatory, rest bit, maxargs, bits above 15 refuse), wrong arity or stack too small declines before any effect so the present path signals.
- Depth limit: rec >= 100 calls nl_eval_depth_limit; rec >= limit declines (present path signals the same error at the same depth), otherwise the call stays in the loop. The N4 depth (32768) and root stack checks stay.
- varset 16..21/22, varbind 24..29/30, unbind 41..45/46: handlers call wf_vl_varset / wf_vl_varbind / wf_vl_unbind (Lisp, copies of the present arms: plain special only for varset; frame_aux + wf_bytecode_w_lean_bind for varbind; wf_bytecode_w_fast_unbind for unbind, inline cleanups stay with the present loop). Return at depth >= 1 of a callee that made a binding block still declines (203: footer ref != 3), so the present loop does the return and its unwinding.

## R3 state (build r3a, one build for items 1-4; quick build, cmd .lane-tmp/qb.sh r3a)
Code: ops 32..37 fixed argc (vmp--emit-call), op 300 general arm (optional/rest), varset/varbind/unbind handlers, eval-depth >= 100 stays in loop via nl_eval_depth_limit. Helpers wf_vl_varset/varbind/unbind/rest in standalone-build.el. Emitted forms were disassembled (dh.py h33, h300, h24, h41): found and fixed a sign error in the argument copy before the build.
Checks: `MCPU=17 bash .lane-tmp/checks5.sh .lane-tmp/bin/r3a- 3000` (cases from gen5.el -> fns5.el, run5.el): 18/18 SAME mode 0 vs 1 (fixed args 1-3, optional, rest with gc-cons-threshold 20000 and garbage-collect inside callee, wrong arity errors, varbind/varset, error/throw/quit inside bound region at depth 1 and 2, recursion 90/500/1200 and past the limit). Old checks.sh 28/28 SAME.
Per trip (loop included; `bash .lane-tmp/meas5.sh BIN CASE MODE`, measg5.sh for GNU): ca1 479/303/372, ca2 814/347/449, ca3 909/387/512 (mode0/mode1/GNU).
Not done: budget 290 for the 2-arg call not met (347 incl. loop, callee (+ a b) and the caller's argument pushes; GNU 449: below GNU). Not measured: mode 0 +0.3% (execute_frame changed only by one extra store in the gate form), tier-check, the 1e6-trip par row, share of opcodes in the fast loop (needs a counting build), callee returns that made a binding block exit the loop (203), ops 38/39 (call with >5 args).

# Item 1: share of executed opcodes in the fast loop (build cnt2 = NELISP_OPCOUNT=2, commit e248eb8ba, dump .lane-tmp/tmp/cnt2.dump)
Cmd: `LANE=$PWD bash .lane-tmp/wl/run2.sh` (job wl2b; outputs .lane-tmp/tmp/wl2-{init,org,compl,fl}.out; table by .lane-tmp/tmp/table1.txt). Switch on (mode 1). present = ops run by the full arm of the present loop, fast = ops run by the asm loop (a declined op is counted once, in the present loop). Each present-loop op is charged to the last exit key (op byte, reason id); key (255,254) = gate refused: callee unprepared; (135,201) = return at depth 0, i.e. everything that runs in the present loop after the end of a fast activation and not re-entered (stale charge, see below).
| input | fast ops | present ops | share in fast loop |
| org | 2,265,884 | 20,557,066 | 9.9% |
| completion | 280,162 | 8,665,525 | 3.1% |
| font-lock | 3,296,680 | 9,061,843 | 26.7% |
| init | 85,703 | 83,865 | 50.5% |
Present-loop ops by cause (percent of present ops):
 org: (135,201) 47.6, unprepared (255,254) 31.6, call ops 32/33/34 reasons 5/7/8 (callee not byte code = builtin/subr/native) 15.2, switch 183 0.6, others <1 each
 compl: (135,201) 96.0, unprepared 1.1, op 67/162/38/64 (exit, no stub reason: unsupported op 67 = ?, 162, 38 = call with 6+ args) ~2
 fl: calls 33 reason 7+8 and 34 reason 7+8 and 32, 33 reason 5: ~58 (builtins), (135,201) 29.6, op 162 2.0, aref 72 reason 0 (non-vector, e.g. multibyte string) 1.8, op 8 reason 104 (varref not plain) 1.4
 init: calls to builtins (33/7,8 + 32/5 + 34/8 + 33/5) ~55, op 8 reason 104 10.3, (135,201) 10.2, unprepared 4.9, op 78 (reason 0) 4.7, aref 4.3
Reason ids in the call arm: dj numbers in emit order: 5 = function word is not byte code and not a symbol (a Subr object), 7/8 = symbol whose function cell is not an object / is not byte code. So 5, 7 and 8 are all "callee is not byte code".
Reading of the stale charge (135,201): the gate (`foot` word = 3, first frame only) refuses every activation that a present-loop activation starts by itself (calls made by the present loop never go through execute_frame), and the present loop's callers (unprepared functions, activations resumed after an exit at depth >= 1) stay in the present loop; their ops are charged to the last key. The exact split of that bucket between "gate refused because foot != 3" and "not entered from a builtin" is NOT measured (only ready=0 has its own key).
Caveat: call ops re-run after c-prep count twice in the fast count (first calls only, small).
## Not built / untested: patch6 (builtin calls stay in the loop)
.lane-tmp/patch6.py applied to scripts/nelisp-vmproto.el and scripts/nelisp-standalone-build.el: ops 32..37, callee not byte code -> label c-bi_N: save block words +8 +32 +2128 +56 +24 +40 on the machine stack, call wf_vl_callb (= wf_bytecode_call env mem sp argc cell 0; 0 done, 2 declined, else signalled), restore (block +40 is OR-ed), rc 0 -> rbx -= 8*argc; rc 2 -> exit1 reason 12; signalled -> exiterr (returns -1: dispatcher takes done 4). Assembled with emacs-31.1 and disassembled to the extent of label presence only; NOT built, NO checks run. Risk to test: nested loop entry from mapcar-into-byte-code (block words restored), error/throw/quit/gc inside builtin at depth 1 (checks.sh cerr cthrow cquit c4, checks5.sh).

# Items 1-3 results (build cnt3 = NELISP_OPCOUNT=2 on commit 32c8dfc19; dump .lane-tmp/tmp/cnt3.dump)
Cmds: `LANE=$PWD bash .lane-tmp/wl/run3.sh CPU org:1 ...` (WL_MODE = runtime mode; outputs .lane-tmp/tmp/wl3-{org,compl,fl,init}-m{1,2}.out); checks: checksm.sh / checks5m.sh (M2=mode), checks6.sh (new builtin/redefinition cases, modes 0/1/2).
Mode 2 = fast loop also entered at any frame whose function is recovered by `wf_vl_frame_fn` (caller's function slot via footer +0/+8, code and constants words must equal footer +24/+32, function prepared; verifies on demand). What is live at that boundary: the gate runs between two ops of execute_frame, all operand words are in the rooted frame (mem), registers are reloaded from the frame by the fast-loop entry; depth 0 of the loop = the current frame, so its return declines (201) and the present loop pops it, then the next gate entry resumes the caller's frame. The collector sees only the rooted frames and the 64-byte machine-stack records, as before.
## Share of executed opcodes in the fast loop (fast/(fast+present))
| input | mode 1 | mode 2 |
| org | 10.4% (2,378,041 / 20,445,253) | 89.9% (20,511,414 / 2,311,982) |
| completion | 3.5% | 94.0% (8,405,784 / 540,476) |
| font-lock | 31.6% | 92.0% (11,375,485 / 983,551) |
| init | 70.7% | 85.5% (145,395 / 24,746) |
## Split of the present-loop ops, mode 1 (percent of present ops)
org: non-first frame 96.1% = gate would have accepted (function prepared, recoverable) 27.5, not eligible (function unprepared or not recoverable) 59.8, non-starter op 8.9; first frame no function word (callback cell/PRE=0) 2.5; first frame unprepared 0.3; exit 135/201 0.3.
completion: non-first 99.2% = eligible 92.5, non-starter 6.5; first frame no function word 0.4.
font-lock: non-first 95.3% = eligible 65.3, not eligible 23.4, non-starter 6.6; 135/201 first frame 2.1; unprepared first 0.8.
init: non-first 64.9% = eligible 55.6, non-starter 9.3; first frame: 135/201 8.7, non-starter 7.0, unprepared 6.1.
So the "135/201" bucket was mostly NOT a gate refusal on the first frame: it was every op in a frame pushed by the present call arm (foot[0] != 3), 95-99% of present ops. Frames pushed by the present arm: org 606,881; compl 109,248; fl 119,124; init 219. Fast-loop exits at depth>=1: org 10,915; fl 27,907.
Entry signature of the activation (bits: 1 initial-args, 2 initial-frame, 4 initial-words, 8 outw, 16 pre, 32 pre is a function word): org ops are in sig 57 (words+outw+fn pre, 22,994 acts) and 31 (5,166 acts), 60 (frame+words... 48,472); the entry kind is thus mostly calls with a function word; callbacks without function word (first-no-fn) are 2.5% (org) of present ops.
Unprepared functions (org, mode 1, ops run in the present loop under an unprepared function; checker code 0 = accepted, only never prepared because the present arm does not prepare): org-element--deferred-resolve 4.2M ops, org-element--property-idx 1.0M, avl-tree--enter-balance, org-parse-time-string, org-element-timestamp-parser, org-element--object-lex, org-add-props, org-element--properties-mapc, org-element--collect-affiliated, org-element-headline-parser ...; refused by the checker (code 2): one anonymous closure, 55,746 calls. Full list in wl3-org-m1.out (UNP lines).
Mode 2 remaining present ops (mode 2, top causes): org first frame without function word 22%, switch (183) 13%, 135/201 10%, non-starter 7%, op 50/8-104/73 ~5% each; compl: non-starter 20%, ops 159/71/162/38 ~8-15% each; fl: 135/201 first frame 18%, op 154 12%.
## Correctness of mode 2 (build cnt3; counting mode 2 bypasses nothing: the fast loop runs)
checks5m.sh M2=2 (3000 trips): 18/18 SAME vs mode 0. checksm.sh M2=2 and M2=1 (20000 trips, 300 for edge functions): 28/28 SAME each. checks6.sh (20000 trips, gc-cons-threshold 20000): builtin error/throw/quit at depth 1 and 2 (condition-case/catch in the caller), garbage-collect inside builtin callee, mapcar/sort/maphash/apply into byte code that calls builtins, builtin that changes the dynamic binding (set 'sym), fset of the running function's symbol (recursion at depth 30 with the symbol redefined at the bottom; function that redefines itself mid-loop): SAME in modes 1 and 2 vs mode 0. cb-gc with 20000 trips times out (300 s) in all modes, so it was checked with 300 trips only (SAME, 16500).
Not done: the counting build has no GC stress beyond gc-cons-threshold 20000; the plain (no counters) build, the item 2 run on it, the instruction totals, aset protection (vmsafe lane).
# vmsafe item 1 (cnt2 build + cnt2.dump, from vmloop1; before the builtin-call fix)
Cmd: `LANE=$PWD bash .lane-tmp/par.sh TAG BIN DUMP CPU MODEFILE` (runs tools/ai/selfgate/run-par-dump-rows.py with --load-source MODEFILE; mode1.el = `(nelisp--vmproto-mode 5)(nelisp--vmproto-mode 1)`, mode0.el = mode 0). Evidence: .lane-tmp/ev/c2off, c2on (summary.json).
Result: switch off 534/542, switch on 534/542. Failing set identical in both: par-alloc-gc-words par-bytecode-image-after-load par-native-comp-startup-cache par-nested-env par-nested-env2 par-r5-identity par-r96-checker-launch par-startup (the counting build adds the non-r159 ones). Output and exit code of every one of the 542 rows is identical between the modes (python compare of summary.json actual/exit): NO row differs, so no fast-loop defect and no fix patch from item 1 on this build.
Proof the mode is on inside a loaded row context: with cnt2- and the same --load-source mechanism, `(nelisp--vmproto-mode 1)` after 3000 calls returned 4352 = reason 0 + (17<<8): 17 loop exits counted since the mode-5 reset, i.e. the fast loop ran. NOT done: the same probe inside a par row itself (the row files are fixed); the r3a runs (jobs r3off r3on) and the GC runs (g0 g1, gc-cons-threshold 20000, 178 buffer/closure/hash/bind/byte/gc rows) are pending when this was written.
r3a dump: baked here with `CPUS=4,5 bash .lane-tmp/bake.sh r3a` (r3a- binary copied to .lane-tmp/bin).

# vmsafe results (r3a- + r3a.dump baked here; cnt2 earlier)
Full par set on r3a: switch off 536/542 (fail: par-native-comp-startup-cache par-nested-env par-nested-env2 par-r5-identity par-r96-checker-launch par-startup), switch on 535/542: ONE DIFFERENCE, par-alloc-gc-words (row par-alloc-gc--intern-obarray, third field: allocation over 64 trips must be <= 0 bytes beyond the n=0 run). Mode 1 allocates +136 bytes per activation of the 64-trip run (472 vs 336), each time (3 repeats), only for that function: (lambda (n name) (while .. (setq value (intern name obarray) ..))) byte-compiled and called through (apply fn n args). Same in the GC run (g1). Not reproduced with constant-name / obarray forms (.lane-tmp/alloc1.el, alloc2.el: equal in both modes). Cause NOT found; suspect the exit path of the 2-argument builtin call (op 34, reason 5) at depth 0 allocating once per activation. cnt2 run: no difference (the row passed there), so it may come from the r2/r3 call arm (new since cnt2) -- needs a run with r3a vs. cnt2 comparison. Command: `PATTERN=par-alloc-gc-words.el bash .lane-tmp/par.sh X BIN DUMP CPU MODEFILE`, repro .lane-tmp/agw2.el.
GC rows (gc-cons-threshold 20000, 89 rows of buffer/closure/hash/bind/byte/gc names, job g0/g1): mode 0 89/89, mode 1 88/89 (same single row).
Item 3: writers found: bf_aset_string_write_status (all aset on strings, incl. fillarray/store-substring/subst-char-in-string inplace which go through aset), bf_clear_string_bytes_w (clear-string), nothing else writes string bytes (grep ptr-write-u8 on string data: only these). Vectors: aset via wf_dirty_fx_vector / nc_aset_fast (native row, FXIR inline) / present loop op 73. Aset on strings is fixed width (bytes only; length/tag/pointer never change). NOT implemented: no flag location found that is audited: string header +16 is the interval word (GC-marked), +0/+8 carry length/unibyte sign (readers all test `<0`, so -2 in +8 for "used as code" looks usable but unaudited and a view's data pointer -8 is not a back pointer). Cheapest safe rule proposed: flag in header +8 (-1 -> -2) at prepare; writer funnel tests it (load+test+jcc, 3 instr, not 2); slow path sets G (block word) and block+40 := 1; gate refuses all entries when G != 0; c-bi return in the fast loop must test block+40 (patch6 does not: a builtin aset of the running function's own code continues unchecked). Row test/par-vmloop-code-change.el/.gnu written (GNU 31.1 output; r3a matches in both modes; varref of a non-symbol constant is skipped: GNU gives nil, NeLisp void-variable, in both modes).

# vmsafe item 1 as built (commit 9422665f6): mark = string header +8 = -2
Layout: string header +0 chars|mark bit 63, +8 byte size (>=0 multibyte) or negative = unibyte (-1), +16 intervals, +24 data. Code strings are unibyte, so -2 stays negative.
## Audit of readers of header +8 (scripts/nelisp-standalone-build.el unless noted); every one tests the SIGN only, none compares with -1
lisp/nelisp-cc-string-blocks.el:165 (nl_string_nbytes), 194 (kind), 196 (capacity), 394 (store_view); standalone-build 7533, 17559, 23757/23771/23787/23833, 24420, 25305/25328, 28194, 28768, 29609, 30328, 30525/30634/30640, 30855, 32923, 33109, 38761, 40101, 40156, 40170, 76127/76142/76154/76172; lisp/nelisp-cc-fx-call-primitives.el:113, 1741, 1960; lisp/nelisp-cc-fxir-native.el:1853; scripts/nelisp-aot-bytecode.el:1298; boot-image 997 (symbol/boot header, not strings).
Writers of +8 on an existing header: nl_string_write64 off 8 and nl_string_write8 (lisp/nelisp-cc-string-blocks.el, representation rewrites: now keep -2 for unibyte, trip the loop off on change to multibyte); clear-string (standalone-build 21824, writes bytes: now trips first); read-file-maybe-raw (50905, fresh string only). Fresh headers (nl_string_new, copy-sequence, substring, concat) get -1: a copy never carries the mark.
Dump writer (6159) copies header +8 verbatim, so -2 survives a dump together with the kind-17 prepared bit (header bit 7); the loader uses the header area as written. GC mark uses bit 63 of +0 only (nl_string_mark). No inline native-row path writes string bytes (fx-call-primitives ptr-write-u8 sites are gap buffers).
Not covered by grep (named differently): any reader that loads +8 into a variable not called s/sb/h/hdr/header. Say so.
## Rule as built
wf_vl_ready (the only place that sets bit 128) refuses a code word that is not a unibyte header string and writes -2 before the bit. Funnel bf_aset_string_write_status and clear-string call wf_vl_code_string_p (tag 5/14 box or string word, bit-61 view: one read of header+8; legacy capacity: nl_string_view_header) then wf_vl_trip: G = block +2144 := 1, rare word block +40 := 1. Gate (both execute_frame forms) refuses when G != 0 (after the mode test, so mode 0 pays nothing); wf_vl_ready returns 0 for new objects when G != 0. Running fast frames test +40 at calls, return (135), backward jumps, and now after a builtin returns in c-bi (vmproto.el). Query: (nelisp--vmproto-mode 6) returns G (and sets mode 6, which behaves as 1).
Cost: aset on a string pays the call + tag test + one header load (funnel, not the VM loop); VM loop: no new instruction except the c-bi return cmp/jne.
## Constants vector, handler by handler (reading, no mark needed)
constant ops 192+: push only. varref 8..13: word&7==6, header&831 in {4,516?no:4,772}, value &7 class test (new: see item 2); varset: wf_vl_varset checks word&7==6, header mask 36671 == 4; varbind: wf_bytecode_w_lean_bind checks name&7==6 and header mask; call arms 32..37: function word from the STACK, &7==6, >=4096, kind 17/4 else c-bi. Words with &7==6 below 4096 cannot be Lisp values (not checked, same assumption as the rest of the runtime). Vector length cannot change by aset, so indices checked by bcverify1 stay in range. Open: aset on the byte-code object's own slots (code/constants pointers) -- to be tested in the build.
## Item 2 cause (r3a, .lane-tmp/agw4.el): (setq value obarray) alone (vD) allocates +136 in mode 1 at n=1, 64 (mode 0: none; n=0 none; (symbol-value 'obarray), (intern name), car-safe: none). The fast loop's varref declined every non-fixnum value (reason 104), so the first trip left the loop and the full arm of the present loop allocated 136 bytes once per activation (constant for n 64/640/6400: 144 -> 280 in agw3.el). Fix: varref pushes fixnums, &7=2/4 words and object words that are not the uninterned unbound marker (kind 16), like wf_bytecode_w_fast_run; views and 0 still decline.

# vmsafe results, build v1 (commits 9422665f6 item 1, item 2 on top; dump .lane-tmp/tmp/v1.dump; quick build + bake.sh, CPUS 4,5)
- Bake: "prepared 15494 byte-code objects, 10 rejected".
- Item 2: `bash` agw4.el (cold-load v1.dump, mode 0/1): vD, v0 now identical in both modes (600/600 at n=1,64; was +136 on r3a). Fixed by the varref change; trip counts 64/640/6400 were constant +136 before (agw3.el on r3a: 280 vs 144), i.e. per activation, not per trip.
- Item 1: test/par-vmloop-code-change.el (14 rows incl. 5 invalid-byte cases) matches GNU 31.1 in mode 0 and 1; test/vmloop-self-modify.el (depth 1 callee writes caller code, depth 2 inner and outer code, gc inside) identical to GNU in mode 0 and 1; in mode 1 G is set afterwards ((nelisp--vmproto-mode 6) -> t), mode 0 nil. Cmd: `bash .lane-tmp/sm.sh BIN DUMP CPU MODE`.
- Full par set (par.sh, mode0.el / mode1.el): switch off 537/543, switch on 537/543, identical failing set: par-native-comp-startup-cache par-nested-env par-nested-env2 par-r5-identity par-r96-checker-launch par-startup (the six already failing before). par-alloc-gc-words passes in both modes.
- checks.sh 20000 trips / 300: all SAME (c1-c4 cerr cthrow cquit, e-*); checks5.sh 3000: all SAME.
- No failure found in the builtin-call code (548c0d2f3) or mode 2 gate (32c8dfc19) in these runs. Mode 2 was NOT run through the par set.
- Not done: GC-threshold 20000 par run; native-row inline paths audited by reading only; aset on a byte-code object's own slots not tested; the readers audit is by grep on common variable names.

# vmloop1 totals round, item 1: wf_vl_callb takes the lean call arm's routes (build v9)
Lean arm (wf_bytecode_w_fast_run, ops 32..37, scripts/nelisp-standalone-build.el ~31130-31830) for a callee that is not byte code, in order:
 1. poll: gc_until < 0 -> wf_bytecode_poll. Fast loop: tests gc_until before the call and DECLINES (present loop polls); so no poll inside wf_vl_callb.
 2. fw = stack word at fi = sp-argc-1. fw < 4096, or env flags bit 4 (debug), or fw&7 != 6 -> wf_bytecode_call_subr (leaf probe/mode-leaf, then wf_bytecode_call leafdone=1).
 3. else kind of fw; kind 4 (symbol): func := function cell, kind of func; one more alias hop if func is a symbol again (two hops max).
 4. kind 23 -> wf_bytecode_w_call_words (m5_fx_prepared_box/hit, prepared_callout_arity, native_callout_row, call_words_entry, covered_rec). 0 done, 1 signalled.
    kind 20 and argc <= 3 -> wf_bytecode_call_boxed_subr (status 2 -> falls to step 5's call_subr). other kinds -> wf_bytecode_call_subr.
 State the arm passes: env, mem, fi, argc, cell (= block +32, callback cell), fw (and func). Roots: operands live in the rooted mem frame; nothing else. curfp, footer pc, depth, scratch are not passed (the routes read depth from env +96, backtrace frames via nl_n4_push_words). The rare word / saved block words are handled by the fast loop's c-bi code around the call (unchanged).
 Fast loop provides the same: sp from rbx/r14, cell from block +32, operands in mem; poll test before (declines), debug flag is tested here (wf_vl_callb) as in step 2.
Change: wf_vl_callb now does steps 2-4 itself (resolution glue only, bodies called not copied); kind 17 (two-hop alias to byte code) keeps wf_bytecode_call. Returns 0 / 2 / 1 as before. Mode 0 code untouched (callb is not reachable in mode 0; per-trip Ir of mode 0 rows unchanged by construction, verify by totals).
