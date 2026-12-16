# NeLisp generational GC review

**Proceed with (a) through shadow trials. Block reclamation on stronger gates.** Reviewed 3fe215fa3. B = `scripts/nelisp-standalone-build.el`, D = `docs/review-input/gengc-design.md`, G = GNU 31.1 `src/alloc.c`. Timings below are historical budgets. Rebaseline after alloc1.

Use non-moving, one-survival promotion with per-object ages and 512-byte slot cards. (b) must first solve unrewritable worker pointers, address-based symbol hashes (B:13741–13743,13772–13783) and interior string data pins (`lisp/nelisp-cc-string-blocks.el:491–507`). For (c), typing dirtied 8,724 pages versus 50 observed candidate cards in separate runs (D:100,124). Use Linux as a witness. Missing page evidence proves nothing.

## Implementation order and expected pause gain

| Stage | Assessment and required exit |
|---|---|
| 0 | Necessary, zero savings. The 7,744 rejected MOV sites (D:94) exclude any coverage claim. Rebuild site maps per artifact and classify every emitted write, including assembler units, by destination and scan rule. Unknown writers disable minors. |
| 1 | **First payoff.** Split out persistent arena starts and 4 KiB predecessors for full GC before ages or barriers (B:6547–6566,9582–9608,13609). Replace the rebuild after slow-walk equivalence on split, merge, reuse, boot holes and unmap. Up to ~23.5 ms gross per gcl full pause (D:257). Measure maintenance separately and retain an independent rebuild on failure. |
| 2 | Right placement before lowering, zero pause gain and a mutator cost. Require the publication checks below on baked, cached and newly loaded units. Reject incompatible code before execution (`lisp/nelisp-native-load.el:2052–2064`). |
| 6 prerequisites | Move major finalization and persistent weak registration here. No speed gain. Both major entry paths must be valid or affected programs must stay outside the experiment. |
| 3 | Correct pre-free shadow comparison (D:229–237), debug overhead only. Add independent edge and root checks below. Run consecutive simulated minors without resetting ages or cards at every real full collection. |
| 4 | Opt-in only. Skip the old share of ~69 ms marking, less roots and remembered work. No net saving with a full oracle every time. Never invoke the global sweep on minor marks. It clears free lists and sweeps all pools (B:11652–11670). Abort before mutation on park or scan failure (B:13597–13625). |
| 5 | Essential. Reclaim empty extents and gaps between live starts, including spanning owners. Targets ~28 ms of young header walking (D:257). Measure mixed cons blocks separately. B:5615–5639 already skips whole dead blocks beyond reserve. |
| 6 completion | Enable young callbacks only after GNU differentials. Gain limited to avoided major fallbacks. Keep explicit GC full. |
| 7 | No intrinsic gain. Gate each ABI on rollback and sustained editing with matched major-only controls. Set a numeric pause budget before trials. Report input stalls and p50/p95/p99/max including majors, frequency, RSS and work time with diagnostics off. D:37–41 shows auto pauses only in font-lock. |

## Barrier inventory and falsification

* FX writes arrays, conses and captured bindings directly (`lisp/nelisp-cc-fxir-native.el:473,537,1171`). VM opcodes 160/161 bypass cloning (B:31219–31226). The x86 escape check (B:54948–54957) watches dependencies. Audit folded and narrow writes and successful CAS (`lisp/nelisp-aot-compiler.el:24140,24212–24259`). No park between publication and card visibility.
* **An immediate can pin.** B:9916,11954–11972 decodes integer addresses. Remember candidate integers even in old slots. Test a sole interior address across reuse and the pin-to-precise upgrade (B:9763–9771). Relocate before indexing cold objects and exclude reusable holes (B:64562–64585).
* Worker environment copies (B:63340–63346,63383–63384) and FX exit restoration (`lisp/nelisp-cc-fxir-native.el:1492–1495`) need root rescans (`lisp/nelisp-cc-rootstack.el:1003–1015,1030–1038`). Independently seed sole references in spills, parked workers and loader handles. Both traces can share a missing root.
* At each debug stop enumerate **all** old slots independently of cards and dirty pages, including promoted owners on clean pages. Compare by owner, slot and allocation epoch. A second root masks a missed edge until removed. Inject omissions on isolated clean cards, drop alternate roots next minor, and require detection before reuse. Test overwritten stores with event counters.

## GNU semantics and remaining speed gap

* Preserve strong backing storage across reserve (B:22040–22069), with separate conditional pair tracing. B:10300–10318 clears its temporary list. Mirror G:5670–5696 and GNU `src/fns.c:5231–5241` across all four modes. An otherwise dead old weak key may provisionally retain a young value. Require no premature deletion, compare exact minor decisions against an old-live model, then require major convergence. Also age-filter native subr row removal (B:10633–10654). Unmarked old boxes would lose registrations. Test image strings and scalar floats (B:10155–10167 versus G:6778–6799).
* Full fallback alone cannot run callbacks. `packages/emacs-lib-core/src/emacs-cc-alloc-1.el:28–33` constructs a record. B:13602,13734 go straight to weak processing. Queue all doomed objects before marking their functions, then close weak tables and run callbacks after GC (G:5920–5931,5960). Unlink and clear before protected invocation (G:3921–3948). Test mutual references, resurrection, errors and nested GC.
* GNU uses full mark-sweep. For forced pauses, mirror persistent range lookup (G:4213,4236), benchmark GNU’s explicit range stack (G:6397,6619) against the existing contiguous loop (B:9875–9886), and profile excess temporary views and mixed-block relinking against G:6828–6858. Even eliminating the index pass leaves most of 205–212 ms. Compare identical cohorts. D:28–29 measured ~46–47 ms GNU gcl, so the historical ~30 ms and proposed 10–40 ms minor target are separate comparisons.
