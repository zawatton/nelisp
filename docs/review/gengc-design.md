# NeLisp generational GC review · 2026-12-16

**Keep the design in draft.** Reduce allocation alongside stage 0, before paying for barriers. For the first pause improvement, use stage 1's persistent index in full GC. For short automatic pauses, combine stage 4 with the essential reclamation work from 5.

Reviewed r143 `970e20a53`. B = `scripts/nelisp-standalone-build.el`, A = `lisp/nelisp-aot-compiler.el`, V = `lisp/nelisp-cc-val-load.el`. GNU references use Emacs 31.1 `src/`. Timings below come from the supplied draft at `28b1c8e72` and its historical c2 cohort. None were rerun on r143.

## What could close the GNU gap?

The single default-policy sample leaves **zero** automatic GC time to save on gcl and typing. Even deleting all four font-lock pauses saves only 702 ms of 31.54 s. Halving them buys 351 ms across both windows for *all* added work. The suppressed first windows are roughly 14×, 42× and 303× GNU respectively. Prioritize these experiments.

1. **Keep tagged words across VM, native and helper boundaries.** V:261–295 often just stores a word or recovers a header. Only some fallbacks allocate 32-byte boxes (V:159–193). The 658,637 gcl publications cannot rank allocators. Attribute physical bytes and instructions by caller, including view creation upstream. Extend B:29209–29226's fast paths where traces show exits, mirroring GNU `bytecode.c:283,658,1087` (direct stack, car and cons). Materialize views only on escape, preserving identity, roots and error paths. Expect fewer headers and less work even without GC. Measure bytes/edit and time/edit separately.
2. **Explain the second font-lock window.** Trace calls, visited nodes, splits and plist conses in the observed `scripts/nelisp-stdlib-prelude.el:14276–14313`. It already checks for unchanged properties before splitting, like GNU `textprop.c:1170–1227` (`add_text_properties_1`). Compare actual ranges and retained runs before optimizing repeated work. Recovering the second-window excess is a hypothesis. Check undo, modification hooks and multibyte positions.
3. **Reduce major tracing cost independently.** Profile B:9937–9956's capacity checks, owner lookups and dispatch. Test batching validated contiguous slots like GNU `alloc.c:6733–6745` (`mark_stack_push_values` and `process_mark_stack`). Compare identical edge classes and total pause. The census instruction ratios cannot predict this gain.

## Landing order and expected return

| Stage | Judgment and required change | Expected gain |
|---|---|---|
| 0 | Necessary. Count all executed barrier paths including rejected stores and initialization elisions. Separate physical bytes from policy debt (B:11217–11229). Sample survival at proposed nursery boundaries. Two long full-GC windows cannot select a promotion age. Use a generated probe now and repeat on stage 2's real code. | Evidence only. Rebaseline after allocation changes. |
| 1 | Yes. Replace B:9582–9618's rebuild after shadow validation. Keep free starts as search boundaries and repair downstream page predecessors on split, merge and reuse (B:11494–11506,11808–11826). | First full-pause opportunity. Historical gcl fill gap ≈23.5 ms gross, before maintenance. |
| 2 | Prefer non-moving (a). Start with 512-byte slot cards, test mixed ages and spanning owners. Cover inline stores and CAS (A:17692,18073–18078,24613). No park between publication and dirtying. Rescan off-heap roots. On remembered-set overflow force a major before discarding entries. | Mutator cost only. Measure with GC suppressed. Use (c) as a Linux cross-check. Clean pages cannot certify promotion edges without writes. |
| 6a before 3 | Move all weak modes and persistent registration forward. B:10300–10330 consumes its list. Keep separate non-rooting registrations through promotion, rehash and reuse. Detect finalizers at creation and restore. | Safety only. Otherwise stage 4 can reclaim required endpoints. |
| 3 | Yes, with two independent checks below. Stress at rooted safepoints. B:29217–29223 explicitly assumes allocation can occur without GC. Injecting GC there requires a rooting audit first. | Debug overhead only. |
| 4 + 5 | Opt in with separate young extents, free lists and bulk empty-extent reset. B:11640–11655 clears global buckets and sweeps typed pools too. Preserve old free space and account for stranded survivor lines. Tune age later. | First substantial minor opportunity. Historical 28.44 ms generic sweep is exposed work, only partly avoidable. Neither proposed band is a prediction. |
| 6b | Repair full finalization before claiming parity. Then gate young callbacks separately. The fallback constructor only makes a record (`packages/emacs-lib-core/src/emacs-cc-alloc-1.el:28–33`). Both B:13588–13596 and B:13715–13727 go straight to weak processing. | Semantics first. Later avoid forced majors in these programs. |
| 7 | Conditional. Keep independent major debt and emergency triggers. Reusing B:11425–11437 on every minor resets B:11285–11300's baseline and can starve majors. Test incompatible units, rollback and explicit full GC. | Enable only for a paired net win with bounded RSS, major frequency and p95/max pauses. Time release builds separately from shadow runs. |

Defer copying (b). B:9763–9783 distinguishes pinned from traversed, uses separate image marks and pins string data. Survivor pages cannot establish movable bytes. Require a relocation proof for raw interiors, parked threads and native constants first.

## Correctness gates

- **Check edges and reachability separately.** A second root can hide a missed card. Independently enumerate old slots including promoted owners, then require full-live young objects to be a subset of minor survivors from identical parked roots (B:13572–13616). Use sole-edge negative controls. A same-value store on an already dirty card needs an event check.
- **Use a policy-specific weak oracle.** A dead old key can keep a young value in a minor while a major drops both. Require exact decisions against an exhaustive minor treating old objects as live, and measure extra retention against full GC. Shadow links, marks and deletions privately. B:10175–10180 matches GNU `fns.c:5231–5241`. Preserve GNU `alloc.c:5675–5696`'s cross-table fixed point. Test weak floats and dumped strings separately given B:10152–10170 versus GNU `alloc.c:6767–6799`.
- **Check ordering against GNU, too.** GNU `alloc.c:5904–5960` compacts undo before marking it, queues and marks doomed finalizers before weak processing, then runs callbacks after collection. Test undo-only marker retention, a callback closing over a weak key, resurrection, errors and nested GC. A full fallback inherits the existing finalizer gap.
