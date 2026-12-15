# Syntax scanning review · r137 (8b6c81b0b)

**Measure exclusive costs first, then compile the existing loops.** The supplied
R3c numbers imply 1.21 µs per visit (2.55 s / 2.1 M). 7.54 µs is per buffer
character. Neither measures scanner self time. Even speeding up *all* of R3c
20× leaves 128 ms against a 69 ms budget. At least 97.3% of current time
must disappear. The proposed 5–20× scan gain cannot justify the target alone.

References below use S for `packages/emacs-lib-core/src/emacs-syntax-table.el`,
P for `scripts/nelisp-stdlib-prelude.el` and C for GNU 31.1 `src/syntax.c`.
The four Lisp files cited under `vendor/emacs-lisp/` match GNU 31.1 byte for byte.

## Recommended order and gains

1. **A — yes to the split, unproven regexp diagnosis.** Zero direct gain.
   On uncomment and indent, record disjoint time for extension, property removal,
   rule search (`re-search-forward` through its actual backend), writes, nested
   PPSS/scans, flush and residual Lisp. Rules themselves call PPSS. Separate
   no-op requests from actual ranges, including 500-character minimum chunks
   and 2,000-character internal lookahead. Count repeated ranges and hook calls
   on both runtimes. Inclusive totals overlap and flush calls need not be edits
   (emacs-lisp/syntax.el:76,319–366,395–469,473–483,620).
   For exclusive row fraction f sped up k-fold by rxcore1, expect savings
   f(1−1/k). Even 50% at 10× gives only 1.82× overall.

   Leave callers alone unless consumed spans diverge from GNU. Comment search
   conditionally seeds from PPSS and retries for strings, then uncomment narrows
   and skips whitespace (newcomment.el:492–508,946–964). Indent carries position,
   state and last sexp (emacs-lisp/lisp-mode.el:897–927). Compare actual stop
   positions, not requested ends, plus zero-length skips and setup time.

2. **C — verify during A, expect negligible gain.** GNU's last state and
   checkpoint list already exist for both wide and narrow buffers. Flush walks
   only discarded heads (> BEG), repairs the last state and guards the frontier
   during propertization (emacs-lisp/syntax.el:530–572,595–604,630–732).
   Count discarded cells and refills before changing invalidation.

3. **B — right hot loops, revise mechanism.** Use general compiler lowering
   for indexed loads, fixnum loops and dispatch. A speed-only builtin or
   `(:lit ...)` scanner violates AGENTS.md:3–26. S:428–444,499–512,690–724,742–778
   already cache raw ASCII codes by table and epoch, carry state across intervals
   and window uncached stopping scans. S:1266–1290 caches skip maps. First
   optimize skip setup and plain runs on existing strings. One overlay or
   relevant property can force per-character lookup (S:1319–1359, P:5914–5934).
   Treat 5–20× as a loop hypothesis. Even eliminating both reported self costs
   saves at most 0.99 s (1.63× R3c) at fixed remaining cost.

   Next share the cursor with positive `forward-comment` and both directions
   of `scan_lists` (S:1075–1080, P:6215–6256,18841–18855,18987–19012,
   C:2655,3174). Time these separately. Defer direct gap access unless copies
   resurface after compilation (reported windowing gain under 1.5%, P:13310–13326).
   For ambiguous backward comments S:907–919,977–998 has the column-zero
   shortcut but can reparse from the lower bound. If frequent, mirror
   `back_comment` and cached `find_defun_start` including PPSS slot 8,
   narrowing and modification checks (C:585–622,919–950). P:6184–6199 already
   guards a separate comment-span memo. Expect little on forward-only calls.

4. **D — baseline now and repeat after each change.** Zero direct gain.
   Compare unprofiled medians and identical output against GNU for R3a/b/c
   (3× ceilings 66/450/69 ms for comment/indent/uncomment respectively).
   Track pp/fps/pp20/ucl Ir separately. fps pre-propertizes, pp20 flushes,
   ucl uses synthetic lines (tools/ai/selfgate/ir-{fps,pp20,ucl}-row.el:3–12).
   Reprofile remaining edit, hook, property and indentation costs before
   forecasting parity.

## GNU parity gates

- Mirror `SETUP_SYNTAX_TABLE` and `UPDATE_SYNTAX_TABLE` (C:249–268,389–410,
  480–500,2172–2205). With lookup enabled, bound runs by effective text
  property, propertization frontier, gap and accessible limit. Test the first
  backward character at point−1 with pending rules and no existing properties.
  Skip uses overlay-aware `get-char-property` and positive comment scanning
  binds the frontier nil (S:1352–1359, P:18995–19001). Check both against GNU's
  interval `textget`. Refresh pointers, codes and intervals after callbacks,
  retaining mutation and progress errors (P:5997–6027).
- Test nil, descriptor and replacement-table runs, parent mutations and lookup
  disabled. Actual Elisp rules cover `##`, `,@`, Unicode names, bool vectors,
  records and char tables (progmodes/elisp-mode.el:258–279,769). Use `?\(`
  and `#@` as controls, not evidence of property hits.
- Differentially split escapes, paired delimiters, nested/styled comments,
  strings and non-ASCII at every boundary. Preserve raw flags, byte/character
  offsets, quit checks and the internal continuation. Compare all 11 returned
  fields, resumed OLDSTATE, depth and stop modes, point, signed skip distance
  and scan-error data (S:725–741,780–795, P:12866–12889, C:2193–2205,3620).
