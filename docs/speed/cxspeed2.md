# Primitive speed census, part 2

All rows below use the branch-built runtime dump. Timings are byte-compiled CPU-bound loops with an empty-loop subtraction, repeated five times; pair rows contain two calls per iteration. These are local timing estimates, not instruction counts. `perf` and Callgrind are unavailable, direct `perf_event_open` is denied, and the runtime CPU profiler entry point is absent.

## Census before the native leaf change

| Function | Shape | Calls/row | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---:|---|
| `forward-char` | short ASCII | 2M | 0.0258 | 0.1253 | 4.9x | Polyfill point/bounds reads and goto helper. |
| `forward-char` | long ASCII | 2M | 0.0258 | 0.1224 | 4.7x | Same path. |
| `forward-char` | multibyte | 2M | 0.0332 | 0.1233 | 3.7x | Same path. |
| `forward-line` | short ASCII | 200K | 0.0091 | 0.0251 | 2.8x | Lisp point/EOL/goto helper calls. |
| `forward-line` | long ASCII | 200K | 0.6271 | 0.5036 | 0.8x | Newline scan. |
| `forward-line` | multibyte | 200K | 1.0513 | 0.9987 | 0.9x | Newline scan. |
| `beginning-of-line` | short ASCII | 100K | 0.0277 | 0.0641 | 2.3x | `line-beginning-position` and goto helper. |
| `beginning-of-line` | long ASCII | 100K | 0.0272 | 0.0808 | 3.0x | Same path. |
| `beginning-of-line` | multibyte | 100K | 0.0293 | 0.0949 | 3.2x | Same path. |
| `line-number-at-pos` | short ASCII | 200K | 0.0107 | 0.2668 | 24.9x | No Lisp definition in repo index; profile unavailable. |
| `line-number-at-pos` | long ASCII | 200K | 2.0323 | 1.0544 | 0.5x | Runtime faster on repeated long-position query. |
| `line-number-at-pos` | multibyte | 200K | 2.6737 | 0.9700 | 0.4x | Runtime faster on repeated long-position query. |
| `count-lines` | short ASCII | 20K | 0.0295 | 0.1058 | 3.6x | Runtime scans buffer text. |
| `count-lines` | long ASCII | 100K | 0.2418 | 0.2192 | 0.9x | Runtime scans buffer text. |
| `count-lines` | multibyte | 100K | 0.2427 | 0.2057 | 0.8x | Runtime scans buffer text. |
| `char-after` | short ASCII | 1M | 0.0069 | 0.0392 | 5.7x | Existing `nl_gb_fast` leaf plus text reader. |
| `char-after` | long ASCII | 1M | 0.0088 | 0.0402 | 4.6x | Same path. |
| `char-after` | multibyte | 1M | 0.0132 | 0.0512 | 3.9x | Same path; multibyte character/byte mapping. |

## Change and after measurements

The `nl_gb_fast` leaf handled `char-after` and `char-before` with an explicit integer position by decoding and validating current point as well. The new branch checks the supplied position against accessible bounds and reads the character without that unrelated point work. Marker, nil, invalid type, and other leaf IDs keep the old path.

| Function | Shape | GNU before/after seconds | Runtime before/after seconds | Ratio after | Where time goes |
|---|---|---:|---:|---:|---|
| `char-after` | short ASCII | 0.0069 / 0.0054 | 0.0392 / 0.0303 | 5.6x | Leaf bounds check and `nl_gb_at`. |
| `char-after` | long ASCII | 0.0088 / 0.0033 | 0.0402 / 0.0300 | 9.1x | Same path; GNU timing varied between runs. |
| `char-after` | multibyte | 0.0132 / 0.0067 | 0.0512 / 0.0474 | 7.1x | `nl_gb_at` maps char position to byte position. |
| `char-before` | short ASCII | not sampled / 0.0069 | not sampled / 0.0330 | 4.8x | Same leaf path. |
| `char-before` | long ASCII | not sampled / 0.0075 | not sampled / 0.0298 | 4.0x | Same leaf path. |
| `char-before` | multibyte | not sampled / 0.0107 | not sampled / 0.0492 | 4.6x | Same leaf path. |

`par-char-after-before-speed2` matched GNU on all 7 output rows, including ASCII/multibyte, markers, out-of-range positions, and type errors. Five related selfgate rows also matched after the change. A runtime instruction profile is still unavailable.

## Designs left

- `forward-char`: add a leaf for nil/fixnum N; read PT and bounds, add/compare, write PT and return nil. Decline invalid types and boundary crossings to preserve the polyfill’s clamping and errors.
- `forward-line`: a leaf would scan newline bytes while tracking character and byte positions, update point, and return remaining lines; decline unsupported buffer states.
- `beginning-of-line`: a leaf would scan to the requested line start and set PT; field-motion compatibility needs design work.
- `line-number-at-pos`: a direct nil/fixnum path could clamp/validate, map to byte position and scan from accessible start; marker/absolute/narrowing cases need explicit rules.

## Boundary predicate census

Byte-compiled loops, 10M calls per sample, three repetitions, empty-loop subtraction, GNU Emacs 31.1 and the current branch dump. Approximate wall times vary by process scheduling; ratios are local evidence only.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `bolp` | short ASCII | 0.0292 | 0.0491 | 1.7x | Runtime buffer-point predicate dispatch. |
| `bolp` | long ASCII | 0.0133 | 0.4584 | 34.5x | Same dispatch; unexpectedly shape sensitive. |
| `bolp` | multibyte | 0.0145 | 0.8290 | 57.2x | Same dispatch; unexpectedly shape sensitive. |
| `eolp` | short ASCII | 0.0279 | 0.8207 | 29.4x | Runtime EOL/buffer-boundary path. |
| `eolp` | long ASCII | 0.0369 | 1.5750 | 42.7x | Runtime EOL/buffer-boundary path. |
| `eolp` | multibyte | 0.0445 | 1.1737 | 26.4x | Runtime EOL/buffer-boundary path. |

`par-bolp-eolp-speed2` matched GNU on 4/4 shapes, including accessible-bound clamping. The very large, shape-sensitive predicate timings need instruction profiles before editing. No code change is justified from wall time alone.

## `looking-at-p` census

Byte-compiled predicate loops, 100K calls per sample, three samples, empty-loop subtraction. GNU source `src/search.c` routes `looking-at` through `looking_at_1`; the runtime wrapper in `packages/emacs-lib-core/src/emacs-search-builtins.el` calls `looking-at` under `save-match-data` for native buffers.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `looking-at-p` | short ASCII | 0.0182 | 0.0579 | 3.2x | Runtime regex dispatch and match-data save/restore. |
| `looking-at-p` | long ASCII | 3.6079 | 1.2350 | 0.3x | Greedy regexp scan; runtime faster in this local run. |
| `looking-at-p` | multibyte | 0.0114 | 0.0862 | 7.6x | Runtime regex dispatch plus multibyte matching. |

`par-looking-at-p-speed2` matched GNU on 5/5 rows including invalid regexp data. Existing profile restrictions leave this as a census result; no speculative matcher change was made.

## Insertion and substitution census

Byte-compiled loops, 2K calls/sample, three samples, empty-loop subtraction. Insertions are performed at point-max so each call extends the buffer; `subst-char-in-region` alternates the replacement character each pass so every call changes the region. Times are total adjusted seconds per 2K calls.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `insert-and-inherit` | short ASCII | 0.0005 | 0.0104 | 20.8x | Runtime Lisp loop over inserted chars and inherited properties. |
| `insert-and-inherit` | long ASCII | 0.0009 | 0.0175 | 19.4x | Same property inheritance loop. |
| `insert-and-inherit` | multibyte | 0.0009 | 0.0186 | 20.7x | Same loop plus multibyte insertion. |
| `insert-char` | short ASCII | 0.0004 | 0.0258 | 64.5x | Runtime builds a repeated string then calls `nelisp-insert`. |
| `insert-char` | long ASCII | 0.0008 | 0.0189 | 23.6x | Same string construction and insertion. |
| `insert-char` | multibyte | 0.0008 | 0.0142 | 17.8x | Character conversion plus insertion. |
| `subst-char-in-region` | short ASCII | 0.0228 | 0.1774 | 7.8x | Region scan and character replacement. |
| `subst-char-in-region` | long ASCII | 5.3152 | 20.1782 | 3.8x | Long region scan. |
| `subst-char-in-region` | multibyte | 2.9524 | 35.4316 | 12.0x | Multibyte region traversal and replacement. |

`par-insert-speed2` matched GNU on 7/7 semantic and error rows. The runtime `insert-char` implementation builds a string on every call; a direct repeated-character insertion design may reduce allocation, but requires instruction-profile evidence and full buffer/undo/property/error semantics before changing it.

## Substring census status

The semantic comparison passes 5/5 rows. The GNU implementation is `Fbuffer_substring` / `Fbuffer_substring_no_properties` in `src/editfns.c`; the runtime routes `buffer-substring` through its stub/native boundary and has a Lisp definition for `buffer-substring-no-properties`. The byte-compiled timing driver failed twice with EOF during parsing (`bs-run-one` did not close before `bs-run`, then `bs-run` did not close before EOF); the measurement is left for a corrected harness rather than guessed.

## Marker census

Byte-compiled loops, 10K calls per sample, three samples, empty-loop subtraction. `make-marker` allocates markers; `set-marker` and `copy-marker` use a midpoint position in the selected buffer.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `make-marker` | short ASCII | 0.0001 | 0.0009 | 9.0x | Runtime marker allocation and object setup. |
| `make-marker` | long ASCII | 0.0005 | 0.0077 | 15.4x | Same allocation plus buffer position bookkeeping. |
| `make-marker` | multibyte | 0.0006 | 0.0075 | 12.5x | Same allocation and char/byte position bookkeeping. |
| `set-marker` | short ASCII | 0.0002 | 0.0248 | 124.0x | Runtime marker validation and buffer position update. |
| `set-marker` | long ASCII | 0.0008 | 0.0481 | 60.1x | Same update path. |
| `set-marker` | multibyte | 0.0008 | 0.0352 | 44.0x | Same update plus char/byte mapping. |
| `copy-marker` | short ASCII | 0.0006 | 0.0217 | 36.2x | Marker allocation and source marker/position conversion. |
| `copy-marker` | long ASCII | 0.0116 | 0.0189 | 1.6x | Allocation and buffer bookkeeping. |
| `copy-marker` | multibyte | 0.0116 | 0.0296 | 2.6x | Allocation and char/byte mapping. |

GNU source is `src/marker.c` (`Fset_marker`, `Fcopy_marker`; `make-marker` is in the same marker subsystem). `par-markers-speed2` matched GNU on 5/5 semantic/error rows. The very shape-sensitive local timings need instruction profiles before a marker change.

## Overlay census

Byte-compiled loops, 5K calls/sample, three samples, empty-loop subtraction. `make-overlay` immediately deletes the created overlay; movement and queries reuse one overlay over the selected buffer.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `make-overlay` | short ASCII | 0.0047 | 0.0831 | 17.7x | Runtime overlay allocation and buffer registration. |
| `make-overlay` | long ASCII | 0.0017 | 0.0925 | 54.4x | Allocation and registration. |
| `make-overlay` | multibyte | 0.0011 | 0.0724 | 65.8x | Allocation and char/byte position mapping. |
| `move-overlay` | short ASCII | 0.0004 | 0.0210 | 52.5x | Remove/reinsert overlay in buffer interval structure. |
| `move-overlay` | long ASCII | 0.0014 | 0.0262 | 18.7x | Same interval update. |
| `move-overlay` | multibyte | 0.0009 | 0.0262 | 29.1x | Interval update and char/byte mapping. |
| `overlays-at` | short ASCII | 0.0005 | 0.0034 | 6.8x | Runtime interval lookup and result list construction. |
| `overlays-at` | long ASCII | 0.0017 | 0.0095 | 5.6x | Same lookup. |
| `overlays-at` | multibyte | 0.0012 | 0.0123 | 10.3x | Lookup with position mapping. |
| `overlays-in` | short ASCII | 0.0002 | 0.0037 | 18.5x | Interval scan and list construction. |
| `overlays-in` | long ASCII | 0.0008 | 0.0126 | 15.8x | Same scan. |
| `overlays-in` | multibyte | 0.0028 | 0.0141 | 5.0x | Scan and position mapping. |
| `next-overlay-change` | short ASCII | 0.0002 | 0.0044 | 22.0x | Runtime next-boundary search. |
| `next-overlay-change` | long ASCII | 0.0009 | 0.0114 | 12.7x | Same search. |
| `next-overlay-change` | multibyte | 0.0011 | 0.0128 | 11.6x | Search with position mapping. |
| `overlay-put` | short ASCII | 0.0004 | 0.0090 | 22.5x | Property update and modification notification. |
| `overlay-put` | long ASCII | 0.0006 | 0.0159 | 26.5x | Same update. |
| `overlay-put` | multibyte | 0.0008 | 0.0210 | 26.3x | Update with position bookkeeping. |

`par-overlays-speed2` matched GNU on 5/5 semantic/error rows. The measurements are local timing evidence; profile tools remain unavailable.

## Text property and buffer comparison census

Byte-compiled loops, 1K calls/sample, three samples, empty-loop subtraction. Long buffer comparison processes 1K-character prefixes; multibyte comparison uses a short multibyte buffer. The shorter GNU samples are at timer resolution after subtraction, so their ratios are not meaningful.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `next-single-property-change` | short ASCII | 0.0000 | 0.0032 | below timer resolution | Property boundary lookup. |
| `next-single-property-change` | long ASCII | 0.0006 | 0.0094 | 15.7x | Property boundary lookup. |
| `next-single-property-change` | multibyte | 0.0006 | 0.0093 | 15.5x | Boundary lookup and position mapping. |
| `text-property-any` | short ASCII | 0.0000 | 0.0060 | below timer resolution | Runtime property scan. |
| `text-property-any` | long ASCII | 0.0006 | 0.0118 | 19.7x | Property scan. |
| `text-property-any` | multibyte | 0.0012 | 0.0111 | 9.3x | Scan and position mapping. |
| `get-text-property` | short ASCII | 0.0000 | 0.0013 | below timer resolution | Point property lookup. |
| `get-text-property` | long ASCII | 0.0005 | 0.0061 | 12.2x | Property lookup and buffer access. |
| `get-text-property` | multibyte | 0.0006 | 0.0060 | 10.0x | Lookup and position mapping. |
| `compare-buffer-substrings` | short ASCII | 0.0002 | 0.0038 | 19.0x | Runtime compare dispatch and substring traversal. |
| `compare-buffer-substrings` | long ASCII | 0.0707 | 0.4227 | 6.0x | Character-by-character comparison. |
| `compare-buffer-substrings` | multibyte | 0.0641 | 19.4555 | 303.5x | Runtime multibyte compare path; strong shape anomaly. |

`par-text-query-speed2` matched GNU on 5/5 semantic/error rows. The runtime multibyte compare anomaly needs instruction evidence before a fix; no profile facility is available in this environment.

## Save and narrowing census

Byte-compiled loops, 10K calls/sample, three samples, empty-loop subtraction. Restriction calls use `narrow-to-region` around a fixed midpoint and restore or widen after each iteration.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `save-excursion` | short ASCII | 0.0108 | 0.0084 | 0.8x | Point/buffer save and restore. |
| `save-excursion` | long ASCII | 0.0103 | 0.0147 | 1.4x | Same save/restore path. |
| `save-excursion` | multibyte | 0.0121 | 0.0145 | 1.2x | Same path plus position mapping. |
| `save-restriction` | short ASCII | 0.0008 | 0.0110 | 13.8x | Runtime restriction save, narrow, and restore. |
| `save-restriction` | long ASCII | 0.0013 | 0.0181 | 13.9x | Same restriction bookkeeping. |
| `save-restriction` | multibyte | 0.0112 | 0.0158 | 1.4x | Restriction and char/byte mapping. |
| `narrow-to-region` | short ASCII | 0.0004 | 0.0021 | 5.3x | Boundary validation and restriction update. |
| `narrow-to-region` | long ASCII | 0.0008 | 0.0087 | 10.9x | Same update path. |
| `narrow-to-region` | multibyte | 0.0008 | 0.0088 | 11.0x | Update and position mapping. |

GNU source is `src/editfns.c` (`Fsave_excursion`, `Fsave_restriction`, `Fnarrow_to_region`). `par-restriction-speed2` matched GNU on 5/5 semantic/error rows.

## `goto-char` census

A byte-compiled direct loop measured 20M calls per sample, with an empty loop subtracted. The explicit target is point-max in short ASCII, long ASCII, and multibyte buffers.

| Function | Shape | GNU µs/call | Runtime µs/call | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `goto-char` | short ASCII | 0.012 | 0.038 | 3.2x | Runtime clips position and updates buffer point. |
| `goto-char` | long ASCII | 0.009 | 0.060 | 6.7x | Same clip and point update path. |
| `goto-char` | multibyte | 0.008 | 0.071 | 8.9x | Clip plus character/byte mapping. |

GNU source is `src/editfns.c` (`Fgoto_char`). The runtime fallback is `files-standalone-buffer.el` (`goto-char` calls `files--clip-point` then `files--set-buffer-point-value`). `par-goto-char-speed2` matched GNU on 7/7 rows. No instruction profile is available to justify changing the point update path.

## Buffer lifecycle census

Byte-compiled loops, 1K calls/sample, three samples, empty-loop subtraction. Each `get-buffer` and `set-buffer` uses the current shape's live buffer; `with-temp-buffer` creates and exits a temporary buffer each call; `generate-new-buffer` creates and kills a uniquely named buffer.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `set-buffer` | short ASCII | 0.0000 | 0.0041 | below timer resolution | Runtime current-buffer assignment. |
| `set-buffer` | long ASCII | 0.0008 | 0.0148 | 18.5x | Same assignment and buffer validation. |
| `set-buffer` | multibyte | 0.0006 | 0.0090 | 15.0x | Same assignment. |
| `get-buffer` | short ASCII | 0.0000 | 0.0020 | below timer resolution | Runtime buffer registry lookup. |
| `get-buffer` | long ASCII | 0.0007 | 0.0108 | 15.4x | Registry lookup. |
| `get-buffer` | multibyte | 0.0007 | 0.0117 | 16.7x | Registry lookup. |
| `with-temp-buffer` | short ASCII | 0.0242 | 0.3758 | 15.5x | Temporary buffer creation and cleanup. |
| `with-temp-buffer` | long ASCII | 0.0284 | 0.3963 | 14.0x | Same lifecycle path. |
| `with-temp-buffer` | multibyte | 0.0262 | 0.4160 | 15.9x | Lifecycle plus multibyte buffer setup. |
| `generate-new-buffer` | short ASCII | 0.0237 | 0.4047 | 17.1x | Name resolution, creation, and cleanup. |
| `generate-new-buffer` | long ASCII | 0.0149 | 0.3892 | 26.1x | Same path with long buffer context. |
| `generate-new-buffer` | multibyte | 0.0195 | 0.4071 | 20.9x | Name resolution and buffer lifecycle. |

`par-buffer-life2-speed2` matched GNU on 5/5 semantic rows. These are timing estimates only; no runtime instruction profile is available.

## Final substring census

Byte-compiled loops, 1K calls/sample, three samples, empty-loop subtraction. The property preserving version has a `face` property on the copied range; no-properties uses the same range without property copying.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `buffer-substring` | short ASCII | 0.0001 | 0.0038 | 38.0x | Runtime range extraction and string allocation. |
| `buffer-substring` | long ASCII | 0.0809 | 0.1167 | 1.4x | Range copy and property preservation. |
| `buffer-substring` | multibyte | 0.0634 | 0.0902 | 1.4x | Range copy plus character/byte mapping. |
| `buffer-substring-no-properties` | short ASCII | 0.0000 | 0.0010 | below timer resolution | Runtime range extraction and wrapper call. |
| `buffer-substring-no-properties` | long ASCII | 0.2753 | 0.0630 | 0.2x | Runtime faster on this large property-free copy. |
| `buffer-substring-no-properties` | multibyte | 0.2232 | 0.0722 | 0.3x | Runtime faster on this multibyte copy. |

The split driver succeeded after the grouped driver failed twice. `par-buffer-substring-speed2` remains a 5/5 semantic/error match.

## Designs for measured outliers

The measured ratios above identify candidates, but no instruction profile can be collected here: `perf` and Callgrind are absent, `perf_event_open` returns `EPERM`, and the runtime profiler entry point is missing. The next owner-side designs, ranked by measured ratio, are:

1. `compare-buffer-substrings` multibyte: current Lisp copies both ranges with `buffer-substring-no-properties` and compares them character by character. A native direct range comparator should map each range once, compare in order, handle case folding, and compute the same signed mismatch position. Expected cost: O(n) character comparisons and O(1) extra memory, removing two O(n) allocations. Preserve nil buffer, narrowing, argument errors, and multibyte semantics.
2. `set-marker` short buffer: the native marker operation should use an O(1) fixnum position update after marker validation, while declining markers, nil buffer, or invalid positions to the current correct path. Preserve marker insertion type and buffer attachment.
3. `make-overlay` multibyte: an allocation/registration path that computes character and byte positions once and inserts into the existing overlay interval registry should cost O(log m) registry insertion plus allocation, where m is overlay count. Preserve argument validation, zero width, front/rear advance flags, and modification hooks.

These designs are recorded for future instruction-profile-guided work; none is a timing-only special case.

## Before and after interpretation and remaining designs

The initial section is the census before the char leaf edit. The paired char-after/char-before section is the only before/after change table; every other measured operation is unchanged, so its before value equals the corresponding census value above. No claim is made that the table is instruction-count evidence. No top-three call profile is available; the highest local ratios are `compare-buffer-substrings` multibyte, `set-marker` short, and `make-overlay` multibyte.

Other measured groups that remain over GNU need these owner-level designs before implementation:

- Point and line motion: extend existing buffer leaves for fixnum point updates and boundary predicates at O(1); line count/motion remains O(distance or lines scanned), with one char/byte mapping and no repeated Lisp helper dispatch.
- Insertions and substitutions: make repeated character insertion write directly through the existing gap insertion path with O(1) scratch plus output bytes, rather than constructing a repeated temporary string; substitute directly over the selected region in O(n), without copying the region.
- Text-property queries: use the existing property span/run representation, starting from the requested position and stopping at the first change/match; expected O(log spans + scanned spans), with no full substring materialization.
- Buffer lifecycle: keep current-buffer selection and registry lookup O(1); create/kill temporary buffers with one registry insertion/removal and only required buffer initialization.
- Save/restriction: snapshot point/bounds in O(1) and restore those values directly; retain marker adjustment and narrowing validation semantics.
- Substrings: property-free copy should allocate only the result and copy the requested range once; property-preserving copy adds one property-span pass, both O(n) time and O(n) result storage.

These are design decisions, not timing-only special cases. They remain pending instruction-level evidence and owner review; no further runtime edits were made.

## Instruction-profile implementation progress

Callgrind counts below use `tools/ai/native-profile.py`, 1K iterations, same setup and form before/after. This is the 4K equal ASCII case for `compare-buffer-substrings`.

| Operation | Before instructions/op | After instructions/op | Change | Neighbor rows checked |
|---|---:|---:|---:|---|
| `compare-buffer-substrings` | 982,490.5 | 228,586.4 | -76.7% | `buffer-substring`: 18,021.8 → 18,020.7 (-0.006%); no-properties: 9,300.2 → 9,304.2 (+0.043%). |

At the owner `compare-buffer-substrings`, both extracted ranges still use `buffer-substring-no-properties`; the loop now delegates comparison to the existing `compare-strings` path. It maps an equal `t` result to GNU’s `0` and normalizes range errors. `par-compare-buffer-substrings-speed3` matched GNU on 6/6 rows: equal with properties, both mismatch directions, both prefix directions, case folding, multibyte mismatch, and range error. (The row includes six grouped outcomes.)

## `nl_gb_count` scanner revision: Callgrind

| Operation | Shape | Before instructions/op | After instructions/op | Ratio | Top functions after |
|---|---|---:|---:|---:|---|
| `count-lines` | short ASCII (7 bytes) | 32,598 | 18,383 | 0.56x | `m5_fx_run_body` 1,617; `wf_bytecode_execute_frame` 1,351; `wf_vmproto_run` 918. |
| `count-lines` | long ASCII (4,096 newlines) | 57,037 | 32,716 | 0.57x | `nl_gb_count` 14,477; `m5_fx_run_body` 1,617; `wf_bytecode_execute_frame` 1,351. |
| `count-lines` | multibyte (4,096 U+00E9) | 81,889 | 47,270 | 0.58x | `nl_gb_count` 28,920; `m5_fx_run_body` 1,617; `wf_bytecode_execute_frame` 1,351. |
| `line-number-at-pos` | long ASCII (4,096 newlines) | 33,103 | 22,999 | 0.69x | `nl_gb_count` 14,477; `m5_fx_run_body` 1,617; `wf_bytecode_execute_frame` 1,351. |
| `line-number-at-pos` | multibyte (4,096 U+00E9) | 57,903 | 37,403 | 0.65x | `nl_gb_count` 28,923; `m5_fx_run_body` 1,617; `wf_bytecode_execute_frame` 1,351. |

Counts used 100 byte-compiled calls, 10 warmups, an empty-loop subtraction, and Callgrind. The `before` run used the saved prebuilt `target/nelisp` and original dump; `after` used the rebuilt `target/nelisp-dynamic` and new dump. The runtimes differ, so these totals are local evidence, not a strict same-binary A/B. The prior intermediate scanner build on the same dynamic toolchain measured `nl_gb_count` at 24,719 instructions/op for long ASCII; the 64-bit detector is 14,477 (0.586x, -41.4%).

The runtime implementation uses a 64-bit lane detector and one count reduction for complete 8-byte words, then the original 4-byte and byte tails. `par-count-lines-speed3` matched GNU 8/8. The five line-motion and gap-count comparison rows passed too. The exact row command outputs are in `/tmp/cxspeed2-related-rows.txt`.

## `make-overlay` design gate

The 100-call long-buffer Callgrind row measured 86,023 instructions/op. Its top rows were `m5_fx_run_body` 24,801, `m5_fx_call_subr_resolved` 6,683, and `nelisp-itree--insert-node` 6,272; `m5_fx_primitive_run` added 3,125 and `nelisp-itree--insert-fix` 2,943. The current public path pays generic subr dispatch and then interval-tree insertion.

A native integer-endpoint entry should check a live buffer, normalize and clip integer bounds, create the same overlay record, and call the existing interval-tree insertion path. It must decline markers and invalid inputs to the existing Lisp path. The first cost target is removing most of the 9,808 instructions/op in generic subr resolution plus the primitive trampoline, for an expected upper bound near 76,200 instructions/op in this same repeated-insert profile; the tree insertion remains. Do not special-case a position or buffer size. Comparison row `par-make-overlay-speed3` passes 8/8 with reverse/clipped bounds, markers, foreign-buffer marker, dead buffer, and type error.

## `insert-char` capacity path: Callgrind

| Shape | Before instructions/op | After instructions/op | Ratio | Top functions after |
|---|---:|---:|---:|---|
| short ASCII, count 1 | 41,292 | 41,322 | 1.0007x | `m5_fx_run_body` 6,643; `wf_bytecode_w_local_cell` 3,923; `m5_fx_call_subr_resolved` 2,133. |
| long ASCII, count 4,096 | 591,497 | 83,297 | 0.1408x | `nl_gb_insert_char` 12,112; `m5_fx_run_body` 9,038; `wf_bytecode_w_local_cell` 7,014. |
| multibyte U+00E9, count 4,096 | 752,760 | 233,779 | 0.3106x | `nl_gb_insert_char` 161,059; `m5_fx_run_body` 9,038; `wf_bytecode_w_local_cell` 7,014. |

Both profiles used 100 byte-compiled calls, 10 warmups, empty-loop subtraction, and the same saved dynamic executable and dump before/after. The short path is +0.07%; long ASCII is -85.92%; multibyte is -68.94%. Before, the long path spent 48,177 instructions/op in `wf_concat_strings_w` and 47,311 in `m5_fx_call_subr_resolved`; the native insert-char leaf itself counted only 5,117. After, `nl_gb_insert_char` grows the gap through the existing `nl_gb_grow` helper and retries with the refreshed buffer pointer, so a capacity miss no longer falls back to building and inserting a repeated string.

## `insert-and-inherit` profile and design

| Shape | Before instructions/op | After instructions/op | Ratio | Top functions after |
|---|---:|---:|---:|---|
| short ASCII, one string | 34,549 | 34,614 | 1.0019x | `m5_fx_run_body` 8,747; `wf_bytecode_w_local_cell` 3,047; `m5_fx_call_subr_resolved` 2,374. |
| long ASCII, 4,096 bytes | 63,977 | 63,926 | 0.9992x | `nl_ec_insert` 13,079; `nl_gb_put` 9,769; `m5_fx_run_body` 8,747. |
| multibyte U+00E9, 4,096 chars | 55,440 | 55,472 | 1.0006x | `nl_ec_insert` 13,554; `m5_fx_run_body` 8,747; `nl_gb_put` 5,436. |

The before and after use the same saved dynamic executable/dump; 100 byte-compiled calls, 10 warmups, and empty-loop subtraction. No shape rises by 0.3%. This call already reaches the native `nl_ec_insert` / `nl_gb_put` path. A separate inherited-insert direct entry needs a property-free gate: only when input has no text properties, the buffer has no inheritable text-property intervals, and change hooks/undo publication remain handled by the public wrapper can it reuse `nl_gb_insert_run`. Marker, property-bearing, and error cases must decline to the current path. Expected target for 4,096-byte ASCII is about 50,000 instructions/op by removing most of the 13,079-instruction `nl_ec_insert` wrapper path while retaining byte copy work; this is a design only.


## `subst-char-in-region` current blocker and design

The byte-compiled census shows a severe long ASCII cost. The native-profile baseline was 54,120,216 instructions/op for 4,096 alternating ASCII replacements; top work was `m5_fx_run_body` (27,577,337), `m5_fx_call_subr_resolved` (7,709,505), and `nl_directcall_invoke_id` (2,673,369). Both multibyte profile attempts stop at the runtime error below, so there is no before/after instruction count for that shape.

The runtime owner `emacs-buffer-builtins--host-subst-char-in-region` copies the selected range, mutates the copy with `aset`, then constructs a full-buffer replacement. Its `aset` rejects non-ASCII target characters in a multibyte string. The GNU C owner `Fsubst_char_in_region` validates and scans the region in place. A suitable runtime design is a direct native scan over decoded buffer characters, replacing encoded runs in place only when source and destination have equal byte width; it should record modified spans for undo, preserve markers and property intervals, and perform GNU read-only checks before the first change. Unsupported widths and state should decline to the existing path. Expected scanning cost is O(region characters), with no region copy, whole-buffer concat, or Lisp call for each scanned character. The current comparison row fails one multibyte result and is retained as a blocker; do not claim a speed fix.

`par-subst-char-in-region-speed3` GNU cases include short/long ASCII, same-width multibyte, no match, reversed marker bounds, byte-width/type/range errors. Current runtime is 9/10: only the multibyte case differs. The `anvil-golden --check` wrapper exited 255 without details; direct GNU batch output completed successfully but wrapper-level golden stability remains unchecked.


## Boundary predicate instruction profile and design gate

GNU `src/editfns.c` implements `Fbolp` and `Feolp` with a point-bound comparison and one adjacent-byte newline check. A byte-compiled GNU driver ran 1,000,000 calls and an otherwise identical empty loop under Callgrind: 339,657,313 vs 332,648,564 total instructions for each predicate, or about 7 instructions/call after subtraction.

The existing runtime native `nl_gb_fast` already handles both names. Before the attempted dispatch specialization, runtime profiles were: `bolp` short/long/multibyte 324.9/299.1/342.6 instructions/op; `eolp` 299.7/310.2/345.6. `nl_gb_fast` accounted for 188–190 instructions/op and `wf_vl_bq` for 118–119; the bytecode loop contributes the remaining small cost. A new helper routed through `nl_gb_leaf_run` did not replace the `nl_gb_fast` work in the resulting profile and increased totals to 348.9/332.4/257.3 for `bolp` and 371.9/322.7/366.2 for `eolp`. That experiment was reverted.

Next design: specialize `nl_gb_fast` itself for IDs 56/57 before it decodes generic argument and point state, preserving all current malformed-state declines and exact behavior. Share existing dispatch decisions so other `nl_gb_fast` IDs do not pay a measurable branch cost. Expected saving is 20–40 instructions/op from the 188–190-instruction leaf work, giving a target total around 260–280 instructions/op while the generic bytecode wrapper remains; compare every neighbor before keeping the change. This is not an input-shape special case. `par-bolp-eolp-speed3` passes 7/7 and the GNU golden check is stable.


## `forward-char` instruction profile and design

GNU `src/cmds.c` routes `Fforward_char` to `move_point`: fixnum validation, one `PT + N`, boundary checks, `SET_PT`, and nil return. A byte-compiled pair driver called `forward-char 1` and `forward-char -1`; Callgrind call-minus-empty was 198,101,796 instructions for 1,000,000 pairs, or about 99 instructions per call.

The branch runtime pair profile was 834.1/723.5/777.1 instructions/op for short/long/multibyte buffers, or 417.1/361.8/388.6 per call. Top work per pair was `nl_buf_leaf_run` 342, `wf_vl_gen` about 218–220, and `wf_vmproto_run` about 102–127. Existing `nl_buf_forward_char` already performs point and bounds updates; most avoidable cost is the generic bytecode/buffer-leaf dispatch around it.

Design: expose a direct native entry at the `forward-char` owner for nil/fixnum arguments and ordinary in-bounds movement. Read current point and accessible bounds once, update pending point directly, return nil; decline non-fixnums and boundary crossings to the existing path so exact errors and point clamping remain GNU-compatible. Expected total target is about 140–180 instructions/call after wrapper overhead, from about 360–417, while multi-byte movement remains O(1) in character positions. This needs an entry-routing design so other buffer primitives do not pay extra dispatch. Comparison row `par-forward-char-speed3` passes 7/7 and its GNU golden check is stable.


## `beginning-of-line` instruction profile and design

GNU `src/cmds.c` implements `Fbeginning_of_line` by normalizing N, calling `Fline_beginning_position`, and setting point. The byte-compiled GNU 1M-call driver at a single line start was 689,684,858 instructions vs 332,647,453 for its empty loop, about 357 instructions/call.

The runtime `emacs-cc-search-1--beginning-of-line` calls `nelisp--gb-motion` (op 3) and falls back to its captured scan, wrapped in line-cache bookkeeping. Runtime no-movement profiles were 2,590.3/2,480.0/2,466.6 instructions/op for short/long/multibyte input. Top work: `wf_bytecode_w_local_cell` 302; `emacs-cc-search-1--beginning-of-line` 286; `nl_gm_run` 259; plus bytecode variable access. Existing native motion is reached, but wrapper/cache routing still costs several times GNU.

Design: keep field and fallback semantics in the public wrapper, but add a fast branch only when the native motion entry certifies an ordinary buffer/no field properties and the line-cache bookkeeping is unchanged; avoid building scan fallback state on that success. Expected target 600–900 instructions/op, with the native newline/point scan cost retained and wrapper overhead reduced. Must test field-property, narrowing, count, marker and error corners before implementing. `par-beginning-of-line-speed3` matches 7/7; GNU golden check is stable.


## `line-number-at-pos` instruction profile and design

GNU `src/fns.c` validates/clips POSITION and calls `count_lines` from BEGV or BEG. Runtime profiles at point-max were short/long/multibyte 7,798.2/22,173.1/22,353.1 instructions/op. GNU Callgrind call-minus-empty was 296/738/738 instructions/op for short/long/multibyte. Ratios are about 26.3x/30.0x/30.3x. Runtime top work: short `m5_fx_run_body` 1,617, `nc_enter` 676, `line-number-at-pos` 558; long/multibyte `nl_gb_count` 14,477/14,587, then `m5_fx_run_body` 1,617 and `nc_enter` 676.

For the long ASCII 4,096-character case, a 1M-call byte-compiled user-time loop minus its empty loop was 0.064s in GNU and 2.590s in the runtime. Current user time and Callgrind both show the runtime slower. The initial census table reported runtime faster for long/multibyte, so that historical wall-time result does not agree with current same-shape instruction evidence and is not used as the current conclusion.

Design: keep a per-buffer newline-prefix index tied to the buffer modification tick, with chunk checkpoints and a small local scan for arbitrary character positions. Build/invalidate it at buffer edit owners and query it from `line-number-at-pos`; retain the current `nl_gb_count` scanner as the fallback for unsupported states. Expected repeated-query cost O(log checkpoints + one chunk scan), below the current 22k instructions/op, while one initial build remains O(buffer bytes). This requires a new index lifecycle design, so no implementation is guessed. `par-line-number-at-pos-speed3` matches 8/8; GNU golden check is stable.


## `move-overlay` instruction profile and design

GNU `src/buffer.c` `Fmove_overlay` validates the overlay and target buffer, normalizes/clips endpoints, then updates overlay/tree state. A byte-compiled 100K-call GNU loop moving one overlay between fixed endpoints was 811 instructions/op after empty-loop subtraction. Runtime short/long/multibyte profiles were 26,890.8/26,910.8/26,815.6 instructions/op. Top runtime work was `m5_fx_run_body` 10,757; `m5_fx_call_subr_resolved` 3,256; `m5_fx_callout_prepared` 1,181. Further rows include `nl_n4_push_words` 1,168 and `m5_fx_primitive_run` 1,162. Runtime is about 33x GNU.

Design: add a native `move-overlay` path for integer endpoints and the overlay's existing live buffer; normalize and clip using current buffer bounds, update the overlay record, and reuse `emacs-buffer--overlay-re-sort`/tree update. Decline markers, cross-buffer moves, deleted overlays, evaporate/property-sensitive cases, and invalid input to the existing Lisp path. Expected cost target is 10k–14k instructions/op from 26.8k by removing generic subr/callout/argument handling while retaining interval maintenance. `par-move-overlay-speed3` passes 7/7 and the GNU golden check is stable.


## `overlays-at` and `overlays-in` instruction profile and design

GNU overlay query profiles use 100K byte-compiled calls and 16 overlays in a 4,096-character buffer. GNU after empty-loop subtraction: `overlays-at` 637 instructions/op and `overlays-in` 3,193. Runtime with the same overlay population: 3,812.4 and 10,541.7 instructions/op (about 6.0x and 3.3x). Top runtime `overlays-at`: `nelisp-ov--at` 2,514, public `overlays-at` 284, and another guarded `nelisp-ov--at` entry 233. For `overlays-in`: `nelisp-ov--in` 5,534, `nreverse` 1,156, `nc_boxed_subr_call` 487.

Runtime owners `emacs-buffer-overlays-at` and `emacs-buffer-overlays-in` filter the full overlay list with `cl-remove-if-not`. The list is already sorted by ascending start, so a small improvement could stop when start passes query position/end. The complete design is a per-buffer interval index updated by make/move/delete and endpoint changes, with query cost O(log overlays + matches); this avoids a full scan and list reversal while preserving GNU ordering. Expected 16-overlay query target is under 1,000 instructions for few results; indexing/update costs are O(log overlays). `par-overlay-queries-speed3` matches 7/7; golden is stable.


The first source attempt added an early stop to `emacs-buffer-overlays-at` / `emacs-buffer-overlays-in`, but the public call profile did not change: `overlays-at` 3,812.4→3,842.3 and `overlays-in` 10,541.7→10,542.5. Callgrind still attributes the work to `nelisp-ov--at` / `nelisp-ov--in` native entries. Those names appear only in generated `lisp/nelisp-fxir-native-data.el`; the source definitions are not present in the visible non-generated tree. The attempted source edits were reverted. Keep generated rows untouched. The actionable design is to expose the actual source owner to the native generator, then optimize its interval scan; expected cost remains O(log n + matches).


## `next-overlay-change` and `next-single-property-change` instruction profile/design

With a 4,096-character buffer and 16 overlays, GNU `next-overlay-change` is 416.6 instructions/op after empty-loop subtraction; runtime is 6,360.9 (15.3x). Short and multibyte overlay cases are GNU 331.6 vs runtime 3,942.0/3,945.6. Runtime top on long: `nelisp-ov--next-boundary` 3,858, `nelisp-ov--next-change` 476, `nc_late_special_p` 384.

For a `face` interval in the same shapes, GNU `next-single-property-change` is 595/618/595 instructions/op; runtime is 7,276.1/7,352.2/7,390.9 (12.2x/11.9x/12.4x). Runtime top: `nelisp--tp-scan-fwd` 3,063, `nelisp--tp-textget` 1,164, and `next-single-property-change` 1,046. The runtime's FXIR source entries have no editable non-generated definition in the tree; direct edits to generated rows are prohibited.

Design: expose query definitions at a non-generated source owner. For overlays, maintain endpoint order/index across create/move/delete and return the first endpoint after POS in O(log n); expected under 1,000 instructions for 16 overlays. For text properties, query the existing property-span tree for the next boundary directly, without repeated per-position text-get; expected O(log spans), under 1,000 instructions for a small span set. `par-next-changes-speed3` matches 8/8, and the GNU golden check is stable.


## `get-text-property` and `text-property-any` instruction profile/design

GNU Callgrind after empty-loop subtraction is 470.1/483.0/470.0 instructions/op for `get-text-property` short/long/multibyte and 618.7/617.7/618.7 for `text-property-any`. Runtime is 3,036.2/3,088.2/3,027.4 (6.4x) and 6,156.5/6,239.7/6,249.8 (about 10.0x). Runtime top for get: `get-text-property` 1,141, `nl_tp_find_run` 277, `nl_n4_push_words` 145. For any: `nelisp--w202-property-find` 1,929, `nl_tp_seek_run` 608, `nc_enter` 327.

Design: add a source-owned span query that dispatches directly to the property-span tree, carrying the property symbol/value and using one lookup for `get-text-property`; for `text-property-any`, seek to the first span at/after start and scan spans until a match or end. Preserve string objects, overlays, default properties and exact errors through fallback. Expected under 1,000 instructions for a single get and under 2,000 for a small property range, O(log spans + spans scanned). FXIR entries have no editable non-generated source in the tree, so generated rows stay untouched. `par-text-property-queries-speed3` matches 8/8; golden is stable.
## `get-buffer` string dispatch probe

GNU `src/buffer.c` tests buffer objects, then checks strings and searches the buffer alist. Runtime `get-buffer` first calls `nelisp-ec-buffer-p` before it reaches its string branch. The initial Callgrind top included that `nelisp-buffer-p` check at 177 instructions/op. I tested moving the disjoint string branch ahead of the bridge-buffer check at the `get-buffer` owner.

| Shape | Candidate before | Candidate after | Ratio | Result |
|---|---:|---:|---:|---|
| short string | 6,883 | 6,872 | 0.998x | no material change |
| 256-character string | 8,907 | 8,893 | 0.998x | no material change |
| multibyte string | 6,809 | 6,922 | 1.017x | 1.66% slower |

The candidate removed `nelisp-buffer-p` from the top profile but did not reduce the total; the multibyte shape regressed, so I reverted it. `par-get-buffer-speed3` covers short, long, multibyte, buffer object, missing-name, and type-error outputs; GNU golden is stable and all 6/6 matched on the candidate build. No `get-buffer` speed change is accepted.
## `overlay-put` source-owner probe

GNU `src/buffer.c` updates the plist, calls `modify_overlay` only when the value changes, then handles zero-width evaporation. Runtime `nelisp-ov--put` scans the plist in Lisp and repeatedly reads the overlay buffer. Baseline runtime profiles from the matching pre-edit build were 7,732.8/7,711.2/7,755.9 instructions/op for short/long/multibyte, with `nelisp-ov--put` at 1,192 in the short profile.

A trial replaced the Lisp scan with `plist-member` and bound the buffer once. The subsequent build profile was 17,294.3/17,306.6/17,300.1, with generic call/run-body dispatch dominant. The binaries were from different builds, so there is no valid A/B ratio; the candidate showed no favorable source evidence and was reverted. `par-overlay-put-speed3` covers short update, long add, multibyte, zero-width evaporation, and wrong-type error; GNU golden is stable and the candidate matched 5/5. A direct native update path remains a design gate.
A second trial kept the original Lisp property scan and only cached the overlay buffer. Its rebuilt profile was 20,740.5/20,745.6/20,654.7 instructions/op. Both source variants were reverted; the runtime owner needs a direct native update path to avoid the generic dispatch route. No speed change is accepted.
## `bolp` / `eolp` direct-helper probe

GNU `src/editfns.c` checks point against BEGV/ZV and reads the adjacent byte. I tried routing zero-argument `bolp` and `eolp` through a separate helper ahead of the existing native leaf. `par-bolp-eolp-speed3` still matched 7/7, but the rebuilt candidate profile rose to `bolp` 364.8/379.2/453.0 and `eolp` 288.8/375.7/381.0 instructions/op (short/long/multibyte). The candidate `nl_gb_fast` grew to 226 instructions from the previous profile at 188. It was reverted; this separate-call route is not accepted.

## `beginning-of-line` owner fast path

Read GNU `src/cmds.c` `Fbeginning_of_line`: it normalizes the optional line count, computes `Fline_beginning_position`, and sets point. At the runtime owner, the nil and `1` cases now compute the current line start through `nelisp--motion-bol` and update the buffer point directly, avoiding the extra `line-beginning-position` and `nelisp-goto-char` wrapper calls. Other counts and type errors keep the prior path.

`par-beginning-of-line-speed3` matched 7/7. On the matching rebuilt runtime, Callgrind no-movement short/long/multibyte counts changed from 2,590.3/2,480.0/2,466.6 to 2,451.8/2,452.3/2,451.7 instructions/op (5.3%/1.1%/0.6% lower). GNU's byte-compiled case was about 357 instructions/call, so this is a measured partial reduction and the operation remains open. Candidate top costs: `wf_bytecode_w_local_cell` 302, `emacs-cc-search-1--beginning-of-line` 286, `wf_bytecode_w_varref` 254.

## `forward-line` byte-gap search step

GNU `src/cmds.c` calls `scan_newline_from_point` once for `Fforward_line`; the runtime native owner previously called `nl_gb_eol` once for every newline. In `nl_gb_forward_line`, hoisted byte/gap layout and used `nl_gb_ffindb` directly for single-byte buffers, keeping the multibyte path on the existing character-aware search.

For a 4,096-newline buffer, byte-compiled `(forward-line 100)` with a point reset, Callgrind changed from 18,946.1 to 11,250.1 instructions/op (-40.6%). `par-line-motion` matched 68/68; beginning-of-line 7/7, count-lines 8/8, and line-number-at-pos 8/8 also matched. This reduces cost but remains above GNU; continue toward a batched nth-newline scan. The initial attempt to select nonexistent `par-forward-line-speed3` failed; `par-line-motion` is the existing comparison row.

### `forward-line` batched search probe

The owner now scans the requested number of newline bytes in one native loop for one-byte buffers, while multibyte buffers retain their character-aware path. Same 4,096-newline buffer and 100-line call measured 2,171.8 instructions/op, down from 11,250.1 for the preceding native step (88.5% below the original 18,946.1). `par-line-motion` still matched 68/68; beginning, count-lines, and line-number rows also matched.

A 4,096-character single-line buffer measured 50,065.1 instructions/op. The scalar batch loop needs a word-level no-match skip before it can be accepted for long sparse lines. This is a WIP probe, not a completed forward-line fix.

### `forward-line` word-skip WIP

- Replaced the scalar byte loop from `386eac31a` with an 8-byte no-newline skip based on the existing `nl_gb_fscan` mask, retaining scalar lane checks when a word may contain newline. This addresses the measured 50,065.1-instruction sparse-line regression while preserving the dense newline batch path.
- Native pins regenerated. Forced dynamic build is running; no comparison or performance claim for this candidate yet. Next: finish build, dump, run `par-line-motion` plus dependent line rows, and profile dense and sparse shapes before accepting or reverting.

### `forward-line` adaptive fallback WIP

- The 8-byte mask version from `1b02d0c44` failed `par-line-motion` (30? output rows mismatched); it skipped newline-bearing words in the runtime's gap representation. The safe `nl_gb_fscan` skip passed all four comparison rows but measured 3,572.9 dense and 42,902.6 sparse instructions/op.
- Reworked the one-byte native path to use the existing ffind scanner on long gaps and switch to a direct batch scan when the next newline is within one word. Pins regenerated. Forced build and comparison/profile validation are next; no performance claim yet.

### `forward-line` adaptive scan result

The word-mask attempt from `1b02d0c44` was rejected after 38/68 `par-line-motion` outputs differed. The corrected adaptive path uses `nl_gb_ffind` when the next newline is farther than one word, and a direct byte batch for short-line runs. All comparison rows now match: line-motion 68/68, beginning-of-line 7/7, count-lines 8/8, line-number-at-pos 8/8.

Callgrind for a 4,096-newline buffer and 100 lines/call fell from 18,946.1 to 2,339.1 instructions/op (-87.7%). A 4,096-character single line and forward-line 1 measured 14,349.4 instructions/op; this avoids the 50,065.1 scalar-probe cost. Dense top costs: `nl_gb_forward_line` 1,601; `nl_buf_leaf_run` 200; `nl_gb_ffindb` 114.

### `make-overlay` integer fast-path rejection

The integer-endpoint wrapper branch passed `par-make-overlay-speed3` 8/8, but the matching rebuilt runtime profile rose from 85,834.6 to 108,541.9 instructions/op (+26.5%). The transient byte-compiled override was also slower and is not valid evidence for the baked word tier. Reverted the branch. This is not a make-overlay fix.

### `bolp` and `eolp` native predicate path

| Function | Shape | Runtime before (instr/op) | Runtime after (instr/op) | Change | Top three after-profile owners |
|---|---|---:|---:|---:|---|
| `bolp` | short ASCII | 362.1 | 345.8 | -4.5% | `nl_gb_fast` 171, `wf_vl_bq` 119, `nl_gb_at` 42 |
| `bolp` | long ASCII | 363.5 | 341.2 | -6.1% | `nl_gb_fast` 171, `wf_vl_bq` 119, `nl_gb_at` 42 |
| `bolp` | multibyte | 485.9 | 468.8 | -3.5% | `nl_gb_fast` 171, `nl_gb_at` 122, `wf_vl_bq` 119 |
| `eolp` | short ASCII | 367.8 | 329.4 | -10.4% | `nl_gb_fast` 172, `wf_vl_bq` 118, `nl_gb_at` 42 |
| `eolp` | long ASCII | 346.9 | 347.4 | +0.1% | `nl_gb_fast` 172, `wf_vl_bq` 118, `nl_gb_at` 42 |
| `eolp` | multibyte | 494.2 | 443.0 | -10.4% | `nl_gb_fast` 172, `nl_gb_at` 122, `wf_vl_bq` 118 |

GNU `editfns.c` returns `t` for `bolp` at `PT == BEGV` or when the preceding byte is newline; `eolp` checks `PT == ZV` or the following byte. The native path now dispatches ids 56/57 into a focused predicate helper before the general character and line-motion cases. `par-bolp-eolp-direct3` plus the existing predicate row passed 14/14 outputs; forward-motion and line-motion regression rows passed 89/89 outputs. Profiles used Callgrind, 500 measured iterations after 50 warmups, with setup outside the measured loop.

### `char-after` and `char-before` native reader leaf

GNU `src/editfns.c` resolves the optional position and delegates to the buffer character reader. The runtime compiler lowers `char-before` into `char-after` with an explicit position, so the runtime owner can share the existing fast integer reader while leaving the zero-argument `char-after` path unchanged. The guard is restricted to one integer argument; other arities and types continue through the established checked path.

| Function | Shape | Runtime before (instr/op) | Runtime after (instr/op) | Change | Top three after-profile owners |
|---|---|---:|---:|---:|---|
| `char-after` | short ASCII, current point | 353.4 | 331.3 | -6.3% | `nl_gb_char_leaf` 182, `wf_vl_bq` 108, `nl_gb_fast` 31 |
| `char-after` | long ASCII, explicit position | 353.7 | 337.0 | -4.7% | `nl_gb_char_leaf` 186, `wf_vl_bq` 108, `nl_gb_fast` 31 |
| `char-after` | multibyte, current point | 516.5 | 327.9 | -36.5% | `nl_gb_char_leaf` 182, `wf_vl_bq` 108, `nl_gb_fast` 31 |
| `char-before` | short ASCII, current point | 579.7 | 470.0 | -18.9% | `wf_vl_bq` 211, `nl_gb_char_leaf` 182, `wf_vmproto_run` 50 |
| `char-before` | long ASCII, current point | 593.0 | 470.8 | -20.6% | `wf_vl_bq` 211, `nl_gb_char_leaf` 182, `wf_vmproto_run` 50 |
| `char-before` | multibyte, current point | 849.9 | 481.7 | -43.3% | `wf_vl_bq` 211, `nl_gb_char_leaf` 182, `wf_vmproto_run` 50 |

The focused `par-char-around-direct3` row passed 9/9, including narrowing, marker positions, and error cases. Regression rows for both predicate paths, forward-char, and line motion passed 103/103 outputs. Callgrind uses 500 measured calls after 50 warmups; setup is outside the measured loop.

### Character reader explicit-position bounds check follow-up

The explicit integer path in `nl_gb_char_leaf` no longer decodes or validates current point. It still checks BEGV/ZV, validates the integer argument, handles out-of-range positions, and reads the adjacent character. Nil position continues to mean current point and retains its point check. `par-char-around-direct3` passed 9/9; the predicate, forward-char, and line-motion guard rows passed 103/103.

| Function | Shape | Prior leaf (instr/op) | Follow-up (instr/op) | Change | Top three follow-up owners |
|---|---|---:|---:|---:|---|
| `char-after` | short ASCII, current point | 331.3 | 330.5 | -0.2% | `nl_gb_char_leaf` 182, `wf_vl_bq` 108, `nl_gb_fast` 31 |
| `char-after` | long ASCII, explicit position | 337.0 | 329.9 | -2.1% | `nl_gb_char_leaf` 180, `wf_vl_bq` 108, `nl_gb_fast` 31 |
| `char-after` | multibyte, current point | 327.9 | 322.5 | -1.6% | `nl_gb_char_leaf` 182, `wf_vl_bq` 108, `nl_gb_fast` 31 |
| `char-before` | short ASCII, current point | 470.0 | 473.6 | +0.8%* | `wf_vl_bq` 211, `nl_gb_char_leaf` 176, `wf_vmproto_run` 50 |
| `char-before` | long ASCII, current point | 470.8 | 465.6 | -1.1% | `wf_vl_bq` 211, `nl_gb_char_leaf` 176, `wf_vmproto_run` 50 |
| `char-before` | multibyte, current point | 481.7 | 468.0 | -2.8% | `wf_vl_bq` 211, `nl_gb_char_leaf` 176, `wf_vmproto_run` 50 |

*The 3.6-instruction short-shape difference is below the documented Callgrind noise floor (about 1,800 total instructions over 500 calls). The long profile was repeated three times; the median is shown because the run spread was 317.9–344.2 instructions/op.

### Beginning-of-line cache guard rejected

GNU `src/cmds.c` implements `beginning-of-line` by computing `line-beginning-position` and setting point. An Anvil edit simplified the cache-stability predicate in `emacs-cc-search-1--with-line-cache`. The comparison row still matched 7/7, but changing this macro prevented `emacs-cc-search-1--beginning-of-line` from reaching its prior FXIR path: the comparable no-movement profile rose from 2,451.8 to 3,691.1 instructions/op and showed generic `m5_fx_run_body`/subr dispatch. The macro was restored; a matching re-bake returned 2,450.5 instructions/op with the FXIR owner in the top profile. No beginning-of-line fix is counted.

### `make-overlay` marker validation probe rejected

GNU `src/buffer.c` checks endpoint markers belong to the target buffer, then coerces each endpoint to a fixnum before clipping and tree insertion. I cached the two marker predicates in `nelisp-ov--make-overlay` and used marker-position directly after the same-buffer check to avoid the repeated type and buffer checks in `nelisp-ov--pos`. The marker comparison row remained equal at 8/8, but same-shape 100-call Callgrind was 95,938.5 before and 95,976.9 after (within noise and not an improvement). Reverted the owner; no make-overlay speed change is accepted.

### `set-marker` same-buffer integer branch rejected

GNU `src/marker.c`'s `set_marker_internal` clips a fixnum and directly updates the character position for an existing marker. I tried a Lisp owner branch for the same-buffer integer case. Its focused `par-set-marker-direct3` row matches GNU 10/10, and the existing marker row remains 5/5, but same-build Callgrind across short/long/multibyte shapes changed 511.6/517.5/516.0 to 517.4/523.8/521.5 instructions/op (+1.1%/1.2%/1.1%). Reverted the branch. The new comparison row remains for full setter corner coverage.

The next design is a direct native marker leaf at the `set-marker` owner: accept a marker record, same-buffer live target, and fixnum; clamp to `[1, buffer-length+1]`; write the position slot; decline all other cases to the existing Lisp path. This should remove the measured 302-ish instructions/op in the setter's bytecode and interpreter call chain, targeting below 200 instructions/op while preserving the marker list and insertion type. The Lisp-only branch failed because it retained the generic word-call work and added a branch.

### `subst-char-in-region` multibyte correctness follow-up

The remaining mismatch was in the active package-owned host route, `emacs-buffer-builtins--host-subst-char-in-region`; the similarly named prelude implementation is shadowed and was restored unchanged. GNU `editfns.c` scans each character's encoded bytes and writes the replacement bytes in place. The runtime host and ec helpers now stage multibyte text in a character vector, update characters there, then convert it back to a string before the existing replacement and bookkeeping path. ASCII keeps the previous string-copy path. This fixes the non-ASCII `aset` error for equal-width replacements.

`par-subst-char-in-region-speed3` now matches 10/10. Its GNU golden was regenerated and confirmed byte-identical from `/tmp` with `LC_ALL=C.UTF-8 TZ=UTC`. Callgrind of a 100-iteration alternating long ASCII pair reported 156,681 instructions/pair; a 64-character multibyte pair reported 157,271. Those pair profiles are not comparable with the earlier one-sided 54,120,216-instruction scan, so no speed improvement is claimed. The direct equal-byte-width scan design remains necessary for speed.


## `line-number-at-pos` nil-position fast path WIP

The GNU 31.1 owner is `Fline_number_at_pos` in `src/fns.c`: nil/omitted POS takes `PT_BYTE` directly and counts from BEGV_BYTE; only explicit POS is validated. The runtime owner now skips the buffer-size query and range check when POS is nil, preserving explicit-position checks and narrowing behavior. `par-line-number-at-pos-speed3` now covers 10 corners including explicit nil and nil at narrowed point-min; GNU golden is generated under C.UTF-8/UTC and the row matches 10/10.

The same-form baked baseline was 7,344.5 instructions/op (1,000 calls). Loading the edited definition into the older prebuilt dump produced 85,649.3 instructions/op because it selected the interpreted reload path; this is not a comparable measurement and is not counted as a speed fix. Baking with `target/nelisp` failed on the stale runtime (`void-function nelisp--gb-edit`). A forced dynamic rebuild is still running; do not accept the fast path until a same-image Callgrind before/after and neighboring rows are measured. Current comparison totals: 50 rows / 567 outputs, all equal; 11 speed fixes, 25 speed-open.


## `line-number-at-pos` nil path rejected after same-image profiling

The nil-position source edit was reverted because a same-binary Callgrind comparison showed no reliable gain. The 1,000-call baked baseline was 8,921.8 Ir/op; the edited dump was 8,909.5 Ir/op (-0.14%, within run noise). GNU Emacs 31.1 used the same byte-compiled 1,000-call driver and a no-op byte-compiled funcall loop: 136,070,698 minus 135,723,672 = 347,026 Ir total, or 347.0 Ir/op. Runtime's top three after rows remained `m5_fx_run_body` 3,969, `m5_fx_call_subr_resolved` 524, and `m5_fx_callout_prepared` 522. Existing census timing for short calls is GNU 0.0107s vs runtime 0.2668s per 200K calls (24.9x); that gap remains open.

The branch source is back to its baseline owner definition. The expanded `par-line-number-at-pos-speed3` row and GNU golden remain as comparison coverage for explicit nil and nil at narrowed point-min; the original dump matched 10/10 after the revert. Totals: 50 rows / 567 outputs, all equal; 11 speed fixes, 25 speed-open. No gain claimed.


## `forward-char` native in-range reuse rejected

At `nelisp--motion-forward-char`, tried routing the in-range forward case through the existing `nelisp-ec-forward-char` native entry while preserving the boundary/error branches. GNU `src/cmds.c` `Fforward_char` delegates to `move_point`; runtime before/after Callgrind, same binary/dump driver: 385.6 → 388.1 Ir/op (+0.65%). GNU 31.1 same byte-compiled 1,000-call driver minus a byte-compiled no-op funcall loop: 135,927,334 − 135,805,454 = 121,880 Ir total, 121.9 Ir/op. Top after rows stayed `nl_buf_leaf_run` 171, `wf_vl_gen` 109.8, and `wf_vmproto_run` 52.2. The change did not usefully reduce dispatch cost and was reverted. Both `par-forward-char-speed3` (7/7) and `par-forward-char-direct2` (14/14) matched GNU on baseline and edited dumps. No speed fix counted.


## `goto-char` direct leaf improvement

A native path already exists at `nl_buf_leaf_more` (ID 43), but it first reads and validates the old point even though GNU `Fgoto_char` only needs the argument, BEGV/ZV, and buffer length to clamp and store the new point. Baseline Callgrind, 1,000 calls: short ASCII 314.6, long ASCII 305.4, multibyte 314.6 Ir/op. GNU 31.1 short ASCII, same byte-compiled driver minus no-op loop: 135,831,703 − 135,717,443 = 114,260 / 1,000 = 114.3 Ir/op. The native owner is split before its shared old-point reads for ID 43, preserving the existing checks/fallback for IDs 46–49 and invalid arguments.

`par-goto-char-speed2` matches 8/8, including restricted-bound clamps, marker, clamping, multibyte, and error data. Three 1,000-call `native-profile.py` profiles (short/long/multibyte) measured 314.6/305.4/314.6 Ir/op before and 300.7/298.8/295.1 after the old-point-read change (-4.4%/-2.2%/-6.2%). GNU Emacs 31.1 short: 114.3 Ir/op from a byte-compiled driver minus its empty-loop driver. First-change top three: `nl_buf_leaf_run` 101, `nl_buf_leaf_more` 89, `wf_vl_bq` 62 Ir/op. `par-bolp-eolp-speed3` matched 7/7. The old baseline dump is rejected by the rebuilt binary, so these counts are from saved matching builds rather than a same-binary pair. Count the first change as one fixed function. Totals: 50 comparison rows / 568 equal outputs, 12 speed fixes, 24 open.

A second direct-dispatch experiment reached 278.6/262.4/265.5 Ir/op, but exceeded the 0.3% limit on neighboring `bobp`/`eobp` profiles and was reverted. Its goto-char counts are not accepted as a speed fix.

## Other attempts

The earlier `nelisp-ov--put` same-value source edit was reverted: loading the edited prelude helper did not refresh its harvested FXIR row; the baked dump still showed the original IR, and `nc1-harvest` reported `skip recompile-differs`. Its 4,203.1 → 4,200.3 Ir/op numbers are invalid for that source edit and are not a speed fix. The short `forward-line` current profile is 1,057.5 Ir/op vs GNU 563.5; long dense lines are 2,303.8 vs GNU 2,891.8. No change made there.


### Same-root follow-up after executor recovery

The retained first-change source completed a forced dynamic build and runtime-dump bake; `/tmp/goto-root-base.dump` matches `target/nelisp-dynamic`. With this exact build, `par-goto-char-speed2` passes 8/8 and `par-bolp-eolp-speed3` passes 7/7. I also re-ran the rejected dispatch candidate against the retained build with the same root, setup, and 3,000-call Callgrind driver: `bolp` 287.9→286.4 Ir/op (-0.52%), `eolp` 283.9→286.5 (+0.92%). The candidate remains reverted because `eolp` exceeds the 0.3% cap.


### `line-number-at-pos` nil-argument fast-path attempt rejected

GNU `src/fns.c` uses `PT_BYTE` directly for nil position, then clamps to accessible bounds unless ABSOLUTE. I split the runtime owner so nil skipped `nelisp-buffer-size` and explicit-position range validation while preserving the explicit path. `par-line-number-at-pos-speed3` matched 10/10 both on baseline and the candidate. The source-built candidate lost the prior FXIR owner and entered generic `m5_fx_run_body`: matching short/long/multibyte Callgrind changed 4,494.0/4,492.2/4,494.4 to 6,106.1/6,105.4/6,109.3 Ir/op (+35.9%/+35.9%/+35.9%). Reverted the edit. GNU's existing wall-time census is 24.9x slower than GNU only on the short query; no candidate speed fix is accepted.

The next design, if this function is revisited, is an owner-level native leaf for nil/fixnum/marker plus ABSOLUTE that uses the existing buffer byte-position and newline-count helpers, preserving the FXIR route for all fallback cases. Expected common current-point cost: one native leaf dispatch, PT/BEGV or BEG selection, then the existing newline scan, avoiding repeated Lisp getter calls; estimate must be measured against GNU and the prior FXIR path.


### `beginning-of-line` unchanged-point write removal

The no-movement path in native `nl_gm_line` now returns handled when its computed target equals point, so it skips `wf_dirty_escape` and the point-slot write. GNU `src/cmds.c` implements `Fbeginning_of_line` through line-start calculation and point movement. With a persistent current buffer and point already at beginning-of-line, same-root Callgrind short/long/multibyte fell 2,451.5/2,453.3/2,452.8→2,427.9/2,426.4/2,427.3 Ir/op (-0.96%/-1.10%/-1.04%). GNU 31.1 short was 357.0 Ir/op from its byte-compiled loop minus the empty loop. After top three: `wf_bytecode_w_local_cell` 302, `emacs-cc-search-1--beginning-of-line` 286, `wf_bytecode_w_varref` 254; `nl_gm_run` is next at 205.

`par-beginning-of-line-speed3` matched 7/7; neighbor rows matched: `par-bolp-eolp-speed3` 7/7, `par-forward-char-speed3` 7/7, `par-count-lines-speed3` 8/8, `par-line-number-at-pos-speed3` 10/10. Same-root neighbor instruction changes: forward-line 530.7→527.5 (-0.60%), bolp 291.6→289.2 (-0.82%), eolp 339.8→339.4 (-0.12%), line-number-at-pos 3,997.9→3,998.4 (+0.012%), count-lines 18,059.9→18,057.0 (-0.016%); none rose by 0.3%. This is an accepted reduction, but beginning-of-line still costs 6.8x GNU on the measured no-movement short case; it is not at GNU parity yet.

### `insert-char` rejected repeated-string candidate

Tried replacing the multibyte non-inherit `apply concat (make-list n piece)` construction with `make-string n character` in the runtime `insert-char` owner. GNU 31.1 `src/editfns.c` constructs encoded characters in a fixed-size stack buffer and inserts chunks. The candidate passed `par-insert-char-speed3` 8/8, including multibyte, inheritance, errors, and unibyte truncation. Callgrind candidate pair profiles were 77,963.3 Ir/op for one ASCII char (baseline 77,965.2), 284,423.3 for 4,096 ASCII (baseline 115,612.7), and 421,552.9 for 4,096 multibyte (baseline 257,211.7). GNU pair figures were 6,588.0 / 77,365.5 / 130,078.7. The long shapes regress substantially, so the candidate was reverted. No `insert-char` speed fix is counted. Top candidate functions for long ASCII were `m5_fx_run_body` 17,505, `nl_capture_filter_contains` 14,864, and `nl_gb_put` 9,769; for multibyte, `nl_u8_fill` 151,588, `m5_fx_run_body` 17,505, and `nl_capture_filter_contains` 14,864. GNU's chunked C implementation points to a native insertion path as the needed design.

### `insert-and-inherit` no-property loop candidate rejected

At `packages/emacs-lib-core/src/emacs-cc-census-buffer-w202.el`, guarded the per-character property loop with `(when properties)`, because an empty inherited plist cannot attach any properties. `par-insert-and-inherit-speed3` matched 7/7 under source loading. For a persistent 4,200-character ASCII buffer with no text properties, Callgrind measured 102,819.2 Ir/op before and 102,845.5 after for inserting/deleting 4,096 characters; this is effectively unchanged and slightly worse. Top before/after were buffer insertion units (`m5_fx_run_body`, `nl_gb_put`, `nl_gb_substring`, `nl_gb_insert_run`, `nl_ec_insert`); the property loop was not among the dominant costs. The guard was reverted. No speed fix is counted. Next design would need a native insert-and-inherit path that shares the buffer insertion batch, preserving sticky-property behavior; no safe cost estimate from this profile.

### `subst-char-in-region` direct gap scan design

Its byte-compiled prelude owner copies the region, maps every character through `aref`/`aset`, then copies or reinserts the result. Callgrind on a persistent 4,096-character matching ASCII region measured 108,227,457.6 Ir/op for two substitutions (one pair), with the top rows dominated by the word-code runner/call dispatch and primitive runner; it is orders of magnitude above the one-row table's GNU and runtime elapsed times only after this particular pair setup, so recheck pairing before using it as a ratio. GNU `src/editfns.c` scans buffer bytes and writes matching encoded characters in place. A direct native owner would validate arguments/bounds once, scan the gap buffer byte/character representation once, mutate equal-width target bytes in place, and only update modified/tick/change hooks if the first match occurs. Expected work is O(region bytes) with constant per-byte comparison and no region-sized allocation; current Lisp is O(region chars) plus two region copies and per-character Lisp dispatch. This requires a new native entry and careful hook/undo/property semantics, so the design is recorded and the next function is taken.

### `overlays-at` result-list candidates rejected

Profiled `overlays-at` with 100 overlapping overlays, one persistent 200-character ASCII buffer, and a 1,000-call query loop. Baseline was 81,396.0 Ir/op; the candidate that returned the sole `overlay-lists` list directly measured 81,403.9, showing that the package census helper was not on the active prelude/FXIR path. The active owner is prelude `nelisp-ov--at`, backed by `nelisp-itree`; it collects matches in ascending tree order by consing, then `nreverse`s to restore order. A tail-append candidate preserved outputs (overlay query 7/7, iterator 53/53, overlay creation 8/8, movement 7/7) but fell off the FXIR fast path: 548,966.3 Ir/op. Reverted both edits. GNU `src/intervals.c` uses interval-tree traversal; this task needs either an FXIR-supported reverse traversal or a native ordered result builder. No gain is claimed.

### `overlay-put` same-value fast paths rejected

The prelude `nelisp-ov--put` is the active owner. Baseline repeated `face`=`bold` updates on a persistent overlay cost 4,204.3 Ir/op; top entries included `nelisp-ov--put` 1,192, `m5_fx_run_body` 650, bytecode `eq` 441, and `nelisp-ov--prop-flags` 281. A direct plist-loop same-value check passed `par-overlay-put-speed3` 5/5 but fell off FXIR and cost 15,730.6 Ir/op. A guarded lookup of same non-nil unflagged values also passed 5/5 but cost 12,031.4. Both were reverted. GNU's local timing table gives short same-value updates 0.0004 s vs runtime 0.0090 s (22.5x); no GNU Ir figure is available. A successful fix likely needs a native leaf that validates the overlay, searches its plist once, returns immediately for an unchanged unflagged value, and preserves category/field cache and zero-width evaporate behavior.

### `next-overlay-change` tree scan design

On a persistent 200-character buffer with 100 overlapping overlays, repeated `next-overlay-change 50` cost 65,500.4 Ir/op. The top three were `nelisp-ov--next-boundary` 55,534, `nc_late_special_p` 3,456, and `bf_eq2` 2,756. The active tree walk locates the first interval by augmented max limit, then visits all intervals covering POS to find the minimum end boundary; this work is O(k) in active overlap count. GNU's census wall figure is 0.0002 s vs runtime 0.0044 s (22x); GNU Ir is unmeasured. A faster design needs interval-tree augmentation for minimum end among intervals covering a point, or another indexed boundary structure; expected query cost O(log n) rather than O(k), with O(log n) update maintenance. No code change is claimed.

### `overlays-in` indexed result design

For the same 100-overlay persistent setup, `overlays-in 50 51` measured 91,379.8 Ir/op; top three were `nelisp-ov--in` 47,047, `nreverse` 9,099, and `nc_boxed_subr_call` 7,448. The existing interval-tree scan prunes by subtree max limit, but visits all overlapping intervals and reverses its collected result to preserve tree order. The tail-builder experiment for `overlays-at` fell out of FXIR, so the required design is a compiler-supported reverse iterator or native ordered builder, with expected O(log n + k) traversal and O(k) output construction while preserving inclusive empty-overlay and end-of-buffer cases. GNU wall figure is 0.0008 s vs runtime 0.0126 s (15.8x); GNU Ir is unmeasured.

The text-property public functions already use native-oriented prelude helpers: `text-property-any` delegates to `nelisp--w202-property-find`, and `next-single-property-change` uses a buffer-root scan in `nelisp--tp-forward-change`. Changes need to extend those helpers only for shapes they decline, while preserving fallback validation.

### Additional native-profile checks

On persistent buffers, `get-text-property` at a set property measured 3,046.5 Ir/op; top three `get-text-property` 1,141, `nl_tp_find_run` 277, `nl_n4_push_words` 146. `text-property-any` across a 4,096-character buffer with a match at position 2 measured 6,328.9; top `nelisp--w202-property-find` 1,929, `nl_tp_seek_run` 532, and `nc_enter` 327. `next-single-property-change` from an untagged character into a long tagged run measured 6,361.8; top `nelisp--tp-scan-fwd` 2,167, `nelisp--tp-textget` 1,164, and `next-single-property-change` 1,046. These common numeric current-buffer cases already reach the native text-property scan helpers; any further change needs to remove wrapper overhead without bypassing bounds, category, alias, or object validation. GNU instruction figures were not collected for these profile-only checks.

Marker checks on a persistent short buffer measured `make-marker` at 2,808.9 Ir/op (top `m5_fx_run_body` 473, `wf_bytecode_execute_frame` 324, `m5_fx_call_subr_resolved` 170) and `set-marker` at 540.7 Ir/op (top `wf_sm_kernel` 208, `wf_vl_gen` 163.8, `wf_vmproto_run` 92.5). The local wall census for markers is highly shape-sensitive; a native marker allocation/chain design is needed before claiming parity.

### `compare-buffer-substrings` direct reader design

Comparing the same 1,024-character ASCII slice of a persistent buffer cost 75,231.0 Ir/op. The top three were `m5_string_compare_range` 47,210, `nl_gb_substring` 4,566, and `m5_fx_run_body` 4,010; the current runtime copies two substrings before comparing them. GNU `src/editfns.c` validates each buffer range, converts character positions to byte positions once, and compares characters directly from each gap buffer. The new design needs a native buffer-range comparator that receives two buffers and char bounds, validates/clamps with GNU-compatible errors, maps byte offsets once, then scans at O(min(lengths)) without temporary strings. It must preserve case-fold search and multibyte/unibyte character ordering. This is a separate native primitive; no code change or gain is claimed.

### `make-overlay` current profile and design gate

On the persistent short buffer, `make-overlay 1 3` followed by `delete-overlay` measured 81,472.8 Ir/op. Top three were `m5_fx_run_body` 23,729, `m5_fx_call_subr_resolved` 6,914, and `nl_n4_push_words` 3,649.9; interval removal/insertion also cost 2,171/1,961. This confirms the dominant cost spans allocation, registration, and teardown. GNU's census showed large runtime gaps, but no GNU Ir figure was taken. A direct create leaf must allocate the overlay record, normalize integer/marker bounds, and insert into the existing interval tree with O(log m) update; deletion remains a separate operation and both paths retain marker advance and ownership rules.
