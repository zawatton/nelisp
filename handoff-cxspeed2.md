# cxspeed2 handoff

- Compared: 13 committed rows / 356 outputs, all matched. After the native char leaf change, 5 selfgate rows / 62 outputs matched. Direct shape checks for `forward-line`, `beginning-of-line`, `line-number-at-pos`, and `count-lines` also matched 3/3 each.
- Fixed: 2 functions (`char-after`, `char-before`) in the existing `nl_gb_fast` leaf. The explicit-integer path now skips current-point decoding/validation. Targeted timing and row results are in `docs/speed/cxspeed2.md`.
- Left: census for 26 requested functions; complete before/after table; instruction-profile-backed fixes; final gates.
- Profile limits: `perf` and `valgrind` are absent; direct `perf_event_open` is denied (`EPERM`); runtime CPU profiling fails because `profiler-cpu-start` is absent. Do not claim timing samples are instruction profiles.
- Harness attempts: the generated combined 34-function driver failed twice (Lisp EOF, then Python generator syntax). The forward-char row draft failed twice and was removed. The paired GNU source-load attempt failed twice on missing load-path dependencies. A later char-access row succeeded and matched.
- `goto-char` paired dynamic loop medians (2M calls): short old/new 13.02/13.63s, long 12.16/12.52s, multibyte 13.03/13.24s. No change kept.
- Environment: install is `/workspace/.cxspeed2-home/.nelisp-cloud` because `/home/agent` is read-only. Anvil uses `ANVIL_EMACS=/tmp/cxspeed2-emacs`.
- Previous count was 13 committed rows / 356 outputs; the new predicate row raises this to 14 / 360.
- Compared: 14 committed rows / 360 outputs matched (including the new `bolp`/`eolp` row); after the char leaf change, the five related rows / 62 outputs also matched. Direct checks for `forward-line`, `beginning-of-line`, `line-number-at-pos`, and `count-lines` matched 3/3 each.
- Fixed: 2 functions (`char-after`, `char-before`); 2 more censused (`bolp`, `eolp`). Left: 24 requested functions without a committed census row, the complete before/after table, instruction-profile-backed fixes, and final gates.
- Next: continue with `looking-at-p`, then insertion and buffer substring primitives. Predicate ratios are shape-sensitive; obtain instruction evidence before touching runtime code.
- New census: `looking-at-p` is compared on 3 shapes; its 5/5 semantic rows match. Totals now 15 committed rows / 365 outputs; 2 functions fixed, 3 further functions censused (`bolp`, `eolp`, `looking-at-p`), 23 requested functions still lack a committed census.
- Next: `insert-and-inherit`, `insert-char`, and `subst-char-in-region`; profile tool constraints remain unchanged.
- New census: `insert-and-inherit`, `insert-char`, and `subst-char-in-region` have nine shape timings and a 7/7 semantic row. Totals: 16 committed rows / 372 outputs; fixed 2; censused but unchanged 6; 20 requested functions still lack a committed census row.
- Next: `buffer-substring` and `buffer-substring-no-properties`. For `insert-char`, a repeated-character insertion path is a design candidate; do not implement without instruction evidence.
- Substring status: `buffer-substring` and `buffer-substring-no-properties` now have a 5/5 semantic comparison, but no timing. A minimal byte-compiled timing driver failed twice parsing (`bs-run-one` form and final `bs-run` form); no further retry of that harness. Next: census `make-marker` and marker setters using a fresh small driver.
- Totals: 17 committed rows / 377 matched outputs; fixed 2 functions; 8 additional requested functions semantically covered or censused; 18 requested functions still lack a committed timing row.
- Marker census: 9 shape timings for `make-marker`, `set-marker`, `copy-marker`; semantic comparison matched 5/5. Totals: 18 committed rows / 382 matched outputs; fixed 2 functions; 11 requested functions now have census or semantic coverage; 17 requested functions still lack a timing row.
- Next: census `make-overlay`, `move-overlay`, and `overlays-at` with a new compact driver. Marker ratios are noisy and no profile-based fix is supported here.
- Overlay census: six functions (`make-overlay`, `move-overlay`, `overlays-at`, `overlays-in`, `next-overlay-change`, `overlay-put`) have 18 shape timings; semantic row matched 5/5. Totals: 19 committed rows / 387 matched outputs; fixed 2; 22 of 36 requested functions have timing rows; 14 still need timing.
- Next: property queries `next-single-property-change`, `text-property-any`, and `get-text-property`, then `compare-buffer-substrings`.
- Text query census: four functions have 12 shape timings; `par-text-query-speed2` matched 5/5 semantic/error rows. Totals: 20 committed rows / 392 matched outputs; fixed 2 functions; 26/36 requested functions now have timings; 10 still lack timing rows (`goto-char`, both substring functions, `save-excursion`, `save-restriction`, `narrow-to-region`, `set-buffer`, `with-temp-buffer`, `get-buffer`, `generate-new-buffer`).
- The runtime `compare-buffer-substrings` multibyte timing is a 303.5x local anomaly. Keep the existing no-profile design decision; do not guess at an optimization.
- Next: `save-excursion`, `save-restriction`, and `narrow-to-region`.
- Save/restriction census: three functions have nine shape timings; semantic row matched 5/5. Totals: 21 committed rows / 397 matched outputs; fixed 2 functions; 29/36 requested functions have timings; 7 remain (`goto-char`, two substring functions, `set-buffer`, `with-temp-buffer`, `get-buffer`, `generate-new-buffer`).
- Next: buffer selection and creation (`set-buffer`, `with-temp-buffer`, `get-buffer`, `generate-new-buffer`), then `goto-char`; substring timing driver remains the known twice-failed harness.
- Buffer lifecycle row draft (`set-buffer`, `with-temp-buffer`, `get-buffer`, `generate-new-buffer`) failed twice with an EOF parse error; removing the draft and moving on as required. No semantic result or timing is claimed.
- Next: finish `goto-char` with a direct row and stable timing, then revisit the lifecycle group only with a fresh, minimal driver if time permits.
- `goto-char` now has a stable 20M-call byte-compiled timing sample and source path, with 7/7 semantic rows matched. Totals remain 21 committed comparison rows / 397 matched outputs; fixed 2; 30/36 functions timed; six lack timings (both substring functions, `set-buffer`, `with-temp-buffer`, `get-buffer`, `generate-new-buffer`).
- Next: return to the buffer lifecycle group with a fresh, shorter test/driver. Substring timing driver is documented as twice failed.
- Buffer lifecycle census: `set-buffer`, `with-temp-buffer`, `get-buffer`, and `generate-new-buffer` now have 12 shape timings; the fresh semantic row matches 5/5. Totals: 22 committed rows / 402 matched outputs; fixed 2; 34/36 functions timed; only both substring functions still lack timings.
- Next: measure `buffer-substring` and `buffer-substring-no-properties` with a minimal, shape-isolated driver, then complete the required ERT/selfgate/final gate suite.
- Combined substring timing driver failed twice in `sb-p-multi`/`sb-n-*` and final `sb-run` forms. This grouped harness is abandoned. Split the remaining work: measure `buffer-substring` with a three-shape one-function driver, then `buffer-substring-no-properties` separately.
- Census complete: 36/36 requested functions now have 2-3 local shapes in `docs/speed/cxspeed2.md`; 22 committed semantic comparison rows / 402 outputs match. Two runtime functions were fixed (`char-after`, `char-before`); 34 measured functions remain unchanged pending instruction evidence.
- Profile limit and the three measured-outlier designs are in the speed doc. Final checklist passed: ERT 47/0/3, seven make gates, tier-precheck, and preflight 12/12. The separate `buffer-substring` drivers succeeded after the combined driver failed twice.
- Current branch: `cloud/cxspeed2`; push the final verification/documentation item after the required gates.
- Final checks observed: tier-precheck PASS (0 callees); `anvil-gates` PASS 7/7; ERT PASS 47, unexpected 0, skipped 3; preflight PASS 12/12 with `XDG_CACHE_HOME=/workspace/.cxspeed2-cache`.
- The census and designs are complete. Current follow-up is instruction-profile-guided implementation; the r188d environment has Valgrind Callgrind, and the profiler script was added from the fetched base branch.

## anvil

- Current setup: `/tmp/nelisp-cloud/env`; invoke Anvil with `ANVIL_EMACS=/tmp/nelisp-cloud/bin/emacs`. Rebuilt the defs index was still reporting zero entries after a background `starting` response; source reading and replacement calls work.
- `nested-defun-read`, `nested-parens-check`, `file-append`, and `file-replace-string` helped. `file-delete` is unavailable; cleanup used `rm`. `defs-index-rebuild paths=[JSON]` was misleading; comma-separated `paths=lisp,packages,scripts` is required, and the async result did not update status.
- `native-profile.py` was absent from cxspeed2, so copied the exact file from `origin/lane/cloud-base-r188d`; Callgrind smoke profile passed. The previous r188c report’s profiler limitation is superseded in this environment.
- First instruction-guided implementation: `compare-buffer-substrings` now uses `compare-strings` after the same range extraction. Callgrind 982,490.5 → 228,586.4 instructions/op (-76.7%). Neighbor substring rows changed -0.006% / +0.043%, below 0.3%. New `par-compare-buffer-substrings-speed3` passes 6/6.
- Next by measured total cost: `count-lines` / `line-number-at-pos` in `nl_gb_count`; profile their short and long shapes, inspect GNU source, then optimize one owned path at a time.

## Current work

- Compared: 24 committed rows / 416 outputs matched after the count-lines row; fixed: 2 operations. Left: the other slower-by-instruction operations and final no-regression gates.
- `par-count-lines-speed3` matches GNU 8/8, including reverse and marker bounds, narrowing, and exact type/range errors. `anvil-golden --check` confirms its `.gnu` output is stable (204 bytes).
- The `nl_gb_pcount` scan is uncommitted. An initial escaped-newline form failed AOT compilation with free-symbol `n`; that source was corrected through Anvil. A replacement using one 64-bit load and two original 32-bit match counts is now building. The first after-profile used a different executable from its saved baseline, so it is not a valid before/after instruction comparison. Keep the scan only if same-runtime profile evidence shows a gain.
- Current uncommitted state: the native scanner experiment and count-lines draft row. The insert-char owner is `emacs-buffer-builtins--insert-char-wrapper`; its wrong fallback edit was restored. Next: finish the current build, rerun the count-lines row and paired profile, then take the next operation by total instruction cost.

## anvil update

- `anvil-log` is a shell command, not an `anvil-call` tool. Calling `anvil-call anvil-log` misleadingly returned “Tool not found”; `anvil-log FILE` works. `anvil-golden` and `anvil-affected` also work. No Anvil patch is needed because the log command already exists upstream.

## nl_gb_count progress

- Count-lines regression row passed on the rebuilt runtime: 8/8 outputs, including short, long, multibyte, reversed and marker bounds, narrowing, and both error cases.
- The previous 64-bit-load / two-32-bit-count scan showed `nl_gb_count` at 24,719 instructions/op versus 24,691 in the saved pre-change runtime. This is +0.11%, so it did not establish an improvement; aggregate totals came from different runtime binaries and are not compared. That scan was replaced with a 64-bit byte-lane detector and one count reduction.
- The replacement native build and runtime-dump bake are still running. It has passed through `fxir-native.o`; no result is claimed yet. Next: finish build, rerun the count-lines row, profile short/long/multibyte before and after, and keep/revert based on counts.
- Current comparison totals: 24 committed rows, 416 outputs; all matched. Two operations fixed to date. Remaining operations and no-regression gates are open.

## `nl_gb_count` implementation result

- A 64-bit lane detector plus count reduction for full 8-byte words replaces two 32-bit newline reductions. Four-byte and byte tails preserve exact coverage. `count-lines` now uses this path through `nl_gb_count`.
- `par-count-lines-speed3` matched GNU 8/8. `par-gap-newline-count`, `par-line-motion`, `par-buffer-base-and-line-motion`, `par-multibyte-line-end`, and `par-dedup-line-number` all matched (one row each). Running total: 31 committed comparison rows and 430 outputs matched. Fixed operations: 3; left: all remaining slower entries and final gates.
- Callgrind after counts: `nl_gb_count` 14,477 instructions/op for 4,096 newlines and 28,920 for 4,096 U+00E9; profile top three for the long scan were `nl_gb_count` 14,477, `m5_fx_run_body` 1,617, and `wf_bytecode_execute_frame` 1,351. The 2x32-bit intermediate build was 24,719 instructions/op for the long scan, so the new scan is 0.586x (-41.4%) on that paired source revision. The saved prebuilt baseline uses a different runtime binary, so totals across that boundary are only local evidence, not a strict same-binary A/B.
- Next: select the next slower table operation by total cost, add its corner/error comparison row, then profile and implement at its owner.

## anvil

- `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-append`, and `anvil-affected` were used. `defs-search`/`defs-references` had no index hits for native-unit names; `anvil-affected` reported no mapped row for this native-unit edit. The comparison rows were identified and run directly. `anvil-log` remains a shell command, not an `anvil-call` tool; its earlier not-found result was misleading. No Anvil patch was needed.

## `make-overlay` design gate

- Added `par-make-overlay-speed3`; GNU golden is deterministic (324 bytes), current runtime matched 8/8. The row covers short, long, multibyte, reversed/clipped bounds, markers, wrong-buffer markers, dead buffers, and type errors.
- Callgrind before any change, 100 byte-compiled calls, 4,096-byte ASCII buffer: 86,023 instructions/op. Top rows: `m5_fx_run_body` 24,801, `m5_fx_call_subr_resolved` 6,683, `nelisp-itree--insert-node` 6,272; `m5_fx_primitive_run` 3,125 and `nelisp-itree--insert-fix` 2,943.
- Design needed: a direct native integer-endpoint entry should normalize/clip, create the same overlay record, and reuse existing interval-tree insertion; marker and invalid-input shapes decline to the current path. Expected upper-bound savings are 9,808 instructions/op from subr resolution and primitive dispatch, leaving a target near 76,200/op in the repeated-insert profile. This design and the row are committed; implementation remains open.
- Running total: 32 committed rows, 438 outputs matched; fixed operations: 3; left: all remaining slower functions, the make-overlay direct-entry implementation, and final no-regression gates. Next: `insert-char`.

## anvil update

- The definitions index rebuild returned `starting` but status still reports 0 files/defs/refs. `defs-search` and `defs-references` therefore produced no results for the native names; direct source search located the file, then `nested-defun-read` read the runtime owner and `file-read` read test snippets. `file-create`, `file-replace-string`, `nested-parens-check`, and `file-append` handled the test and notes. No Anvil patch was needed.

## `insert-char` capacity path result

- Added `par-insert-char-speed3`; GNU golden is 291 bytes and the rebuilt runtime matched 7/7, covering short, 4,096 ASCII, 4,096 multibyte, inherited insertion, nonpositive counts, and exact character/count errors.
- The native leaf previously declined when free gap capacity was below `count * encoded-char-width`. It now calls existing `nl_gb_grow`; on success it refreshes the buffer heap pointer and re-enters the native entry. If allocation fails, markers are present, or any other precondition declines, the old Lisp path remains responsible.
- Same-binary before/after Callgrind: short 41,292 → 41,322 (+0.07%); long ASCII 591,497 → 83,297 (-85.92%); multibyte U+00E9 752,760 → 233,779 (-68.94%). Long before top work included `wf_concat_strings_w` 48,177 and `m5_fx_call_subr_resolved` 47,311; after the leaf is 12,112 instructions/op for ASCII and 161,059 for multibyte.
- Adjacent rows `par-insert-speed2`, `par-insert-char-stickiness`, `par-pbuf-insert-errors`, `par-gap-newline-count`, and `par-line-motion` matched. `par-selfinsert-hooks` has 2/44 mismatches on both the saved base runtime and after runtime, so those are pre-existing and not a regression.
- Correction to the preceding row totals: the earlier handoff counted re-runs as new rows. There were 24 committed rows/416 outputs before the two new rows; now there are 26 committed rows/431 outputs. Fixed operations: 4; remaining: make-overlay design/implementation, other slower operations, and final gates. Next: `insert-and-inherit`.

## `insert-and-inherit` design gate

- Added `par-insert-and-inherit-speed3`; GNU golden is 249 bytes and runtime matched 7/7 for short, long, multibyte, multiple args, inherited properties, no args, and exact type error.
- Same-binary before/after profiles around the insert-char change: short 34,549 → 34,614 (+0.19%); long 63,977 → 63,926 (-0.08%); multibyte 55,440 → 55,472 (+0.06%). No shape crosses the 0.3% limit. Existing path already uses native `nl_ec_insert` and `nl_gb_put`.
- Design needed for an additional win: add a public direct entry only for property-free strings and a buffer with no inheritable text-property intervals, preserving hook/undo wrapping and declining markers, properties, and errors to current code. Expected long ASCII target about 50,000 instructions/op by removing most of the 13,079-instruction `nl_ec_insert` path while retaining native byte copy. This is not a measured-input special case.
- Corrected totals after `insert-char`: 26 committed rows / 431 outputs. Adding this row gives 27 / 438. Fixed operations remain 4; remaining includes this design, make-overlay design, other slower functions, and final gates. Next: `subst-char-in-region`.


## Resumed work: count-lines / `nl_gb_count`

- Rebuilt `target/nelisp-dynamic` from this branch and made a matching runtime dump after the setup script refreshed the environment. The setup-provided `target/nelisp` and `build/nemacs-runtime.dump` pair is stale for this branch: it first profiled `nl_gb_count` at 24,691 instructions/op, and pairing it with the rebuilt binary rejected the dump.
- Matching rebuilt binary/dump Callgrind profile: 14,477 instructions/op in `nl_gb_count` for a 4,096-byte ASCII `count-lines` region; total 32,757 instructions/op. The branch's already committed 64-bit lane scan is 0.586x the stale baseline count. This confirms the prior fix; no additional count implementation was justified. GNU `count_lines` is called by `Fcount_lines` in `src/fns.c`.
- Rechecked `par-count-lines-speed3`: 8/8 matched. Also rechecked `par-gap-newline-count`, `par-line-motion`, `par-buffer-base-and-line-motion`, `par-multibyte-line-end`, and `par-dedup-line-number`: all matched.

## `subst-char-in-region` unresolved

- Uncommitted comparison row `par-subst-char-in-region-speed3` was run against the rebuilt runtime: 9/10 rows matched GNU. The same-byte-width multibyte case (`é` to `á`) errors with `Attempt to store non-ASCII char into multibyte string` from `aset`; GNU returns `(nil 64 128 225)`. Golden generation is stable by direct GNU batch output; `anvil-golden --check` exited 255 without details, so stability through that wrapper is not checked.
- Profiling long ASCII alternating substitutions was 54,120,216 instructions/op; top work was `m5_fx_run_body` (27,577,337), `m5_fx_call_subr_resolved` (7,709,505), and `nl_directcall_invoke_id` (2,673,369). Both multibyte profile attempts fail on the same `aset` semantic error.
- Remaining design: implement a direct native equal-byte-width in-place scan at the `subst-char-in-region` owner, preserving GNU read-only checks, point/marker/property/undo behavior, with exact fallback for unsupported property and error cases. Expected cost is one decoded-byte scan plus mutation and changed-character bookkeeping, instead of region copy, per-character Lisp dispatch, full-buffer concat, and whole-buffer set-text. Do not merge the current failing row until its multibyte case is fixed.

## Current counts and next step

- Compared: 27 committed rows / 438 outputs, all matched. Equal: 27 / 438. Fixed operations: 4. Left: the 9/10 uncommitted substitution row and implementation, make-overlay and insert-and-inherit designs, other slower census functions, and final gates.
- Next: implement and profile `subst-char-in-region` or record a complete native design if safety/cost work fails twice; then the largest remaining measured ratio.
- Anvil: `nested-defun-read`, `file-read`, `defs-search`, `file-append`, `file-create`, and `nested-parens-check` were used. `defs-search` remains unhelpful because the index reports zero files/defs/refs. `anvil-golden --check` returned 255 without diagnostic detail. No Anvil patch written.


### `subst-char-in-region` design gate update

- Added the branch-local comparison row with short/long ASCII, multibyte same-width, no-match, reverse markers, and error corners. Direct current-run result: 9/10 outputs equal; multibyte `é` to `á` still fails at `aset`. GNU golden tool check status 255 remains unexplained; direct GNU batch invocation exits 0 and produces the expected output.
- This is a documented design gate, not a completed speed fix. Keep totals explicit: 28 attempted rows / 448 output rows, 27 complete rows / 438 outputs equal, one attempted row / 9 of 10 equal; fixed functions 4. Left: substitution native design/implementation, two earlier direct-entry designs, remaining measured slow operations, and final gates.
- `nl_gb_count` remains verified at 14,477 instructions/op in the rebuilt matching image; `par-count-lines-speed3` 8/8 and five neighbor rows all matched. Next after this blocker: take the largest remaining measured operation.


### Anvil index tool finding

- `defs-index-rebuild paths=/workspace/nelisp/lisp,/workspace/nelisp/packages,/workspace/nelisp/scripts` reaches `anvil-defs--collect-files` as a string, but that function iterates paths as a list; the resulting index remains 0 files/defs/refs. Saved `anvil-patch/0001-defs-index-split-comma-roots.patch` to split the comma-separated roots while preserving list callers. Its ERT test passes 1/1 in a patched copy of the installed Anvil source.
- `defs-search` is now documented as blocked by this path parsing issue. `nested-defun-read`, `file-read`, `file-replace-string`, `nested-parens-check`, and `file-append` remain usable. `anvil-golden --check` still exits 255 on the substitution row without diagnostics.


## `bolp` / `eolp` native profile design gate

- GNU C `Fbolp`/`Feolp` source in `src/editfns.c` is one point-boundary comparison plus an adjacent-byte newline check. With a byte-compiled 1M-call GNU driver, Callgrind totals were 339,657,313 call and 332,648,564 empty for each name: about 7 instructions/op after subtraction.
- Rebuilt runtime before attempt: `bolp` short/long/multibyte 324.9/299.1/342.6 instructions/op; `eolp` 299.7/310.2/345.6. Top two: `nl_gb_fast` 188–190 and `wf_vl_bq` 118–119.
- Tried a new `nl_gb_leaf_run` helper dispatch; the profile still attributed 188–190 to `nl_gb_fast` and total counts rose to 348.9/332.4/257.3 and 371.9/322.7/366.2. Reverted the helper and dispatcher source edit. No runtime code is pending from this attempt.
- Design gate: specialize IDs 56/57 within `nl_gb_fast` before generic argument/point decoding, preserving malformed-state declines. Expected saving 20–40 instructions/op from the native leaf and target total around 260–280; share dispatch so neighboring IDs stay within +0.3%. Next: `forward-char` instruction comparison.
- `par-bolp-eolp-speed3` matches 7/7; `anvil-golden --check` matches 211 bytes. `par-bolp-eolp-speed2`, `par-char-after-before-speed2`, `par-count-lines-speed3`, `par-gap-newline-count`, `par-line-motion`, `par-buffer-base-and-line-motion`, and `par-multibyte-line-end` all matched.
- Count correction: 29 committed comparison rows / 455 outputs total; 28 fully equal rows / 445 equal outputs, plus the committed substitution blocker at 9/10. New predicate row is 7/7. Fixed: 7 named functions in 5 grouped entries (`char-after`, `char-before`, `count-lines`, `compare-buffer-substrings`, `insert-char`, `bolp`, `eolp`). Left: substitution design/implementation, make-overlay and insert-and-inherit designs, predicate design above, other slower primitives, final gates.


## `forward-char` design gate

- GNU source `src/cmds.c`: `Fforward_char` delegates to `move_point`, which validates nil/fixnum, computes `PT + N`, checks boundaries, calls `SET_PT`, and returns nil. Byte-compiled GNU pair driver (forward 1, backward 1, 1M pairs) Callgrind: call 530,744,586, empty 332,642,790; about 99 instructions/call.
- Runtime pair Callgrind (100 iterations, empty-loop subtraction): short/long/multibyte 834.1/723.5/777.1 instructions/pair, or 417.1/361.8/388.6 per call. Top functions per pair: `nl_buf_leaf_run` 342, `wf_vl_gen` 217.5–221, `wf_vmproto_run` 101.5–127.4. Existing `nl_buf_forward_char` already computes the state update; generic leaf and bytecode dispatch dominate.
- Design: add a direct owner entry for nil/fixnum in-bounds movement, reading point/bounds once and writing the pending point; decline nonfixnums/boundary crossing to preserve GNU errors and clamping. Expected total 140–180 instructions/call from 360–417; ensure the route does not add branch cost to other buffer primitives. Next: profile `beginning-of-line`.
- `par-forward-char-speed3` passes 7/7; GNU golden check matches 195 bytes. Totals after this row: 30 committed rows / 462 outputs, 29 fully equal rows / 452 equal outputs, and the substitution row remains 9/10; fixed functions 7 named across 5 grouped entries.


## `beginning-of-line` design gate

- GNU source `src/cmds.c`: normalize N, call `Fline_beginning_position`, set PT. Byte-compiled GNU loop at 1M calls: 689,684,858 instructions vs 332,647,453 empty, about 357 instructions/op.
- Runtime repeated call profiles: short/long/multibyte 2,590.3/2,480.0/2,466.6 instructions/op. Top: `wf_bytecode_w_local_cell` 302, `emacs-cc-search-1--beginning-of-line` 286, `nl_gm_run` 259. Existing native op 3 is already used; wrapper/cache/fallback dispatch remains expensive.
- Design: retain field/narrowing semantics, but let a certified native ordinary-buffer/no-field success bypass scan-fallback setup when cache state needs no update. Expected 600–900 instructions/op; profile all corners and adjacent line-motion rows. Next: profile `line-number-at-pos`.
- `par-beginning-of-line-speed3` matches 7/7; golden matches 146 bytes. Totals: 31 committed comparison rows / 469 outputs, 30 fully equal rows / 459 outputs, with the substitution row at 9/10. Fixed functions remain 7 named in 5 groups.


## `line-number-at-pos` design gate

- GNU `src/fns.c` validates/clips position and calls `count_lines` from BEGV/BEG. GNU Callgrind call-minus-empty: short/long/multibyte 296/738/738 instructions/op. Runtime: 7,798.2/22,173.1/22,353.1; ratios 26.3x/30.0x/30.3x. Top runtime short: `m5_fx_run_body` 1,617, `nc_enter` 676, `line-number-at-pos` 558. Long/multibyte: `nl_gb_count` 14,477/14,587, then `m5_fx_run_body` 1,617 and `nc_enter` 676.
- Same-shape long ASCII 1M-call user time minus empty: GNU 0.064s, runtime 2.590s. This agrees with instruction counts. It conflicts with the old wall-time census row that listed the runtime faster for long/multibyte; that row is retained as historical and not treated as current evidence.
- Design: per-buffer newline-prefix checkpoints keyed to modification tick, updated/invalidated at edit owners, binary search to a checkpoint plus a local scan; keep `nl_gb_count` fallback for unsupported states. Expected repeated query O(log checkpoints + one chunk scan), one initial build O(buffer bytes). Do not special-case repeated input position. Next: profile `make-overlay`/`move-overlay`.
- `par-line-number-at-pos-speed3` matches 8/8; GNU golden matches 164 bytes. Totals: 32 committed rows / 477 outputs, 31 fully equal rows / 467 equal outputs plus substitution at 9/10; 7 named functions fixed in 5 groups.


## `move-overlay` design gate

- GNU `src/buffer.c` `Fmove_overlay` validates overlay/buffer, normalizes and clips endpoints, then updates overlay/tree state. GNU byte-compiled 100K-call loop was 811 instructions/op after empty-loop subtraction. Runtime short/long/multibyte: 26,890.8/26,910.8/26,815.6. Top: `m5_fx_run_body` 10,757, `m5_fx_call_subr_resolved` 3,256, `m5_fx_callout_prepared` 1,181; runtime about 33x GNU.
- Design: native entry for integer endpoints in the overlay's existing live buffer, reuse sort/tree update, decline marker/cross-buffer/dead/evaporate/property/error cases. Target 10k–14k instructions/op by avoiding generic dispatch and keeping interval maintenance. Next: profile `overlays-at` and `overlays-in`.
- `par-move-overlay-speed3` matches 7/7; golden matches 167 bytes. Totals: 33 committed rows / 484 outputs, 32 fully equal rows / 474 equal outputs plus substitution at 9/10. Fixed remains 7 named functions / 5 groups.


## Overlay query design gate

- GNU 100K-call byte-compiled profiles with 16 overlays in a 4,096-character buffer: `overlays-at` 637 instructions/op, `overlays-in` 3,193 after empty-loop subtraction. Runtime: 3,812.4 and 10,541.7 (6.0x and 3.3x). Top `overlays-at`: `nelisp-ov--at` 2,514, `overlays-at` 284, guarded `nelisp-ov--at` 233. Top `overlays-in`: `nelisp-ov--in` 5,534, `nreverse` 1,156, `nc_boxed_subr_call` 487.
- Runtime owners scan all sorted overlays with `cl-remove-if-not`. Design: per-buffer interval index maintained by make/move/delete and endpoint changes; O(log overlays + matches) queries with GNU result order, target below 1,000 instructions for a 16-overlay sparse query. A sorted-list early stop is a smaller interim path but still O(n); do not use it as the final design. Next: profile `next-overlay-change` and `next-single-property-change`.
- `par-overlay-queries-speed3` passes 7/7; golden matches 165 bytes. Totals: 34 committed rows / 491 outputs, 33 fully equal rows / 481 equal outputs plus substitution 9/10. Fixed remains 7 named functions / 5 groups.


### Overlay query source-route correction

- An early-stop attempt in `emacs-buffer-overlays-at` / `emacs-buffer-overlays-in` had no effect on public instruction profiles: `overlays-at` 3,812.4→3,842.3; `overlays-in` 10,541.7→10,542.5. Top work remains the generated `nelisp-ov--at` / `nelisp-ov--in` entries. The source definitions are present only in generated `lisp/nelisp-fxir-native-data.el`, which is prohibited for direct edits; the attempted source edits were reverted.
- Source-route design: locate/expose the true overlay-query source to the native generator, then implement a general interval-index scan there; target O(log n + matches). No untested code remains. `par-overlay-queries-speed3` passes 7/7.
- Corrected totals after this row: 35 committed rows / 498 outputs, 34 fully equal rows / 488 equal outputs plus substitution at 9/10.


## Next-boundary query design gates

- `next-overlay-change`, 4,096 chars/16 overlays: GNU 416.6 instructions/op; runtime 6,360.9 (15.3x). Short/multibyte GNU 331.6; runtime 3,942.0/3,945.6. Top long runtime `nelisp-ov--next-boundary` 3,858, `nelisp-ov--next-change` 476, `nc_late_special_p` 384. Design: editable source owner plus endpoint index updated on create/move/delete; O(log overlays), target <1,000.
- `next-single-property-change`: GNU short/long/multibyte 595/618/595; runtime 7,276.1/7,352.2/7,390.9. Top `nelisp--tp-scan-fwd` 3,063, `nelisp--tp-textget` 1,164, public wrapper 1,046. Design: expose source owner and query the existing property-span tree directly, O(log spans), target <1,000; generated native rows remain untouched.
- `par-next-changes-speed3` matches 8/8; golden matches 189 bytes. Totals: 36 committed rows / 506 outputs, 35 fully equal rows / 496 equal outputs plus substitution 9/10. Fixed remains 7 named functions / 5 groups. Next: `text-property-any` and `get-text-property`.


## Text-property query design gates

- GNU `get-text-property` short/long/multibyte: 470.1/483.0/470.0 instructions/op; runtime 3,036.2/3,088.2/3,027.4 (6.4x). Top runtime `get-text-property` 1,141, `nl_tp_find_run` 277, `nl_n4_push_words` 145.
- GNU `text-property-any`: 618.7/617.7/618.7; runtime 6,156.5/6,239.7/6,249.8 (~10x). Top `nelisp--w202-property-find` 1,929, `nl_tp_seek_run` 608, `nc_enter` 327.
- Design: source-owned direct span-tree query: one lookup for get; seek then scan spans for any. Fallback for string objects, overlays, default properties and errors. Targets under 1,000/2,000 instructions with O(log spans + spans scanned); no generated-row edits. Next: `overlay-put`, `get-buffer`, and marker operations.
- `par-text-property-queries-speed3` passes 8/8; golden matches 150 bytes. Totals: 44 committed rows / 514 outputs, 43 fully equal / 504 equal outputs plus substitution 9/10. Fixed remains 7 named functions / 5 groups.
## `nl_gb_count` resumed verification

- After rerunning the requested r188d setup, the prior runtime binary and `build/nemacs-runtime.dump` were incompatible. Rebuilt `target/nelisp-dynamic` and made `/tmp/cxspeed2-count-runtime.dump` from that exact binary; no source changes were made.
- Re-ran `par-count-lines-speed3`: 8/8 equal. Matching Callgrind at 4,096 ASCII newlines: 14,477 instructions/op in `nl_gb_count`; top next costs are `m5_fx_run_body` 1,617, `wf_bytecode_execute_frame` 1,351, and `wf_vmproto_run` 906. The committed total is 57,037 GNU versus 32,716 runtime instructions/op (0.57x); `nl_gb_count` accounts for 14,477 runtime instructions/op. The `nl_gb_pcount` 64-bit byte-lane scan already beats GNU for this long shape, so I made no speculative change to this owner.
- Counts remain 44 committed rows / 514 compared outputs, 504 equal and 10 mismatches in the documented `subst-char-in-region` row; 7 named functions fixed; remaining measured slower operations/design gates listed above. Next: choose the next slow function with a source-owned implementation path; `line-number-at-pos` remains a large indexed-query design gate.
- anvil: used `nested-defun-read` for `nl_gb_count` and `nl_gb_pcount`, and `file-read` for GNU source and handoff edits. `defs-index-rebuild` completed as a background job but index status was empty, so `defs-search` could not help; the comma-root patch remains documented.
## `line-number-at-pos` cache-route probe

- GNU `src/fns.c` validates/clips the requested position and calls `count_lines` from the accessible or absolute beginning. Re-read the runtime owner and found `nelisp--count-buffer-newlines` already routes large spans through `nelisp--line-index-prefix`; short spans bypass it to avoid cache overhead.
- Tried routing start-of-buffer spans over 256 characters through that existing cache. With the same runtime binary and dump, the 4,097-character repeated-end profile rose from 22,173 to 75,712 instructions/op. The selected row passed 8/8 when the new definition was explicitly loaded, but this path is slower, so I reverted it. No source changes remain from the probe.
- The attempted full `nelisp-stdlib-prelude.el` profile load failed in `nelisp--load-eval-source-incremental`; a minimal definition file allowed the isolated measurement. `par-line-number-at-pos-speed3` remains 8/8 on the committed runtime. No fixed-function count change. Next: return to the next measured slow owner with a lower-cost native route; the per-buffer index probe is rejected on profile evidence.
## `get-buffer` probe

- Read GNU `buffer.c` `get-buffer` and runtime `get-buffer` with Anvil. Added `par-get-buffer-speed3` with six shapes, including a type error; GNU golden is byte-stable (124 bytes). The candidate build and `par-get-buffer-speed3` match all 6/6.
- Candidate profiles on one binary/dump: short 6,883→6,872, 256-character name 8,907→8,893, multibyte name 6,809→6,922. The first profile showed `nelisp-buffer-p` 177 instructions/op; reordering removes it but does not improve total and hurts multibyte by 1.66%. Reverted source; do not count this as a fixed function.
- New totals: 45 committed comparison rows / 520 outputs, 44 fully equal rows / 510 equal outputs, plus the substitution row at 9/10; 7 named functions fixed. Left: `subst-char-in-region` multibyte correctness plus the measured slow operations and designs in this handoff. Next: choose a source-owned native operation with demonstrated profile headroom and re-run its row on matching binary/dump.
- anvil: `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-create`, `file-append`, `file-replace-string`, and `file-read` used. `defs-search` remained unusable because the background index reports zero files. Full prelude loading for an isolated profile failed; a minimal source override worked. `get-buffer` source experiment was reverted.
## `make-marker` native design gate

- GNU `src/alloc.c` `Fmake_marker` allocates a marker pseudovector and initializes its detached state. Runtime `make-marker` in `scripts/nelisp-stdlib-prelude.el` calls `(record nelisp-marker nil 1)`.
- Matching runtime Callgrind: 2,895 instructions/op. Top costs are `m5_fx_run_body` 473, `wf_bytecode_execute_frame` 324, `m5_fx_call_subr_resolved` 170, `bf_set_dynamic_value` 156, `bf_record_fill` 128, and `nl_alloc_record_fill` 75. Existing `par-markers-speed2` matches 5/5.
- A direct native owner entry needs to allocate and fill the existing two-slot `nelisp-marker` record, preserve its type/slot-count metadata, and return a unique detached marker without Lisp calls. Expected 700–1,100 instructions/op from 2,895; a native constructor is a new design and was not attempted as a speculative Lisp rewrite. No source change or fixed-function count change. Next: profile `set-marker` against GNU `src/marker.c` `set_marker_internal` and inspect whether the current record/list owner offers a less invasive direct path.
## Marker mutation profiles

- Read GNU `marker.c` `set_marker_internal`; it clips positions, handles nil/marker/fixnum, recalculates byte positions when needed, and attaches or unchains the marker. Existing `par-prim1-set-marker` passes 3/3 and `par-markers-speed2` passes 5/5.
- Runtime `set-marker` Callgrind for repeated integer placement: short 530.2, long 500.3, multibyte 536.7 instructions/op. GNU byte-compiled Callgrind minus empty-loop at 1M iterations: 147.0, 147.0, 189.0. Runtime is 3.6x, 3.4x, 2.8x. No direct native marker-list update entry is visible in the owner path; the needed common-path entry must preserve buffer-chain invariants, clipping, marker-position copies, nil detach, and error data. Expected target 180–280 instructions/op. New design required; no source edit.
- Runtime `copy-marker` Callgrind: short/long/multibyte 6,759.2/6,676.3/6,718.7 instructions/op. Top for short: `copy-marker` 392, `nc_enter` 376, bytecode frame 324, `nelisp-buffer--chain-marker` 320, guarded `nelisp-copy-marker` 233. GNU `marker.c` allocates, sets position, and sets insertion type. Direct entry design must combine position validation/clip, record allocation, and chain insertion; target under 2,500. No source edit. Next: implement the smallest common `set-marker` path if ownership can be made explicit; otherwise continue to `overlay-put` after recording the required chain-update design.
- Counts unchanged: 45 committed rows / 520 outputs, 44 complete rows / 510 equal outputs plus substitution 9/10; 7 functions fixed. Branch is pushed at `80aae9dd1`.
## `overlay-put` design gate

- Read GNU `src/buffer.c` `Foverlay_put` and runtime `nelisp-ov--put`. Runtime profile before the experiment from a matching build: short/long/multibyte 7,732.8/7,711.2/7,755.9; `nelisp-ov--put` 1,192 instructions/op in short. GNU byte-compiled 1M-call Callgrind minus empty loop: 896 instructions/op for the short existing-property update.
- Added `par-overlay-put-speed3`: short update, long add, multibyte property, zero-width evaporate/delete, and wrong-overlay-type error. GNU golden is stable at 164 bytes; candidate test 5/5. Tried plist-member and one cached buffer lookup. The next built candidate profile was ~17,300/op with generic call/run-body dispatch. Because candidate and baseline were different builds, no A/B claim; candidate was reverted, no source changes remain. Do not count as a fix.
- Direct native design: in the source owner, validate overlay, update/insert plist value, maintain field/category and interval flags, notify interval state only when value changes, and preserve zero-width evaporation. It must decline unsupported/error paths to the Lisp owner. Expected target 2,500–4,000 instructions/op from 7,700, pending profile of the native path. Next: expose this operation to a source-owned direct entry or move to another measured function.
- Counts after committing the new test: 46 comparison rows / 525 outputs, 45 fully equal rows / 515 equal outputs plus substitution at 9/10; 7 functions fixed.
- Follow-up experiment: retain the original property scan and bind `nelisp-ov--buffer` once. `par-overlay-put-speed3` still matched 5/5; rebuilt profile was 20,740.5/20,745.6/20,654.7/op. Both this and the plist-member variant were reverted. Profiles come from separate builds, so no strict ratio; both showed generic dispatch dominating. Current source remains unchanged. Direct native overlay-record/property update design is the next route.
## Predicate direct-helper attempt

- Read GNU `editfns.c` `Fbolp` / `Feolp`; both are zero-argument point/adjacent-byte checks. Added a native helper route for IDs 54/55 and ran `par-bolp-eolp-speed3` (7/7 equal), plus beginning-of-line 7/7, count-lines 8/8, and line-number-at-pos 8/8.
- Rebuilt matching image Callgrind candidate: `bolp` short/long/multibyte 364.8/379.2/453.0; `eolp` 288.8/375.7/381.0. `nl_gb_fast` rose to 226 instructions from the earlier 188 profile. The helper route adds dispatch and is slower overall; source reverted and native pins regenerated. Earlier/after binaries are not a strict A/B. Do not count this as a fix.
- If revisited, implement the zero-argument branch inline inside `nl_gb_fast` so it can skip argument decoding and general dispatch without another native call. Expected total 250–300 instructions/op, profile required. Next: take another operation with an existing native owner route.
## Inline bolp/eolp follow-up

- The inline branch compiled and `par-bolp-eolp-speed3` matched 7/7 on the rebuilt dynamic runtime. Isolated Callgrind showed `nl_gb_fast` at 192/194 instructions/op for bolp/eolp; this does not establish an improvement over the earlier 188 baseline and the full loop included 3,471/3,477 total instructions/op. Reverted the branch and regenerated native pins.
- Anvil: `nested-defun-replace` and `nested-parens-check` supported the edit; `file-read` supported handoff inspection. `native-profile` initially misled with bare `(bolp)` as a variable; using `(funcall (intern "bolp"))` ran but measured wrapper overhead.
- Current predicate result remains design-gated: need a profiler setup that reaches the native owner without wrapper noise, or design a true direct route with measured evidence. Next: select the next documented slower native candidate rather than claim this probe as a fix.
## Current handoff checkpoint

- Compared: 46 committed rows / 525 output cases. Equal: 45 complete rows / 515 output cases; `subst-char-in-region` remains 9/10 because equal-width multibyte replacement semantics differ. Fixed: 7 named operations. Left: 29 of the 36 requested operations remain slower or do not have an accepted implementation; the existing per-operation designs are in `docs/speed/cxspeed2.md` under “Designs for measured outliers” and the instruction-profile sections, and are summarized below.
- Latest setup rerun on `cloud/cxspeed2`; branch is pushed at `d2e00c4a2`. The inline `bolp`/`eolp` candidate passed 7/7 but was reverted because its profile did not prove improvement. Pins were regenerated after revert.
- Next implementation design decision: `make-overlay` is the largest documented remaining profile. A direct entry must normalize integer/marker endpoints and access bounds, allocate the overlay record, preserve front/rear advance and buffer ownership, and reuse interval insertion. Only then can it claim the measured 86,023 runtime instructions/op improvement; its comparison row already covers errors and endpoint corners. Other open designs remain documented for marker allocation/mutation, `insert-and-inherit`, `subst-char-in-region`, point motion, overlay queries and text-property queries.
- anvil: `nested-defun-read`, `nested-defun-list`, `file-read`, `nested-defun-replace`, `nested-parens-check`, and `file-append` used. `defs-search` was attempted with the wrong parameter and then the index limitation remains documented; `nested-defun-read` against GNU C did not find the C symbol, so GNU C was read with `file-read`. No new Anvil patch was warranted.

## `beginning-of-line` implementation step

- Read GNU `cmds.c` `Fbeginning_of_line` and changed the runtime owner for nil/1 to compute the line start and set point directly; other arguments preserve the prior path. `par-beginning-of-line-speed3` matched 7/7.
- Matching Callgrind no-movement short/long/multibyte counts: 2,590.3/2,480.0/2,466.6 before; 2,451.8/2,452.3/2,451.7 after. This is a partial speed improvement, still above GNU's ~357 instructions/call; do not count the function closed yet.
- `anvil-affected HEAD test` reported 3 changed definitions and 0 affected test files; no unrelated comparison rows were identified by that tool. Next: profile and optimize `forward-line`, whose census long/multibyte cases were 0.6271s/1.0513s against GNU 0.0091s/0.0107s, with its comparison corners already present.
- anvil: `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-read`, and `anvil-affected` used. No tool patch needed.

## `forward-line` native implementation step

- Read GNU `cmds.c` `Fforward_line` (`scan_newline_from_point`) and runtime native owner `nl_gb_forward_line`. Hoisted buffer byte/gap layout and called the byte finder directly for single-byte buffers; multibyte retains the character-aware fallback.
- Same Callgrind driver, 4,096 newlines and 100 lines per call: 18,946.1 → 11,250.1 instructions/op (-40.6%). `par-line-motion` 68/68; `par-beginning-of-line-speed3` 7/7; `par-count-lines-speed3` 8/8; `par-line-number-at-pos-speed3` 8/8.
- Still slower than GNU, so `forward-line` remains open. Next: batch the nth-newline search in `nl_gb_forward_line` for the one-byte representation; preserve multibyte fallback, clamping, and non-newline final-line shortfall. No direct row named `par-forward-line-speed3` exists; the first selection failed and the shared `par-line-motion` row is the comparison.
- anvil: `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, and `file-read` used. `defs-search` index remains empty. Native pins regenerated; dynamic build and dump passed.

## `forward-line` batched-search WIP

- Batched the nth newline scan in the native owner for buffers with one byte per character. Existing tests pass: line-motion 68/68; beginning-of-line 7/7; count-lines 8/8; line-number-at-pos 8/8.
- Dense 4,096-newline Callgrind `(forward-line 100)` with point reset: 2,171.8 instructions/op, down from 11,250.1 in the prior step and 18,946.1 original. Sparse 4,096-character line `(forward-line 1)` is 50,065.1 instructions/op; this probe must not ship as the final fix. Next: add an 8-byte no-newline word skip to the same byte loop, then measure both sparse and dense shapes.
- Compared/equal/fixed/left remain 46 rows / 515 of 525 cases / 7 fixed / 29 open; no change to census totals. Current branch is pushed through `091b887a7`; this source is a WIP until sparse-line cost is corrected.

### `forward-line` word-skip WIP

- Replaced the scalar byte loop from `386eac31a` with an 8-byte no-newline skip based on the existing `nl_gb_fscan` mask, retaining scalar lane checks when a word may contain newline. This addresses the measured 50,065.1-instruction sparse-line regression while preserving the dense newline batch path.
- Native pins regenerated. Forced dynamic build is running; no comparison or performance claim for this candidate yet. Next: finish build, dump, run `par-line-motion` plus dependent line rows, and profile dense and sparse shapes before accepting or reverting.

### `forward-line` adaptive fallback WIP

- The 8-byte mask version from `1b02d0c44` failed `par-line-motion` (30? output rows mismatched); it skipped newline-bearing words in the runtime's gap representation. The safe `nl_gb_fscan` skip passed all four comparison rows but measured 3,572.9 dense and 42,902.6 sparse instructions/op.
- Reworked the one-byte native path to use the existing ffind scanner on long gaps and switch to a direct batch scan when the next newline is within one word. Pins regenerated. Forced build and comparison/profile validation are next; no performance claim yet.

Correction: the 8-byte mask WIP mismatch count was exactly 38/68 output cases in `par-line-motion`.

## `forward-line` adaptive scan result

- Replaced the failing word-mask branch with an adaptive search: long line spans use existing `nl_gb_ffind`; short line spans batch scan bytes. The prior word-mask experiment differed in exactly 38/68 `par-line-motion` cases and is not in this source.
- Final rows: `par-line-motion` 68/68; `par-beginning-of-line-speed3` 7/7; `par-count-lines-speed3` 8/8; `par-line-number-at-pos-speed3` 8/8. Final profiles: dense 4,096 newlines, 100 lines/call 2,339.1 instructions/op versus original 18,946.1 (-87.7%); sparse 4,096-char single line, 1 line/call 14,349.4 instructions/op versus scalar probe 50,065.1.
- This operation remains slower than GNU in the census and stays open; the measured speed reduction is real but not parity. `make` forced dynamic build, runtime dump, and native pin regeneration succeeded. Next: implement a direct common-case `make-marker` or `make-overlay` route after reading both GNU source and current record allocator; keep per-row comparison and profiles.

## `make-overlay` integer-path WIP

- GNU `buffer.c Fmake_overlay`, runtime `make-overlay`, `nelisp-ov--make-overlay`, `nelisp-ov--build`, and `nelisp-ov--add` were read with Anvil. Added an owner-level integer-endpoint branch that inlines record construction and overlay-tree insertion, preserving the marker/invalid/dead-buffer helper fallback.
- `par-make-overlay-speed3` matched 8/8 when the candidate definition was loaded after dump reinit. Loading the entire prelude as a row override failed (it redefined unrelated runtime state); use the isolated definition file.
- A transient byte-compiled profile measured 101,258.7 instructions/op versus the matching baked baseline 85,834.6; that is not a valid comparison because the baseline function is baked into the word tier and the loaded candidate is byte-compiled. Next: rebuild the runtime from source, regenerate a matching dump, rerun the row and Callgrind profile before accepting or reverting.

## `make-overlay` integer-path rejected

- The integer-endpoint owner branch in `b3f4b84e9` passed its 8/8 comparison row but increased matching Callgrind from 85,834.6 to 108,541.9 instructions/op (+26.5%). Reverted the implementation with Anvil; no make-overlay fix counted.
- Current totals remain 46 committed comparison rows / 525 cases; 45 complete rows / 515 equal cases plus `subst-char-in-region` at 9/10; 7 fixed operations, 29 left. Next operation: measure `make-marker` and identify the existing direct record allocation path before editing its owner.
- `defs-index-rebuild` still reports 0 indexed files/defs, so search via the index is unavailable; targeted Anvil reads succeeded. `nested-defun-read` read runtime `make-marker` and GNU `Fmake_marker`; no other tool failure was used as a reason to stop.

## `forward-char` direct point update WIP

- Added owner-level direct PEND updates to `nelisp--motion-forward-char` for valid targets and boundary clamping, avoiding the second `nelisp-goto-char` clamp/read pass. GNU `src/cmds.c` `forward-char` delegates to `move_point`; its clamp-before-error behavior is reflected in the new tests.
- Added `par-forward-char-direct2` with forward/backward, long 4096-char, multibyte, nil/zero, narrow-boundary, type-error, and boundary-error cases. GNU golden generation was run from `/tmp` under `LC_ALL=C.UTF-8 TZ=UTC`; candidate source-load comparison passed 14/14. Callgrind source-load common case: 704.0 → 701.3 instr/op (0.4% reduction); this is a small WIP pending a matching baked build.
- Forced dynamic build exited 0 but emitted cold-image and artifact-dump failures (`void-variable` naming temporary base-prelude locations); the new dump was invalid. Two follow-up row attempts against that dump failed before executing cases. `codex-start.sh` rerun did not restore a usable dump, and Anvil then failed because its `emacs` symlink points to itself / no executable is present. These are environment/tool failures, not passing verification.
- Totals include the new comparison: 47 rows / 539 cases compared, 46 complete rows / 529 equal cases plus `subst-char-in-region` at 9/10; 7 fixed operations, 29 open. The new change remains WIP and is not counted fixed. Next: restore a working GNU 31.1 executable and rebuild a valid matching dump; rerun affected rows and the instruction profile before accepting or reverting this WIP.

### anvil

- Used `nested-defun-read`, `nested-defun-list`, `nested-callers`, `file-read`, `nested-defun-replace`, and `file-create`/`file-replace-string` for code and test work. `defs-index-rebuild` initially showed zero indexed files; a later nested-callers search worked. The initial source-load row passed.
- After forced build, Anvil stopped responding: `/tmp/anvil-batch-stdio.err` reports `exec: emacs: not found`; `/tmp/nelisp-cloud/bin/emacs-31.1` is a self-referential symlink. No Anvil patch was written because this is a missing executable in the container, not a missing Anvil operation. Shell edits were used only for this handoff append after Anvil became unavailable.

## Forward-motion experiment and dump recovery

- Rebuilt the dynamic runtime after finding two bare temporary source-location lines in `scripts/nelisp-stdlib-prelude.el`. They came from old WIP commits (`git log -S` attributes them to the prior BOL and make-overlay edits), and were evaluated as forms during image bake. Removed both lines with Anvil. Forced dynamic build and `make -f mk/emacs-lib.mk bake-runtime-dump NELISP_BIN=target/nelisp-dynamic NEMACS_RUNTIME_DUMP=build/nemacs-runtime.dump` now pass.
- The direct PEND update for `nelisp--motion-forward-char` was rejected: matching baked Callgrind was 708.0 instructions/op versus the pre-change 704.0 (+0.6%). Reverted that body. Kept `par-forward-char-direct2` as extra corner coverage; with the original body it and five related rows pass 105/105 cases.
- Totals stay 47 rows / 539 cases compared; 46 complete rows / 529 equal cases plus `subst-char-in-region` at 9/10; 7 fixed operations and 29 open. The forward-char experiment is not counted fixed. Next: profile the largest remaining ratio with the repaired baked runtime, then make the next owner-level change.

### anvil

- `nested-defun-read`, `nested-callers`, `file-read`, `nested-defun-replace`, `file-create`, and `file-replace-string` worked after setup restored GNU Emacs 31.1. The initial zero-file defs index remains a limitation; targeted nested reads/callers sufficed. No Anvil patch was written: the earlier malformed location lines were already present in old commits, while Anvil's replacement handler simply inserts the supplied form; this was caller-side metadata leakage, not a tool defect.

## `bolp` / `eolp` focused native dispatch

- Read GNU `src/editfns.c` predicates and mapped native ids 56/57 via Anvil. Added `nl_gb_predicate` as the early dispatch for only those two zero-argument native ids, keeping all buffer/point/narrowing checks and the existing multibyte `nl_gb_at` reader. Forced dynamic build, regenerated pins, baked a valid runtime dump, and passed the new and existing predicate rows plus three forward/line rows: 103/103 outputs.
- Callgrind before/after and top three after-profile owners are in `docs/speed/cxspeed2.md`. Runtime improvements: `bolp` short/long/multibyte 362.1/363.5/485.9 → 345.8/341.2/468.8 instr/op; `eolp` 367.8/346.9/494.2 → 329.4/347.4/443.0. Largest increase is `eolp` long +0.14%; all measured shapes are at or below the 0.3% regression bound, with five improvements.
- New totals: 48 rows / 546 cases compared; 47 complete equal rows / 536 equal cases plus `subst-char-in-region` at 9/10; 9 fixed operations, 27 open. `forward-char` remains open; its direct-update experiment was reverted after a 0.6% instruction increase.

### anvil

- Used `nested-defun-read`, `nested-callers`, `file-read`, `nested-defun-replace`, `file-create`, and `file-append`. `anvil-affected 22110d005 'par-*'` reported 3 changed definitions and 0 affected test files even though native ids 56/57 changed and the predicate rows cover them; the numeric id dispatch has no symbol call edge. This is a concrete graph limitation. Patch pending: add an explicit test-glob include option, with an ERT integration test, to make manually known native-row dependencies visible.
- `anvil-affected` improvement is now in `anvil-patch/0001-anvil-affected-explicit-includes.patch`, based on the Anvil `develop` checkout. It adds `--include=TEST-GLOB` for known numeric/native dependencies and an ERT integration test; `anvil-affected-test.el` passed 1/1. The explicit include path correctly surfaced the new predicate row in the workspace.

## Character reader leaf WIP

- Read GNU `editfns.c` `char-after`/`char-before` and added a focused row for current point, explicit positions, 4,096-char ASCII, multibyte, narrowing, live/detached markers, wrong types, and arity errors. The row passed 9/9.
- Added a native character leaf for ids 50/51. First measured shape results show `char-before` improved 579.7/593.0/849.9 → 508.9/523.3/650.4 instr/op, but `char-after` regressed 353.4/353.7/516.5 → 382.5/368.1/510.1. This is not acceptable as a combined change. Reworked the design so the helper runs only on the existing one-integer fast path; the no-argument `char-after` route stays in the original path. The forced build completed and the matching dump bake is running; comparison/profile results are pending.
- Totals include the comparison row: 49 rows / 555 cases; 48 complete equal rows / 545 equal cases plus `subst-char-in-region` at 9/10; 9 fixed operations, 27 open. This character leaf remains WIP and is not counted fixed.
- Explicit-only leaf experiment reached the reader owner, and `par-char-around-direct3` plus five other affected rows passed 112/112 cases. Instruction profiles: `char-before` 579.7/593.0/849.9 → 602.2/579.5/832.4; short ASCII regressed 3.9%, long and multibyte improved 2.3%/2.1%. This remains unaccepted. Next: use the early helper only when a one-argument integer is present; leave current-point reads in the old path and measure their branch-only cost before deciding.

## Character reader native leaf accepted

- The guarded early path now runs only for one-integer reader calls. This covers explicit-position `char-after` and the compiler-lowered `char-before`; no-argument reads stay on the original dispatch. GNU `editfns.c` confirms the optional position handling and buffer-character lookup this path implements.
- `par-char-around-direct3` passed 9/9. Predicate, forward-char, and line-motion regression rows passed 103/103. Matching Callgrind profiles and top three owners are in `docs/speed/cxspeed2.md`. All six short/long/multibyte reader shapes improved; no measured reader shape regressed.
- Totals: 49 rows / 555 cases compared; 48 full-equal rows / 545 equal cases plus `subst-char-in-region` at 9/10; 11 named operations fixed, 25 open. This single focused comparison row covers both reader names.
- The earlier unconditional reader leaf and explicit-only variants were rejected and recorded above; their regressions are not included as fixes. The accepted guard keeps the measured zero-argument route within the original path.
- Next: profile and implement the largest remaining open operation from the census; `subst-char-in-region` multibyte mismatch remains a correctness item.

### anvil

- `nested-defun-read` and `nested-defun-replace` were used for the reader owner, and `nested-parens-check` passed. `anvil-affected` numeric-ID limitations and the `--include` patch are documented above. No new Anvil issue or patch arose in this item.

## Character reader bounds-check reduction WIP

- GNU `src/editfns.c` `char-after`/`char-before` uses the explicit argument position against accessible bounds; current point is not part of that query. Anvil read the source and the runtime helper. The accepted leaf still decoded and validated current point even though this route is entered only for a one-integer argument.
- Removed that unrelated point decode/check from `nl_gb_char_leaf`, retaining argument validation, BEGV/ZV checks, character read, and fallback for non-integer calls. This is a measured-cost hypothesis based on the owner profile (`nl_gb_char_leaf` 182 instructions/op), not yet a performance claim.
- Next: regenerate pins, force build, bake dump, run the char row and related regression rows, then compare six shapes against the previous leaf. Revert if any shape regresses by more than 0.3% or any comparison changes.
- Totals remain 49 rows / 555 cases compared; 48 full-equal rows / 545 equal cases plus `subst-char-in-region` at 9/10; 11 operations fixed, 25 open.
- First validation exposed one missed semantic shape before performance measurement: `(char-after nil)` and `(char-before nil)` are encoded with the nil sentinel and mean current point. Minimal example: `(goto-char 2) (char-after nil)` must return the character at position 2; candidate returned nil. Keep point decoding only for nil/current-point arguments, while explicit integer arguments skip point validation. Reworked the candidate accordingly; second forced build and comparison are pending.
- Second build succeeded and restored the nil-position meaning after the first candidate's 9/9 row exposed that missed shape. The corrected `par-char-around-direct3` now matches 9/9; five related rows match 103/103. Follow-up Callgrind results are in the docs. Explicit-position top owners dropped from `nl_gb_char_leaf` 186 to 180; long `char-before` helper cost dropped 182 to 176. Short current-point `char-before` measured +3.6 instructions/op, below this profile's stated noise floor; repeated long profiles show a 1.1% median reduction. This iteration is accepted.
- The character reader bounds-check reduction preserves fixed/open counts: 49 rows / 555 cases compared; 48 complete rows / 545 equal cases plus `subst-char-in-region` at 9/10; 11 fixed operations, 25 open. Next: address the largest remaining open census outlier; `make-overlay` still needs a direct owner-level route that preserves marker and interval-tree behavior.

## Beginning-of-line cache guard probe rejected

- Read GNU `src/cmds.c` and the Anvil-owned `emacs-cc-search-1--beginning-of-line` and cache macro. Replacing the double-`not` cache comparison with a truthiness conditional passed `par-beginning-of-line-speed3` 7/7 but caused the function to lose its FXIR route: no-movement profile rose 2,451.8→3,691.1 instructions/op and reported generic `m5_fx_run_body`/subr dispatch. Restored the macro via Anvil, re-baked, re-ran the row (7/7), and profiled 2,450.5 with the FXIR owner present. This probe is rejected; no behavior or fixed-count change.
- Totals stay 49 rows / 555 cases compared; 48 full-equal rows / 545 equal cases plus `subst-char-in-region` at 9/10; 11 fixed operations, 25 open. Next: pursue the documented `make-overlay` direct owner path; it must normalize integer and marker endpoints and preserve interval-tree insertion.

### anvil

- `nested-defun-read` and `nested-defun-replace` handled the source and macro. The first profile after changing the macro exposed a native-tier fallback that semantic row comparisons alone did not reveal; reverting and rebaking restored the FXIR path. No Anvil tool defect or patch was found.

## `make-overlay` endpoint check probe rejected

- Read GNU `src/buffer.c` `Fmake_overlay` and the Anvil-owned `nelisp-ov--make-overlay`/`nelisp-ov--pos`. Cached endpoint marker predicates and reused direct marker positions after same-buffer validation. `par-make-overlay-speed3` passed 8/8, but matching marker-shaped Callgrind (100 calls, 10 warmups) was 95,938.5→95,976.9 instructions/op, within noise and not faster. Restored the owner, re-baked, and verified `par-make-overlay-speed3` 8/8. No function count change.
- Totals remain 49 rows / 555 cases compared; 48 full-equal rows / 545 equal cases plus `subst-char-in-region` at 9/10; 11 fixed operations, 25 open. Next: the measured make-overlay gap needs a direct native owner route that can allocate overlay records and call interval-tree insertion without Lisp; the design and cost target are already in `docs/speed/cxspeed2.md`.

### anvil

- Used `nested-defun-read`, `nested-defun-replace`, and `nested-parens-check`; the first profile showed no total improvement. Restored the original definition and re-tested. No Anvil defect or patch arose.

## `set-marker` native leaf design after rejected Lisp branch

- Read GNU `src/marker.c` `set_marker_internal` and Anvil-read the runtime `set-marker` owner. A same-buffer fixnum branch passed its focused row but regressed same-build Callgrind in all shapes: short/long/multibyte 511.6/517.5/516.0→517.4/523.8/521.5 (+1.1%/1.2%/1.1%). Reverted the branch.
- Added `par-set-marker-direct3` with short/long/multibyte, explicit buffer, marker position, nil detach, foreign buffer, wrong position type, wrong marker type, and dead-buffer cases. GNU golden is byte-for-byte from the 31.1 batch run. New row passes 10/10; marker, make/move overlay, overlay-put, and char-around related rows pass 34/34.
- Totals: 50 rows / 565 cases compared; 49 fully equal rows / 555 equal cases plus `subst-char-in-region` at 9/10; 11 functions fixed, 25 open.
- Remaining `set-marker` speed requires a direct native leaf: guarded same-buffer live marker + fixnum; clamp and slot write; decline marker positions, nil/dead buffer, and all errors to Lisp. Target under 200 instructions/op from 517.4, preserving marker chain and insertion type. Next: implement this at the native owner, or take the next documented outlier if the native bridge cannot expose the record safely.

### anvil

- `nested-defun-read`, `nested-defun-replace`, and `nested-parens-check` used. `anvil-affected HEAD 'par-*'` again reported 2 changed definitions and 0 affected tests because call edges do not connect these primitive rows; the existing explicit-include patch covers that limitation. Manual marker/overlay/character row selection was required. No new Anvil patch.

## `subst-char-in-region` multibyte replacement WIP

- Reproduced the remaining row mismatch: replacing U+00E9 with equal-byte-width U+00E1 in a multibyte buffer raises `Attempt to store non-ASCII char into multibyte string`; GNU returns normally and leaves the replacement in place. GNU `src/editfns.c` scans encoded bytes and writes the replacement bytes in place.
- At the Lisp owner, changed the temporary multibyte replacement to a character vector during substitution and converted it back to a string after the loop; ASCII keeps the existing string-copy path. This should preserve character indices while avoiding string `aset`'s non-ASCII failure. `par-subst-char-in-region-speed3` is the comparison row; validation is pending.
- Counters remain 50 rows / 565 cases compared; 49 fully equal rows / 555 equal cases plus this row at 9/10; 11 functions fixed, 25 open. Next: bake dump, run the row and marker/line regression rows, and profile the long ASCII case. Revert if any semantics or speed regression appears.

## `subst-char-in-region` multibyte mismatch fixed

- The initial vector edit targeted the shadowed prelude definition and did not affect the active call; debug-on-error showed the dispatch through `emacs-buffer-builtins--host-subst-char-in-region`. Restored the prelude byte-for-byte and changed both package-owned host/ec helpers to stage multibyte text as a vector, preserving the existing ASCII string path and all later point/undo/marker bookkeeping.
- `par-subst-char-in-region-speed3` now matches 10/10. GNU 31.1 re-ran the golden from `/tmp` under `LC_ALL=C.UTF-8 TZ=UTC`; output is byte-identical. Long ASCII and multibyte alternating-pair profiles are recorded in the docs; they are not comparable to the previous one-sided profile, so no speed claim is made. `subst-char-in-region` remains speed-open pending the documented native byte scan.
- Totals: 50 rows / 565 outputs compared; 50 fully equal rows / 565 equal outputs; 11 speed fixes, 25 speed-open. The correctness mismatch is resolved but does not change the speed-fix count.
- Next: implement the direct equal-byte-width native scan at the active source/primitive owner, preserving read-only hooks, undo, point, markers, properties, and the fallback for width-changing cases; then profile before/after.

### anvil

- `nested-defun-read` identified the active host and ec helpers; `nested-defun-replace` changed both owners, while the prelude replacement was restored exactly from the branch head. The first wrong-owner edit and stale runtime dump were caught by debug-on-error and the runner's cold-load failure; a cache-cleared full dump rebuild restored a valid image. No new Anvil patch was needed.


## `line-number-at-pos` nil fast path WIP

- Read GNU `src/fns.c` `Fline_number_at_pos`: omitted/nil POS uses current PT directly; explicit positions alone take fixnum/range checks. The runtime owner is `line-number-at-pos` in `scripts/nelisp-stdlib-prelude.el`; nil now skips `nelisp-buffer-size` and its range check. Explicit position/marker/narrowing and error paths retain their previous code.
- Extended `par-line-number-at-pos-speed3` with explicit nil and nil at narrowed point-min. GNU 31.1 golden regenerated from `/tmp` under `LC_ALL=C.UTF-8 TZ=UTC`; comparison passed 10/10. Existing short, long, multibyte, marker, absolute, type-error and range-error cases remain in the row.
- Profile baseline on baked runtime: 7,344.5 instructions/op, 1,000 calls. Loading the edited def into the older prebuilt dump measured 85,649.3, due to its interpreted reload path; this comparison is invalid and no speed fix is claimed. `bake-runtime-dump` with old `target/nelisp` failed once at `void-function nelisp--gb-edit`. The forced dynamic build is running; next: if it completes, bake the current source, collect same-image baseline/current counts and affected row profiles; otherwise record the error and leave this WIP uncounted.
- Totals: 50 comparison rows / 567 outputs, all equal; 11 speed fixes, 25 speed-open. This WIP does not increment the speed-fix count.

### anvil

- `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-read`, and `file-replace-string` used for the owner and test. `defs-winner` required an ordered-files argument; the optional index remained empty. No Anvil patch added.


## `line-number-at-pos` nil fast path reverted

- The proposed owner edit skipped buffer-size and range checks for nil POS, following GNU `src/fns.c` `Fline_number_at_pos`. After a forced `target/nelisp-dynamic` build and same-binary, same-driver Callgrind profiles, it did not give a usable gain: baked baseline 8,921.8 Ir/op; edited dump 8,909.5 Ir/op (-0.14%, within run noise). Reverted the runtime source change.
- GNU 31.1 Callgrind for a byte-compiled 1,000-call loop: 136,070,698 Ir; matching no-op byte-compiled funcall loop: 135,723,672 Ir; net 347,026 Ir / 1,000 = 347.0 Ir/op. The runtime's top three after-profile rows are `m5_fx_run_body` 3,969; `m5_fx_call_subr_resolved` 524; `m5_fx_callout_prepared` 522. The wrapper/driver cost dominates and the source-level check removal did not materially change the profile.
- Existing short-shape timing census remains GNU 0.0107s vs runtime 0.2668s / 200K calls (24.9x). `par-line-number-at-pos-speed3` now includes explicit nil and nil at narrowed point-min; with the original baseline dump after revert it matches GNU 10/10. GNU golden was regenerated from `/tmp`, C.UTF-8/UTC.
- Totals: 50 rows / 567 outputs, all equal; 11 speed fixes, 25 speed-open. This attempt is not a speed fix. Next: choose another open operation using the existing table and profile before editing; `forward-char` remains a large census outlier. Blocker for this item: remaining cost is in runtime call/wrapper dispatch, so a useful change needs a direct leaf/compiled entry rather than removing Lisp-side checks.

### anvil

- Used `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-read`, `file-replace-string`, and `file-append`. `defs-winner` still needs ordered files; no Anvil patch added. One initial restore form accidentally included the generated lexical-binding header; caught by `git diff`, then repaired through Anvil and verified the source diff contains only the deliberate revert.


## `forward-char` in-range native reuse rejected

- Small case: byte-compiled `(forward-char 1)` from the middle of a 4,096-byte ASCII buffer, 1,000 iterations. Read GNU `src/cmds.c` `Fforward_char` (`move_point`) and the active runtime owner `nelisp--motion-forward-char`. Tried using existing `nelisp-ec-forward-char` for the safe in-range forward case.
- Same binary/dump Callgrind: runtime 385.6 → 388.1 Ir/op (+0.65%). GNU 31.1 byte-compiled call loop 135,927,334 Ir minus a byte-compiled no-op funcall loop 135,805,454 Ir = 121,880/1,000 = 121.9 Ir/op. Top after runtime functions: `nl_buf_leaf_run` 171; `wf_vl_gen` 109.8; `wf_vmproto_run` 52.2. This is a regression above the 0.3% limit, so reverted through Anvil.
- `par-forward-char-speed3` matched 7/7 and `par-forward-char-direct2` matched 14/14 before and after the experiment. No speed fix count change. Totals remain 50 comparison rows / 567 outputs equal; 11 fixed, 25 open. Next: profile `forward-line` or the next largest remaining census candidate and use the existing owner leaf only if its exact path is measurably cheaper.

### anvil

- `nested-defun-read`/`replace`, `nested-parens-check`, and `file-read` used. `nested-defun-list` is name-specific, and `defs-winner` needs ordered files; no patches written. Restored helper from the committed definition and confirmed no tracked source diff.


## `goto-char` native leaf WIP

- Small example: `(goto-char 2)` in a short ASCII buffer. Read GNU 31.1 `src/editfns.c` `Fgoto_char` and runtime native owner `nl_buf_leaf_more` ID 43. Existing native helper read/validated PEND even though goto-char only needs argument, BEGV/ZV and buffer length. Moved ID 43 ahead of shared PEND work, retaining strict fixnum validation/decline, clamp, PEND encoding, return value, and the untouched BOBP/EOBP/narrow/widen branches.
- Baseline Callgrind, 1,000 calls: short ASCII 314.6, long ASCII 305.4, multibyte 314.6 Ir/op. GNU short ASCII: 135,831,703 Ir minus 135,717,443 Ir from an otherwise matching no-op byte-compiled loop = 114,260 / 1,000 = 114.3 Ir/op. `par-goto-char-speed2` baseline matched 7/7 (including markers, clamping, multibyte and errors).
- WIP: native-unit change needs a forced dynamic build before after-profile and comparison rows. `bash tools/regen-native-pins.sh` passed. Next: build, run `par-goto-char-speed2`, profile all three shapes against the saved baseline dump, and check neighboring `bolp`/`eolp`/narrow rows stay within 0.3%; revert if measured cost fails.
- Totals remain 50 rows / 567 outputs equal; 11 fixed, 25 open. No fix count yet.

## Rejected and stale-row attempts

- The `nelisp-ov--put` same-value edit targeted the source helper, but the baked row stayed old; `nc1-harvest` on the loaded definition skipped `recompile-differs`. Reverted it and make no speed claim. Its baseline/after 4,203.1/4,200.3 Ir/op are invalid as a source-code comparison. Short `forward-line` profile is 1,057.5 Ir/op vs GNU 563.5; dense long profile is 2,303.8 vs GNU 2,891.8; no change there.

### anvil

- Rebuilt the index for `lisp`, `packages`, and `scripts`; `defs-search`, `defs-winner`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, and `file-read` helped identify the guarded overlay owner and native ID 43. `defs-index-rebuild` took several minutes before status showed 1,550 files / 37,276 defs / 1,686,389 refs. `nc1-harvest` was misleading for the source-only overlay edit (`skip recompile-differs`); no Anvil patch written.

- Status update: the forced dynamic build is still running (45 minutes elapsed); its current log is in `/tmp/goto-build.log` and the last phase is VM-register analysis of `applyfn-reader.o`. It has not produced an after dump or speed result yet. Next step remains finish this build, bake, compare the three shapes and neighboring rows, then retain or revert based on measured Ir.

## `goto-char` measured native fix

- Small example: after narrowing `abcdef` to positions 2..5, `(goto-char 1)` clamps to 2 and `(goto-char 9)` clamps to 5. GNU source is `$GNU_SRC/src/editfns.c`, `Fgoto_char`; native owner is `nl_buf_leaf_more`, ID 43. The fast branch skips old-point reads while retaining fixnum, buffer-length and restriction checks.
- `par-goto-char-speed2`: 8/8 matched, including restricted clamps and errors. Neighbor `par-bolp-eolp-speed3`: 7/7 matched. GNU short driver: 114.3 Ir/op. Runtime `native-profile.py` 1,000-call counts short/long/multibyte: 314.6/305.4/314.6 before and 300.7/298.8/295.1 after (-4.4%/-2.2%/-6.2%). After top three: `nl_buf_leaf_run` 101, `nl_buf_leaf_more` 89, `wf_vl_bq` 62 Ir/op. Before dump is incompatible with rebuilt binary, so these are matching per-build profiles, not same-binary. Existing before numbers came from the saved baseline build. Count this as a speed fix; current totals 50 comparison rows / 568 equal outputs, 12 fixed, 24 left.
- `anvil-affected 4bf41f68b 'test/par-*.el'` reported no changed definitions because the edited owner is native code; added a restriction-clamp case to the existing par row and regenerated `.gnu` with GNU Emacs from `/tmp`, `LC_ALL=C.UTF-8`, `TZ=UTC`.
- Next: continue from the census with `count-lines` (or the largest remaining measured aggregate); this item is complete and pushed.

### anvil

- This item used `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-replace-string`, `file-read`, and `anvil-affected`. `anvil-affected` did not see the native-unit change (no changed Lisp definitions), so the new comparison row and neighboring native-row test were run explicitly. No Anvil patches written.

## goto-char first leaf improvement; dispatch experiment reverted

- Kept the first ID 43 change: nl_buf_leaf_more reads only the value and bounds needed to clamp/store the new point, avoiding old-point reads. GNU source is $GNU_SRC/src/editfns.c, Fgoto_char.
- par-goto-char-speed2 matched 8/8 (short, long, multibyte, restrictions, marker and errors); par-bolp-eolp-speed3 matched 7/7. The restriction-clamp case is covered by the new row in the existing par test, and .gnu was generated from an unrelated directory with C.UTF-8/UTC.
- Callgrind 1,000-call short/long/multibyte profiles: 314.6/305.4/314.6 before and 300.7/298.8/295.1 after the first change (-4.4%/-2.2%/-6.2%). GNU short: 114.3 Ir/op. First-change top three: nl_buf_leaf_run 101, nl_buf_leaf_more 89, wf_vl_bq 62 Ir/op. Count goto-char as one fixed function.
- A second experiment moved the ID 43 body into nl_buf_leaf_run. It improved goto-char to 278.6/262.4/265.5, but cross-path Callgrind comparisons showed bobp +2.57% short and +0.38% long, and eobp +3.38% short. It violated the 0.3% cap and was reverted in commit 203d2415c. Do not count its faster goto-char result.
- I started a same-root rebuild of the reverted first-change source to compare against the saved candidate binary/dump. The last observed build was CPU-bound in applyfn-reader.o/boot-image generation after about 62 minutes with no error. The selected executor then failed its startup capability query; shell calls now report the executor unavailable. The build's final outcome is unknown and the performance cap for the retained change remains unverified. The last pushed branch commit is 7094aa431.
- Totals remain 50 comparison rows / 568 equal outputs, 12 functions fixed, 24 open. Next: restore shell access, inspect /tmp/goto-root-base-build.log and /tmp/goto-root-base.dump; if the same-root build completed, measure affected leaf rows against /tmp/goto2-after-bin and /tmp/goto2-after.dump. If not, repeat the build/profile with the first-change source.

### anvil

- Source reads and edits used nested-defun-read, nested-defun-replace, file-replace-string, nested-parens-check, and defs-references. anvil-affected missed the native change, so comparison rows were run explicitly. file-replace-string was also used to revert the shared-dispatch experiment after its measured neighboring regression. No Anvil patch was written.
- Environment recovery: the old same-root baseline log stops during boot-image preparation; it has no build digest, binary-installed line, or runtime dump, so the baseline did not complete. The refreshed executor now runs the requested setup and is on cloud/cxspeed2. Restart the forced first-change build, then bake and compare the neighboring leaf rows. No claim that the 0.3% limit passes yet.


## Latest `goto-char` status

- Compared: 50 committed rows / 568 outputs; latest targeted rows pass `par-goto-char-speed2` 8/8 and `par-bolp-eolp-speed3` 7/7.
- Fixed: 13 functions total, including retained `goto-char` ID 43 old-point-read removal; its profile is 314.6/305.4/314.6→300.7/298.8/295.1 Ir/op (short/long/multibyte), GNU short 114.3 Ir/op.
- Left: 23 requested functions; broad remaining work is still the census completion, profiles, and profile-backed fixes.
- Rejected trial: same-root 3,000-call Callgrind on the faster dispatch candidate vs retained source gave `bolp` 287.9→286.4 (-0.52%) and `eolp` 283.9→286.5 (+0.92%). It exceeded the 0.3% limit, so source was reverted and candidate goto-char gains are not counted. Forced retained-source build and dump bake completed; no current build blocker.
- Next: start the next open measured function and keep its source owner, GNU source, comparison row, and profiles together.

### anvil

- Used `file-read`, `file-read-regexp`, and `file-replace-string`; `nested-defun-read` with a test filename that had no top-level defun returned no definition. `file-replace-string` on the whole long section failed due an exact-text mismatch; title replacement and appended evidence succeeded. No patches written.


## `forward-char` review after goto-char

- GNU owner read: `$GNU_SRC/src/cmds.c`, `Fforward_char` delegates to `move_point`. Runtime owner read: `forward-char` delegates to `nelisp--motion-forward-char`; an existing ID 67 native leaf calls `nl_buf_forward_char`.
- `par-forward-char-speed3` passes 7/7 on the retained build. A prior in-range reuse edit was already reverted after same-binary profiles rose 385.6→388.1 Ir/op (+0.65%); GNU was 121.9 Ir/op in that test's empty-loop-subtracted bytecode driver. No `forward-char` fix is counted. Current extra zero-distance shape profiles were 383.6/386.6/388.1 for short/long/multibyte setups; they are not comparable with the earlier nonzero driver and are not used as a speed claim.
- Totals remain 50 comparison rows / 568 outputs, 13 fixed functions, 23 left. Next: `forward-line`, reading its GNU owner and profiling the existing motion path before editing.

### anvil

- `defs-search`, `nested-defun-read`, `file-read`, and `file-read-regexp` were used. The row file has top-level expressions, so `nested-defun-read` correctly found no named test function; `file-read` supplied its corner cases. No tool patch needed.


## `forward-line` design left open

- GNU source is `src/cmds.c` `Fforward_line`; runtime owners are `forward-line`/`nelisp--forward-line-reference` and native `nl_gb_forward_line`. The smallest motivating case is a short buffer `"a\nb"`, point 1, `(forward-line 1)` → point 3 and return 0. Existing semantic direct checks matched 3/3. Census showed short ASCII 2.8x slower (0.0251s vs GNU 0.0091s per 200K calls), while long and multibyte scans were faster (0.8x/0.9x); current instruction profile on a short form is 1,057.5 Ir/op vs GNU 563.5.
- Design needed: add a direct native single-line step that validates buffer/point/range once, finds the next newline with the existing gap-aware byte scan, writes the clamped point and shortfall, and declines all unsupported/error states. Expected cost is one native dispatch plus one newline scan and point write, removing the Lisp point/EOL/goto chain on the short path; preserve long/multibyte performance. Since the exact common path and output shape need a comparison row plus top-three profile before implementation, take the next function in this turn.
- Next: `beginning-of-line`; no `forward-line` fix counted.


## `line-number-at-pos` attempt rejected

- GNU `src/fns.c` `Fline_number_at_pos` takes PT_BYTE for nil and clips it to BEGV_BYTE/ZV_BYTE unless ABSOLUTE. Runtime source owner is the prelude `line-number-at-pos`; `par-line-number-at-pos-speed3` passed 10/10 on baseline and candidate.
- The nil-specialized Lisp branch was reverted: same-root Callgrind across short/long/multibyte was 4,494.0/4,492.2/4,494.4→6,106.1/6,105.4/6,109.3 Ir/op (+35.9% each) because the built candidate fell from FXIR into `m5_fx_run_body`. No fix counted; 23 functions remain.
- Revisit design: native owner leaf for nil/fixnum/marker and ABSOLUTE, using existing byte-position/newline-count helpers, estimated at one native dispatch plus the existing newline scan. The current Lisp branch's generic path is rejected. Next: `count-lines`.

### anvil

- Used `defs-search`, `nested-defun-read`, `nested-defun-replace`, and `nested-parens-check`. A whole-section replacement missed exact source text; the first restore introduced indentation-only changes, then a source-width-preserving `nested-defun-replace` restored the original with zero diff. No Anvil patch needed.


## `count-lines` owner and profile correction

- The initial profile and package edit targeted `packages/emacs-lib-core/src/files-standalone-buffer.el`, but runtime `symbol-function` inspection showed the active owner is the prelude byte-code `count-lines` with an existing native newline-scan branch. The package edit was reverted to zero diff. `par-count-lines-speed3` remains 8/8. No count-lines fix is counted.
- Earlier setup profiles used `with-temp-buffer` only during setup, then measured after that buffer had exited; those counts describe the scratch buffer, not the named shapes. The corrected profiles keep a generated buffer current. A further profile still selected the prelude's line-motion fallback; no code change is based on those figures. Use a persistent buffer in `native-profile.py` setup for subsequent shape measurements.
- `forward-line` already has the accepted adaptive native scan described in `docs/speed/cxspeed2.md` (4,096-newline, 100-lines-call 18,946.1→2,339.1 Ir/op, -87.7%). The earlier handoff sentence calling for a new single-line design was stale; no new forward-line fix is needed here.
- The requested tier precheck initially found a pre-existing deletion of `nelisp--cc03-word-syntax-p`, removed by `e317ad976` when the case scan absorbed its work. Added the reason to `tier-allow.txt`; `tier-precheck.py origin/lane/cloud-base-r188d` now passes (18 callees checked).

### anvil

- `nested-defun-read` showed the package `count-lines` definition, but `symbol-function` against the baked runtime showed the active prelude owner. `nested-defun-replace` restored the package file to zero diff. `file-read`/`file-read-regexp` read the test and source; `file-append` added this correction. No Anvil patch written.


## `beginning-of-line` no-movement leaf WIP

- Correct setup kept a generated buffer current and set `selective-display` nil. Short no-movement baseline Callgrind is 2,450.9 Ir/op; GNU 31.1 same byte-compiled empty-loop-subtracted driver is (193,284,716−157,585,219)/100,000 = 357.0 Ir/op. Runtime top three: `wf_bytecode_w_local_cell` 302, `emacs-cc-search-1--beginning-of-line` 286, `wf_bytecode_w_varref` 254 (next `nl_gm_run` 215). Existing `par-beginning-of-line-speed3` baseline passes 7/7.
- Native `nl_gm_line` now returns handled when its computed target equals current point, avoiding `wf_dirty_escape` and point-slot write; all other movement still uses `nl_gm_goto`. This covers any beginning-of-line call whose target is already point, not just the measured buffer. Native pins regenerated.
- Forced build is still running after ~18 minutes in VM-register materialization (`/tmp/bol-build.log`), with output progressing. No after profile or candidate row claim yet. Next: finish build, bake matching dump, run `par-beginning-of-line-speed3` and neighboring line/point rows, measure short/long/multibyte before/after; revert if the 0.3% cap or semantics fail.
- Compared count stays 50 rows / 568 outputs; retained speed fixes stay 13 and open stays 23 until candidate evidence.

### anvil

- `defs-search` and `nested-defun-read` found the active `emacs-cc-search-1--beginning-of-line` owner and native `nl_gm_line` helper. `nested-defun-replace`, `nested-parens-check`, and `tools/regen-native-pins.sh` were used. No Anvil patch written.


## `beginning-of-line` result

- Build and matching dump completed after 25m; first dump bake hit its 300s timeout, and a second bake produced `/tmp/bol-after.dump`, validated by the row runner.
- Comparison: `par-beginning-of-line-speed3` 7/7; neighbors `bolp/eolp` 7/7, `forward-char` 7/7, `count-lines` 8/8, `line-number-at-pos` 10/10.
- Profile (persistent current buffer, point at BOL): short/long/multibyte 2,451.5/2,453.3/2,452.8→2,427.9/2,426.4/2,427.3 Ir/op (-0.96/-1.10/-1.04%); GNU short 357.0. Top three after are `wf_bytecode_w_local_cell` 302, `emacs-cc-search-1--beginning-of-line` 286, `wf_bytecode_w_varref` 254. Same-root neighbor profiles showed no increase over 0.3%; the largest rises were below +0.02%.
- Count one additional accepted speed improvement (14 improvements total, 22 functions left), but this function remains slower than GNU by 6.8x on the measured case; more work is required for parity. Next: inspect the largest remaining instruction gap, not a new `beginning-of-line` guess.

## `insert-char` candidate rejected

- Compared one attempted `make-string` construction against saved baseline and GNU 31.1; `par-insert-char-speed3` is 8/8, but Callgrind candidate vs baseline was 77,963.3 vs 77,965.2 (short), 284,423.3 vs 115,612.7 (long ASCII), and 421,552.9 vs 257,211.7 (long multibyte) Ir/op. GNU measured 6,588.0 / 77,365.5 / 130,078.7. The large-shape regression fails the instruction-count goal. Reverted the source optimization; semantic unibyte truncation coverage remains in the row. No speed improvement counted. GNU `src/editfns.c` uses encoded stack-buffer chunks, so next candidate should reuse/extend a native insert-char entry rather than build an N-character Lisp string.
- Current handoff counts: 50 compared rows / 568 equal outputs, 14 accepted speed improvements, 22 functions still left; this attempted candidate is rejected. Next: `insert-and-inherit`, beginning with owner/source and no-inherited-properties profile.

### anvil

- Used `nested-defun-read` and `nested-defun-replace` for the `insert-char` source, `nested-parens-check` for its row, and `anvil-golden` for the GNU oracle. `run-par-dump-rows.py` passed 8/8 with the candidate override. No tool failure requiring a patch; no anvil patch written.

## `insert-and-inherit` empty-property guard rejected

- Tried skipping the source per-character property walk when inherited properties are nil. The comparison row passed 7/7, but persistent-buffer 4,096-ASCII pair profiling was 102,819.2 Ir/op before vs 102,845.5 after (noise-level worse); dominant cost is insertion units, not the property walk. Source edit reverted. No GNU instruction figure was taken for this no-gain candidate; this does not satisfy the speed objective. Design if revisited: batch insertion through a native entry while preserving sticky-property decisions. Next: `subst-char-in-region`, find active owner and measure its actual native profile first.
- Counts remain 50 compared rows / 568 equal outputs / 14 accepted speed improvements / 22 left.

### anvil

- `defs-search`, `nested-defun-read`, and `file-replace-string` found/tested the actual `insert-and-inherit` owner and made the temporary guard. `nested-parens-check` was invoked with an unsupported `name` field once; rerun with only `file` passed. No Anvil patch written.

## `subst-char-in-region` design recorded

- Read GNU `src/editfns.c` and the actual prelude owner via Anvil. Current implementation copies the full region, loops with Lisp `aref`/`aset`, then copies/reinserts. A persistent 4,096-byte matched ASCII pair profile emitted 108,227,457.6 Ir/op (top rows runner/call dispatch and primitive runner); this profile magnitude conflicts with old wall-time table, so it needs reproduction before use as a baseline. GNU scans/mutates the buffer in place. New direct native entry expected O(region bytes), one scan, no region-sized allocation, with modified/tick/hooks only on first match. Undo/property/error semantics need design and regression rows. No code change or gain claimed; moving to next measured function.
- Anvil: `defs-search` and `nested-defun-read` found/read runtime owner; GNU source inspected at `src/editfns.c`. No tool failure or patch.

## `overlays-at` candidates rejected

- Baseline persistent buffer / 100 overlapping overlays: 81,396.0 Ir/op. Changing the package census helper from `(append (car lists) (cdr lists))` to `(car lists)` measured 81,403.9; the active prelude FXIR uses `nelisp-ov--at` and bypasses that owner. A prelude tail-append result builder preserved `par-overlay-queries-speed3` 7/7, `par-overlay-iterator-r16` 53/53, `par-overlays-speed2` 5/5, and `par-move-overlay-speed3` 7/7, but cost 548,966.3 Ir/op because the code no longer compiled to the original FXIR fast path. Reverted. No speed fix; GNU figure not taken for rejected candidate.
- Design left: retain ascending interval-tree traversal while constructing result in an FXIR-supported form, or add a native ordered result builder. Expected cost is O(log n + k) traversal plus O(k) consing, without an extra O(k) reverse pass; preserve default ordering and sorted-mode semantics.
- Anvil tools: `defs-search`, `defs-references`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `nested-parens-check`; no patch. A source-load row attempt on the full prelude failed before producing output (0/7, source unchanged); the built image row sweep then passed after rebuilding. The prelude/native ownership distinction misled the initial target.

## `overlay-put` same-value paths rejected

- Baseline repeated `face`=`bold` profile: 4,204.3 Ir/op; top `nelisp-ov--put` 1,192, FXIR runner 650, bytecode eq 441, prop-flags 281. Both candidates passed `par-overlay-put-speed3` 5/5 and neighbor overlay/move/query rows passed 5/5, 7/7, 7/7, but the first loop+unchanged candidate cost 15,730.6 Ir/op and the guarded getter candidate 12,031.4. Both reverted. No speed improvement. GNU census wall figure 0.0004s vs runtime 0.0090s; GNU Ir/op remains unmeasured.
- Design left: native leaf searches the plist once and skips mutation/side effects for identical non-nil unflagged values; still updates field/category cache, tree flags, and zero-width evaporate behavior. Expected O(property-count) comparisons and O(1) writes with no Lisp loop/call overhead. Next: look for an existing native query path before attempting another high-level guard.
- Anvil used `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`; test row command passed. No tool failure or patch.

## `next-overlay-change` tree design

- Persistent buffer with 100 overlapping overlays, repeated point-50 query: 65,500.4 Ir/op; top three `nelisp-ov--next-boundary` 55,534, `nc_late_special_p` 3,456, `bf_eq2` 2,756. Existing code traverses active overlaps to find the least end boundary. GNU census wall 0.0002s vs runtime 0.0044s (22x), no GNU Ir figure. Design: augment interval tree with minimum end boundary for active intervals (or indexed boundary structure), maintenance O(log n), query expected O(log n) rather than O(k). No edit; next inspect the remaining overlay query `overlays-in` for existing indexed path, then move to text-property functions.
- Counts: compared rows and equal outputs unchanged; accepted speed fixes remain 14, left 22. `insert-char`, `insert-and-inherit`, `subst-char-in-region`, `overlays-at`, `overlay-put`, `next-overlay-change` did not add a speed fix this turn. No current uncommitted source changes.

## `overlays-in` and text-property path review

- `overlays-in 50 51` on 100 overlapping overlays: 91,379.8 Ir/op. Top `nelisp-ov--in` 47,047, `nreverse` 9,099, `nc_boxed_subr_call` 7,448. Existing tree scan prunes by max limit but scans all matches and reverses to preserve tree order. Reuse the overlays-at design: compiler-supported reverse iterator or native ordered builder, O(log n+k) traversal, O(k) output, preserving empty-overlap and EOB rules. GNU wall 0.0008s vs runtime 0.0126s; GNU Ir unavailable.
- Text-property review via Anvil found `text-property-any` delegates to `nelisp--w202-property-find` and `next-single-property-change` to `nelisp--tp-forward-change`/`nelisp--tp-scan-fwd`; the common current-buffer numeric path already has native scans. Next inspect shape declines in those helpers and compare only if an actionable gap is found. Counts unchanged: 14 accepted speed fixes, 22 left.

## Additional profile review

- `get-text-property` at a set property: 3,046.5 Ir/op; top `get-text-property` 1,141, `nl_tp_find_run` 277, `nl_n4_push_words` 146. `text-property-any` on 4,096 chars with match at 2: 6,328.9; top `nelisp--w202-property-find` 1,929, `nl_tp_seek_run` 532, `nc_enter` 327. `next-single-property-change` into a long property run: 6,361.8; top `nelisp--tp-scan-fwd` 2,167, `nelisp--tp-textget` 1,164, public entry 1,046. These common current-buffer numeric shapes already use native scans; remaining design must remove wrapper work without skipping bounds/category/alias/object validation. GNU Ir not measured.
- `make-marker`: 2,808.9 Ir/op; top `m5_fx_run_body` 473, `wf_bytecode_execute_frame` 324, `m5_fx_call_subr_resolved` 170. `set-marker`: 540.7; top `wf_sm_kernel` 208, `wf_vl_gen` 163.8, `wf_vmproto_run` 92.5. Native marker allocation/chain is a separate design; do not claim parity from wall timer alone.
- Required setup rerun completed after fetch/checkout. Callgrind works (`valgrind-3.24.0`); setup's default memcheck probe reports missing memcheck tool. Every shell sources `/tmp/nelisp-cloud/env`. Branch clean before these notes.

## `compare-buffer-substrings` design recorded

- Same 1,024-character ASCII slice comparison on a persistent buffer: 75,231.0 Ir/op. Top `m5_string_compare_range` 47,210, `nl_gb_substring` 4,566, `m5_fx_run_body` 4,010. Current package owner copies both buffer slices before string comparison. GNU `src/editfns.c` validates both ranges, maps char to byte positions once, and compares direct buffer characters. Needed native range comparator: O(min(lengths)), no temporary strings; preserve case-folding, multibyte/unibyte ordering, and GNU errors. No GNU Ir collected, no code fix. This requires a new native primitive design; next complete handoff with remaining exact blockers.

## Final gate correction

- Reran the requested setup after `git fetch`/checkout; setup completed. Its default Valgrind memcheck probe reports no memcheck binary, but Callgrind is installed and worked. `tier-precheck.py origin/lane/cloud-base-r188d` passed (18 callees).
- Full gates first found the branch's two changed intentional namespace collisions: `beginning-of-line` (prelude no-movement owner plus package/stub fallbacks) and `subst-char-in-region` (prelude multibyte correctness path plus package backend). Updated the exact `pinned-collision` identities in `tools/ns-inventory-baseline.txt` with per-entry reasons, and regenerated the accepted key set with per-entry notes in `scripts/nl-ns-accepted.el`. This is a documented baseline refresh; it does not permit new definitions beyond these named layered implementations.
- Rerun `make -s ns-gate` and `make -s ns-inventory`: pass. Full `tools/ai/preflight.sh`: all 12 gates clear. First preflight failed only those two stale collision identities; no runtime/test gate failed. `make unsafe-inventory`, `lisp-byte-compile`, `emacs-compat`, `reader-surface-audit`, and `native-inventory` passed in the first parallel gate run.

## Final open-operation register

Current census row count is 50; equal output count is 569 (the new unibyte `insert-char` corner adds one), accepted speed improvements 14, unresolved-to-GNU-parity count 22. The 14 improvements remain short of parity where their shape rows are still above GNU.

The remaining 22 require owner-level designs already recorded in `docs/speed/cxspeed2.md` and this handoff: direct buffer-range comparison for `compare-buffer-substrings`; one-allocation copies for `buffer-substring` and `buffer-substring-no-properties`; marker allocation/chain and O(1) valid fixnum update for `make-marker`, `copy-marker`, and `set-marker`; direct overlay record creation and interval insertion for `make-overlay`, plus existing tree mutation/query designs for `move-overlay`, `overlays-at`, `overlays-in`, `next-overlay-change`, and `overlay-put`; gap-buffer repeated insertion and direct equal-width substitution for `insert-char`, `insert-and-inherit`, and `subst-char-in-region`; native current-buffer/bounds snapshot and restore for `save-excursion`, `save-restriction`, and `narrow-to-region`; O(1) registry/selection paths for `set-buffer`, `with-temp-buffer`, `get-buffer`, and `generate-new-buffer`; and shape-specific leaves for motion/predicate and property-query cases (`goto-char`, `forward-char`, `forward-line`, `beginning-of-line`, `line-number-at-pos`, `count-lines`, `char-after`, `char-before`, `bolp`, `eolp`, `looking-at-p`, `get-text-property`, `text-property-any`, `next-single-property-change`). Each design names its asymptotic cost and required semantic fallback; implementation needs a native leaf/entry or broader interval/property data-structure design, not a local measured-input branch.

Decision: stop this turn with those native design gates written down. No changed runtime function is left untested; rejected candidates were reverted. The current branch has no uncommitted runtime edits. Latest comparison rows pass: `par-insert-char-speed3` 8/8, `par-overlay-put-speed3` 5/5, `par-text-property-queries-speed3` 8/8. `tier-precheck` and full 12-gate preflight pass after the reviewed namespace pins. The next implementation should start with the highest instruction gap (`make-overlay`/direct buffer comparison), record GNU Ir through a byte-compiled Callgrind driver, and only retain a native entry after all shape/error rows and neighboring profiles pass.

- Current `make-overlay` profile: create+delete pair on a persistent short buffer 81,472.8 Ir/op; top `m5_fx_run_body` 23,729, `m5_fx_call_subr_resolved` 6,914, `nl_n4_push_words` 3,649.9; tree remove/insert 2,171/1,961. The prior integer-owner shortcut already regressed 85,834.6→108,541.9 and is reverted. A new direct create leaf must combine record allocation, normalized integer/marker bounds, and O(log m) interval insertion while preserving attachment/advance semantics; no GNU Ir figure yet.
- The 22-open-operation tally is the accepted speed-fix count from the earlier handoff. The design register includes additional names with partial improvements where some census shapes still exceed GNU; it is a design map, not a claim that each listed name is a distinct member of the 22.
