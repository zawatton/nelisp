# GUI precompilation review — r139 (fea8c8d74)

**Fix the existing GUI bytecode build first. Keep XCB out of the shared dump.** The supplied trace explains most of one cold `up`. It cannot establish how much of the *regression* is compilation without equivalent traces on both revisions.

## 1. Bytecode — right diagnosis, wrong build path

**Blocking build bug.** In `mk/emacs-lib.mk:2209`, Make expands `$(NEMACS_GUI_ELC_STAMP)` before its definition at :2218. Confirmed with `make -f mk/emacs-lib.mk -qp NELISP_ROOT=. bake-runtime-dump` on r139. The only prerequisite is `build/nemacs-runtime.dump`. The explicit `nemacs-gui-elc` target already compiles all XCB files beside their sources (:2217–2233). Even a successful stamp permits rejected or subsequently missing files. The bootstrap globs only populate a name table (`scripts/build-nelisp-bootstrap.el:370–392`). Bytecode eligibility separately lists redisplay at :810–817, :834–846.

First compare the explicit target against source, then move the stamp definition before use and verify installed outputs. Check loaded paths and `byte-code-function-p` for each hot cell. Preserve newer-source precedence on both entry paths (`packages/emacs-lib-core/src/nemacs-main.el:2661–2665,2731–2739`, only the first binds it locally). Preserve cross-file special declarations (`scripts/nemacs-gui-compile.el:5–12,65–74`) or the timer deferral at `packages/nelisp-gui-xcb/src/nelisp-gui-frontend.el:2029` can silently become lexical.

**Gain.** Actual GNU bytecode bypasses closure FX deferral and registration (`scripts/nelisp-stdlib-prelude.el:34418–34429,34733–34742`). Callees still in source can compile. Commit `25a60184d` reports ~250 ms saved to first paint and rd4 first up 19–38 → 15–30 ms. For this rd2 sample, 35 ms of 41 is the compile-only ceiling at unchanged execution cost. Neither 6 ms nor recovery of all 573 ms is guaranteed.

## 2. Warming — valid for remaining closures only

Profile names need live closure bodies (`scripts/nelisp-stdlib-prelude.el:35198–35203,35277–35300`). Runtime-image replay skips that dump hook (`scripts/nemacs-runtime-image-preload.el:607–612`). Pango already retries a narrower list after load (`packages/nelisp-gui-xcb/src/nelisp-gui-pango.el:5683–5687`, `packages/emacs-lib-core/src/emacs-redisplay.el:13379–13390,13406–13418`). Extend it only for measured source holdouts. First-frame registration shifts latency into startup. A GUI-only baked image can save residual compile time if records survive restore. Neither adds FX benefit to bytecode. Shared preload changes terminal feature visibility, installs a title watcher and frame advice (frontend :1047–1054), and risks freezing stale definitions. Keep display resources process-local.

**Payload.** Sidecar bytecode and VM warming add **0 native row bytes**. The 298 session calls are not a native candidate inventory. At ~31.7 MiB, ~315 kB remain, just ~1,056 bytes per candidate if all 298 qualify. Total cost cannot be inferred from timings. Pin none initially. For sustained hotspots rank by warm time saved per byte, ensure matching source bodies survive loading, then difference baseline and candidate UNIT-SIZE and META independently against 32 MiB and 2,456,797 bytes (`lisp/nelisp-fxir-native-data.el:4–14`, `tools/ai/compall2-unit.el:9–26,82–101`).

## 3. Gate — necessary, add steady-state GNU comparison

Run this gate before and after each change. Alternate fresh processes on identical Xvfb fixtures, measuring launch through first paint, first up/insert and repeated moves/edits with folds on/off. Compare distributions with GNU 31.1, verify FX traces separately, and retain G5, dump bytes, par and GUI shots. Timing/redisplay tracing bypasses retained paint (Pango :4785–4794). Require unchanged fallback and pixels for folds, wraps, overlays, line numbers, mode/echo updates and forced repaint.

The gate saves no time. For a remaining warm gap, count full-frame fallbacks, reshaped runs and damaged rows in the existing cursor/edit paths (Pango :4502,4634–4636). Mirror GNU 31.1 `src/xdisp.c:20924,20959` (`try_cursor_movement`, `try_window_id`) and `src/dispnew.c:5001` (`update_window_line`) to reuse valid glyphs and redraw only changed spans. Expect savings only on avoidable work. Cold traces cannot price that gain or demonstrate GNU parity.
