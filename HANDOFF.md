# Handoff: fill-paragraph at GNU's cost (branch cloud/fill2)

Remove this file and handoff-fill2/ before merging (AGENTS.md allows no handoff files).
Base: lane/cloud-base-r188b with lane/cloud-base-r188c merged. The goal (at most GNU's cost) is NOT reached.

## Done and verified
- 85403173, 0ca570ac: test/par-fill2-all.el/.gnu, tools/ai/fill2-ops.el/.py (instructions per operation).
- 36c40ad5: native family nl_fl_w (24 builtins nelisp--fl-NAME) in lisp/nelisp-cc-fx-call-primitives.el, installed
  by packages/emacs-lib-core/src/emacs-cc-z-textentry-1.el; Lisp paths corrected to GNU; wider test.
  Built ("build 1") and baked: par-fill2-all 12228 lines, 0 differ. prov.el: public names hold the entries.
- test/nelisp-textentry-leaf-test.el: 3/3 in host Emacs. make -s native-inventory: 500 checked, 0 findings.
- Callgrind instructions per operation, before -> build 1 (GNU); full tables in handoff-fill2/ops-*.tsv:
  fill-paragraph 8,703,090 -> 4,466,673 (1,490,586); fill-region 8,681,528 -> 4,451,905 (1,487,238);
  fill-individual 14,433,332 -> 8,725,752 (2,313,614); do-auto-fill 851,656 -> 785,204 (112,812);
  comment-fill 4,212,673 -> 4,304,043 (453,867), so comment filling did not improve.

## Half done: WIP commit, never built or baked, no measurement
- scripts/nelisp-standalone-build.el:
  - wf_bytecode_w_boxed: attached markers count as positions in = > < <= >= - max min % opcodes
    (was about 4,200 instructions per comparison, 66 per fill-paragraph).
  - wf_bytecode_call_subr_at split out of wf_bytecode_call_subr_argv; wf_bytecode_call_provider_subr calls
    a Subr provider of a buffer opcode without consing (used in wf_bytecode_call_named_value).
  - check-parens ok; tools/regen-native-pins.sh changed no files. The build was stopped part way.
- scripts/nemacs-runtime-image-preload.el: standard-display-table starts nil, as in GNU batch (preloading
  disp-table.el made an empty table, looked up for every column: about 450,000 instructions per
  fill-paragraph); drops the feature disp-table and autoloads two commands again. Needs only a bake.

## Open failures
- Neighbouring par rows on build 1, stopped early: 77 of the 145 names in rows.txt finished, 75 match. Differ:
  par-regexp-category-program and par-selfinsert-hooks. Cause not examined, and not compared with the base.
- One third of rows.txt never ran: par-forward-word-perbuf-time is an excluded row and aborts its part.
- ERT nelisp-arithmetic-direct-reader-table-identity fails: 24 rows were added to the table (241 -> 265
  expected); length and sha256 in test/nelisp-native-arithmetic-direct-test.el are not updated.

## Next step
Build, bake, then par-fill2-all, fill2-ops, and the two differing rows against the base build.

## Not done
- Registrations: scripts/reader-surface-audit.el, test/nelisp-builtin-arity-test.py,
  test/nelisp-standalone-target-test.el, tools/ai/wordroute-gencheck.el, tools/ns-inventory-baseline.txt.
- nl_fl_goto is unused. ERT of the touched files; gates unsafe-inventory ns-gate lisp-byte-compile
  emacs-compat reader-surface-audit ns-inventory; tools/ai/preflight.sh: none run.
- Remaining cost: comment-fill spends most in edits through change hooks and syntax-propertize;
  fill-paragraph in regexp scans (about 0.55M), VM dispatch and save-excursion (0.22M).

## Commands that worked
- make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1 (18-38 min, detached)
- make -f mk/emacs-lib.mk bake-runtime-dump NELISP_BIN=target/nelisp-dynamic
  NEMACS_RUNTIME_DUMP=build/new/nemacs-runtime.dump EMACS="emacs --batch" (under 3 min)
- Set S in handoff-fill2/env.sh to that directory and source it; nl.sh FILE and gnu.sh FILE run a file;
  cmpfill GNU OUT; python3 tools/ai/fill2-ops.py --binary $BIN --dump $DUMP --out DIR;
  P=DIR python3 p1.py OP 40 self|incl|lisp|callers:SYM|callees:SYM; d.py NAME prints a native definition.

## Traps
- Private Subr names are deliberate: a public name (insert) would dispatch to the old leaf.
- Byte-code buffer opcodes use frozen providers, not the public function cell.
- Package and preload Lisp needs a bake only; lisp/nelisp-cc-*, the prelude and the build script need a build.
- target/nelisp-dynamic is still build 1. A leaf test needs 0/1 conditions, not a bare (= ...) as a value.
- ids.new, used by p1.py for nc_ names, belongs to an earlier build; those labels may be shifted.
