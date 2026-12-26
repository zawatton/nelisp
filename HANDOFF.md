# Handoff: value unification (Doc 252, stages 5 to 9), branch cloud/value1
Base `de65c00a` (origin/lane/cloud-base-r187). /tmp scripts and data are in `handoff-value1/`; they
contain /tmp and /home/user paths, so adjust them.
Trees they expect: /home/user/base (base), /next (swap trial), /pins (default identity build).

## Done and verified
- The value WORD layout is written once: `lisp/nelisp-value-layout.el` (`vw-*` forms, lowered before
  code generation). About 5,900 uses. `make value-word-gate` refuses new direct uses: 66 baselined.
  Its failure path was proved by hand (PASS, inject `(- src 2)`, FAIL, PASS).
- Default build of 94eacb96 plus the pass fixes: same bytes as base except the 3 embedded source
  hashes (`tools/value-layout/same-runtime.py`: differing=150, other=0). The .cold/.digest files also
  differ and were not analysed. The binary embeds its path, so both were built under one path
  (`unshare -m`, bind mount).
- `tools/value-layout/unit-sources.el` (new, 1.5 to 4 min, no compile) dumps the source of all 119 units. Base
  and this tree were equal after the `val-load`/`symobj` fixes, before the host macros were added.
- At e23a5b55: unsafe-inventory, ns-gate, lisp-byte-compile, emacs-compat, reader-surface-audit,
  native-inventory and ns-inventory passed. regen-native-pins made no change.
- Base numbers: 72 IR rows (`handoff-value1/ir-base/`), image and collector checks (`image-base.txt`).
  Heap after org 106,358,928 B, VmRSS 237,252 kB, dump 106,450,944 B, .text 35,989,056 B, binary
  48,517,368 B. Already failing on base: 8 par rows (startup, bytecode-image-after-load,
  r96-dired-timestamps, r99-file-errno, nested-env, nested-env2, alloc-io-load,
  native-comp-async-unwritable) and 6 abi tests (cell-word, char-table-legacy, decl-tail-word,
  reader-pool, value-clone, lambda-object).

## Half done (last commit, WIP; its gates and ERT were not rerun)
- Swap trial (`NELISP_VALUE_LAYOUT_SCRATCH=swap`: cons 6, vectorlike 2). It has never run yet. The last
  finished build segfaulted in `nl_eval_inner_cons_w`: tag 6 came from the helper
  `nelisp-value-width-lp64-reference-word` (symbol objects) and from `nl_big_word`. Both now use `vw-ref`
  and the helper is deleted. The rebuild was stopped, so the fix is untested. No trial measurements exist.
- Host macros for the `vw-*` forms, at the end of `lisp/nelisp-value-layout.el`, let tests evaluate unit
  source. The unit dump and ns-gate were not run after adding them.
- `docs/design/252-...org` is not updated. The draft is `handoff-value1/doc.org` (placeholder `@FORMS@`, base
  numbers only, no trial table).

## Open failures (all caused by this branch; list in `ert-reg`, last results in `ert-last-rerun.txt`)
Rerun stopped after 19 files: 9 pass, 10 fail. The rest of `ert-reg` was not rerun with the macros. Causes seen:
- `void-function vw-is` / `vw-isnt` / `vw-fixnum-shl`: evalfast, forward-word-leaf, checked-promotion-env.
- `No WORD of class view in v1`: checked-promotion, checked-promotion-env. `void-function shl`: directcall-leafprim.
- `ert-test-failed`, not looked into: bytecode-equal-gateway, fxir native-arith, condition-facts, effects, subr.
- weak-word: `Unbound DSL name: vectorlike`; that test has its own interpreter, so lower at its source lookup.
- standalone-target, thread-startup, typed-save-restore-local, p13, wave-11-static-imm32-table have no base log.
- About 440 of 780 test files were never run (`ert-files2` minus `ert-f3`). preflight.sh was not run.

## Exact next step
1. Dump units of base and this tree with unit-sources.el and `cmp` them (checks the macros).
2. Fix the tests above; run `reg.sh NAME` for each name in `ert-reg`.
3. Build the swap trial. If it runs: bake.sh, par.sh, abi.sh, image2.sh, ir.sh, org.sh, and compare with base.
4. Default build of the final tree under the base path, then same-runtime.py. Then Doc 252 with the final
   table and order of edits, the gates, preflight. Remove HANDOFF.md and handoff-value1/.

## Commands that worked
- `emacs --batch -Q -L lisp -L src -L scripts -l tools/value-layout/unit-sources.el OUT [raw]`; copy a raw OUT to
  X.el and run `python3 tools/value-layout/word-forms.py list X.el` to see tags made by helper functions.
- `build.sh TREE LOG NELISP_VALUE_LAYOUT_SCRATCH=swap NELISP_REPRODUCIBLE_BUILD=1 NELISP_VERSION=value1
  NELISP_SOURCE_REVISION=de65c00a` (about 24 min, 4.2 GB; two at once at most).

## Traps
- The profile `doc252` is refused: views occupy tag 000, nil=3/t=7 are literals, and packed relocations
  store `ptag>>1`, so they cannot hold the odd tags 3/5/7.
- `(:const N)` in nelisp-fxir-native-data.el is a pool index, not a WORD.
- Bake needs `EMACS="emacs --batch"`. `make gate-mutation-verify` starts a full rebuild (out of memory).
- Compaction only runs when no typed cons/symbol/float blocks exist, so moving tests need `move11.el`.
