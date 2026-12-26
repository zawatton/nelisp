# Handoff: cloud/lib3 (Doc 257 step c, libraries with the complete runtime)

The lane was stopped before any of the six items was implemented. The branch holds the merge and design notes only.

## Done and verified
- origin/cloud/lib2 merged (78be6fdf, pushed). Conflicts in 6 files: file primitives keep the
  GNU-parity bodies inside lib2's file name handler dispatch; `copy-file` from lib2, with this branch's
  error data in `nelisp--copy-local-file`; baselines raised with reasons.
- After the merge `make -s ns-inventory unsafe-inventory ns-gate` exit 0; parens-check had no findings
  (run before the ledger edits).

## Not verified
- The merged tree has never been built to the end, and no comparison row or ERT was run on it.
  target/nelisp is still the prebuilt base runtime, without lib2's application support.
- The baseline build was stopped at the lane's end, about 15 minutes in (last unit applyfn-reader.o); it had no error.

## Half done
- No source file is half edited. The design is in handoff-lib3/DESIGN.md; nothing in it has been tried.
- Items 1-6, docs (Doc 257 decisions, docs/libraries.org), tests, size/time/memory table: not started.

## Exact next step
1. Write scripts/nelisp-library-native.el (hook block + `nl_library_*` functions), hook it into SB as in
   DESIGN.md "Hooks", and make lisp/nelisp-static-linker.el write the link map
   (`nelisp-link-units-dynamic`, `nelisp-link-units-pe32`; `nelisp-link--pe-abs64-site-rvas` finds the abs64 sites).
2. Build once, then bake the editor image, and write the `.so` writer and the glue against that runtime.

## Commands that worked
- `export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608; cloud-start`
- Build (15 min or more): `make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1`
- `apt-get update`, then wine, gcc-mingw-w64-x86-64 and g++-mingw-w64-x86-64: installed only in this container.
- `python3 handoff-lib3/ledger.py` from the clone: regenerates scripts/nl-ns-accepted.el, repins changed collisions.
- `python3 handoff-lib3/abs.py`: counts words in .rodata/.data that look like addresses (19142 into .text).
- `scan.py`, `scan2.py`: find words of the heap images that point into the binary.
Not tried here: `make -f mk/emacs-lib.mk bake-runtime-dump`, `NELISP_STANDALONE_TARGET=windows-x86_64`,
scripts/nemacs-win32-image.el under Wine.

## Traps
- anvil `defs-index-rebuild` over lisp, packages and scripts timed out after 60 s.
- Tests pin the arena BSS unit (test/nelisp-standalone-target-test.el near 1985); allocator forms are proved. Use a new unit.
- Fork children exit with `syscall-direct 231` and 0 or 127; an exit hook must not catch them.
- STACK_TOP (word 268436456) is taken after the image load; the driver must run on the stack that will be scanned.
- After a cold load the next collection is set 1 GiB away; check this for the 100,000 call test.
- PE runtimes carry .bss as zeros in .data (14 MB).
- Coordinator's decisions override Doc 257 owner decisions 1, 2 and 6; the document still says the old ones.
- Remove HANDOFF.md and handoff-lib3/ before the branch is merged.
