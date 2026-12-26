# Handoff: fast start and threads on arm64 Linux (branch cloud/arm64img)

Base: origin/lane/cloud-base-r188c, then a merge of origin/cloud/arm64. Task: six items, one commit each.

## Done and verified
- Item 1, cold image (c39eb12e). Cross-built on x86-64. arm64 start under qemu 2.6 s with the image, 80 s without.
  Same results with `qemu-aarch64-static -p 4096|16384|65536` and with NELISP_COLD_FORCE_RELOCATE=1. Truncated, grown,
  empty, bad-magic, foreign and unreadable images behave as on x86-64 (handoff-arm64img/cold-integrity.sh).
  ERT: cold-fixed-base 9/9, cold-sparse-intern 5/5, cold-reloc-pack 4/4, dump-write-error 4/4.
  Not checked: `.artifact.cold` on arm64; comparison of the x86-64 binary with the base (base build never finished).

## Half done: compiles and passes ERT, never run in an arm64 (or x86-64) runtime binary
- Item 4 (c382fe79): nelisp-asm-arm64.el, nelisp-aot-compiler.el, nelisp-signal-compiler.el, nelisp-standalone-build.el.
  LDAXR/STLXR atomics, `code-sync`, clone flags 331520 (what glibc sets), acquire loads, arm64 signal code and restorer.
  Shared bug fixed: `nl_thread_spawn_dispatch` kept the clone result in a slot parent and child share
  (now `nl_thread_spawn_after_clone`); this changes x86-64 on purpose.
- Item 5 (a6408042): stack maps for arm64 (`--smap-geometry`, `--stackmap-finish`, gc-regs stub, `nl_stackmap_scan_frame`).
- Item 2 (631b2941): nelisp-vmproto.el emits the fast loop for arm64 by translating each x86 instruction (`vmp--a64-op`);
  the x86-64 and win64 unit is identical to before (vmpcmp.sh). Also enabled: read-only blobs, load prefilter, sockets
  (ppoll for poll), closed scalar helpers.
- ERT after these edits: vmproto-a64 3/3 (every instruction form against the x86-64 CPU), vmproto-abi 3/3,
  arm64-linux-exec 17/17, aot-stackmap 19/19, private-stackmap 22/22, asm-arm64-gas 7/7, fxir-native-effects 11/11.
  nelisp-standalone-target-test was edited (sockets, threads) and NOT re-run since item 4.

## Not started
- Item 3, runtime dump; item 6, default target, make target and script. Doc 151 is not updated.

## Open failure
- par-hashsort1 on the arm64 binary of item 1 prints `(weak 2 t)`, GNU `(weak 1 t)`, twice out of twice. Likely cause:
  without stack maps, dead slots and never-written high halves of 16-byte slots were scanned. Item 5 should fix it; unproven.
  (An extra `t` line at the end is only `--load` printing its value.)

## Next step
Build arm64 from this branch (about 20 min), then run par-hashsort1, thread-spawn/nelisp-thread-*, sockets and a sample of
par rows under qemu; repeat with `(nelisp--debug-switch 97 3)`, which poisons dead stack words and so tests the maps.

## Findings for the open items
- Symbol tables of both binaries (item 1 builds): arm64 lacked only the loop, blobs, prefilter, sockets, threads and
  the x86 `.neln` demo; all fxir rows were there. Still x86-only: fx dense dispatch (needs jump tables in the arm64
  compiler), `nl_gc_linux_vsize` (statm counts kernel pages), register promotion, typed ptr calls, dynamic FFI.
- Item 3: `run_lisp` in tools/dev/nemacs-runtime-dump.py and the provider calls in scripts/build-nelisp-bootstrap.el
  (about line 2594) start NELISP_BIN directly; both need a qemu prefix when the ELF machine is foreign.
  `nelisp-standalone--cold-command` already does this for the cold image. Dump time under qemu is unknown.
- Item 6: Makefile about 515-545 (NELISP_NATIVE_STANDALONE_TARGET), nelisp-standalone-arena-rewrite.el:27,
  run-par-dump-rows.py (starts the binary directly).

## Commands that worked
- `handoff-arm64img/build-tree.sh TREE TARGET` (edit its paths): make standalone-reader with
  NELISP_STANDALONE_TARGET=linux-aarch64; the result is target/nelisp-aarch64 and .cold.
- `qemu-aarch64-static target/nelisp-aarch64 --load test/par-hashsort1.el`; `handoff-arm64img/ert.sh FILE...`.
- Bake: `make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=. NELISP_BIN=target/nelisp EMACS='emacs --batch'`
  (EMACS=emacs fails); stopped while building the bundle.

## Traps
- A build takes 4 to 6 GB; three at once were killed for lack of memory (15 GB).
- arm64 frame: x29 at +0, x30 at +16, slots 16 bytes apart. Compiled code never uses x19-x28; the loop owns x19-x25.
- Still to do from the task before the last push: tools/regen-native-pins.sh, the make gates, preflight.sh,
  tier-precheck.py; the removed `--linux-aarch64-intern-region-init-form` may need a line in tier-allow.txt.
- Remove HANDOFF.md and handoff-arm64img/ before the branch is merged.
