# Handoff: cloud/wasm3 (the real evaluator in WebAssembly)

Task: items 1-7 of the "compiled subset -> real evaluator" lane, after merging cloud/wasm2.
**None of items 1-7 is finished. No runtime module has been linked or run yet.**

## Decision
Retarget the native runtime program itself (scripts/nelisp-standalone-build.el, linux-x86_64 sources, Linux
syscall numbers) with a new instruction emitter, instead of growing lisp/nelisp-wasm-lisp.el: no second
implementation of a Lisp function. Doc 192 still needs a section 9 for this (the new files already cite it).

## Done and checked
- Merge of origin/cloud/wasm2 (5dd432f6). Generated pins: ours, then `bash tools/regen-native-pins.sh` (ran, stencils checked).
- Emitter smoke test: handoff-wasm3/t1.el + t1.mjs link and run, result 5050149316 as computed by hand
  (tail calls, jump table, and/or, memory, f64). This was before the last emitter edits.
- `nelisp-wasm-build-collect` ran once: 130 units, 12m47s, about 2.1 GB.
- nelisp-wasm-unit-operations parses (42 functions) after the last edit.

## Half done (WIP)
- lisp/nelisp-wasm-unit.el: IR -> wasm emitter and whole-program linker. Frames in linear memory for the
  conservative GC scan, function pointers = 0x700000000 + 16*index, f64 arguments/results travel as i64 bits.
- scripts/nelisp-wasm-build.el: collects IR by advice around `nelisp-standalone--reader-units`, replaces the
  machine-code units (start, gc-regs, float-time, source-loop-scan, cons-write, reader-float, neln-demo; vmproto as `aapcs64`,
  which switches the x86 byte-code loop off so the portable loop runs).
- tools/wasm/nelisp-host.mjs (kernel in JS: memory, console, clock, random, files in memory) and
  tools/wasm/nelisp-node.mjs (Node command): only `node --check`ed, never run with a module.

## Open failures
- Last link error seen: `:kind cons-cdr-raw`. Fixed by `nlw_op_cons_next`; the relink was stopped before it
  reported, so that fix and everything after it are untested. Earlier ones fixed the same way: function names in data-addr,
  f64 arguments, unit-local data names (the last is untested in a fresh collect; the old daemon was patched by hand).
- Not run: ERT, any `make` gate, preflight, tier-precheck, `make wasm-lisp-smoke`, any native build. The merged baselines are
  sums, unconfirmed: ns-private-escape 4700, unsafe-call 8860. New files are not in any gate, Makefile or inventory.

## Next step
Start the daemon, collect, run relink.sh, fix each `:kind`/`:undefined` error until it links; read `:missing` and
`:warnings` in the result; then `--eval '(+ 40 2)'` in Node.

## Commands
    export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
    export NELISP_STANDALONE_TARGET=linux-x86_64 NELISP_STANDALONE_UNIT_CACHE_DIR=/tmp/wasm3/cache WASM_TMP=/tmp/wasm3
    emacs -Q --daemon=wasm -l handoff-wasm3/sess.el      # sess.el names /home/user/nelisp
    emacsclient -s wasm --eval '(nelisp-wasm-build-collect)'         # 13 min; keep the daemon
    handoff-wasm3/relink.sh /tmp/wasm3/r.wasm                         # tens of seconds up to the first error
    node --disable-wasm-trap-handler tools/wasm/nelisp-node.mjs /tmp/wasm3/r.wasm --eval '(+ 40 2)'   # not tried yet
    W=/tmp/wasm3 emacs -Q --batch -l handoff-wasm3/t1.el; node --disable-wasm-trap-handler handoff-wasm3/t1.mjs /tmp/wasm3/t1.wasm

## Traps
- Under `ulimit -v`, Node cannot allocate wasm memory without --disable-wasm-trap-handler.
- The daemon keeps IR only in memory; an edit of runtime sources needs a new collect. reop.el re-parses the operations only.
- Function pointers and x86 text in a native image: `MODULE.cold` and nemacs-runtime.dump carry the build digest of the
  native binary, and the module's `nl_build_digest` is not stamped yet, so they should be refused.
- frame `ref`s of f64 class are refused by the emitter (none met so far). Null reads return data instead of a fault.

## Ideas not started
- Browser REPL without blocking: throw from read(0), keep SP and memory, call `nl_repl_loop` again with saved arguments.
- Fast start: the runtime's own cold image, or a snapshot of linear memory + SP after boot.
- Collect units in parallel (objects with relocations) to cut the 13 minutes.
