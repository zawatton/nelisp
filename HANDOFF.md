# Handoff: Emacs dynamic modules (branch cloud/modules1, base r188c merged)

One WIP commit holds everything; nothing was committed per item. Remove this file and handoff-modules1/ before merging.

## Verified (on build 2, before the last native edits; Lisp files loaded over it from source)
- GNU emacs-module-tests.el with unchanged mod-test.c: 38 tests run, 37 pass, 1 skipped as in GNU
  (module-darwin-secondary-suffix). `emacs-module-tests/interleaved-threads` was EXCLUDED: never passed or run here.
- test/emacs-module-probe.el equals GNU's output (.gnu is recorded from GNU 31.1). GNU itself passes tools/emacs-module-smoke.sh.
- Smoke without compiler/gmp.h: exit 77, loud SKIPPED.
- ERT (before the last native edits): nelisp-cc-module-callback-test 4/4; nelisp-aot-buffer-leaf-test 15 pass, 3 skipped.
- Gates: ns-gate, native-inventory, reader-surface-audit, unsafe-inventory pass.

## Half done
- Threads: packages/emacs-lib-core/src/emacs-cc-thread-1.el (rewrite: real threads, one runs at a time, parked worker pool),
  emacs-cc-thread-2.el, emacs-cc-census-process-w301.el (definitions moved out), w302 deleted, hooks in emacs-command-loop.el
  and emacs-process.el; test/par-threads.el/.gnu. Needs the third argument of `nelisp-thread-join' (GIVE), which is
  native: scripts/nelisp-standalone-build.el `nl_thread_join_wait'/`_impl_w', test/nelisp-standalone-target-test.el.
- Native edits that no tested binary has: GIVE; `nl_module_function_p' (missed freshly made function objects:
  `(funcall (probe-make-function 2 5) 1 2)' gave invalid-function); `wf_bytecode_try_apply_words' (byte-compiled
  `(apply 'undefined nil)' segfaults, on the base too).
- Prelude edits, tested only by loading them: function `defalias' records load-history and docstring; backtrace shows
  module signal frames inside handler-bind (`nelisp-backtrace--records'); `time-to-seconds' in emacs-time.el.
- Build 3 has these; it printed "binary installed" (05:47), but make was killed right after. Not baked, not tested, lives only in the old container.

## Open failures
- ns-inventory: ns-prefix-violation 2448 (baseline 2433, base tree 2424), ns-private-escape 4703 (4692, base 4683). Cause of the
  prefix part: GNU names (current-thread, condition-wait, ...) in files whose inferred prefix changed (thread-1, w301 dbus--*).
  Not analysed further: the escape part. handoff-modules1/nsl.el lists findings (`@@' lines); diff against a base worktree.
- par-threads on build 2: lines 1-11 match, then it stops; with the GIVE emulation (mkthr.py) next thread and caller
  overlap. That the native GIVE cures it is expected, not shown.
- par-module-load has not been run on the runtime.

## Exact next step
1. `make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1 > /tmp/b.log 2>&1` (15-20 min).
2. `make -f mk/emacs-lib.mk build/nemacs-runtime-dyn.dump NEMACS_RUNTIME_DUMP=build/nemacs-runtime-dyn.dump NELISP_BIN=$PWD/target/nelisp-dynamic` (3 min).
3. `NEMACS_NELISP=$PWD/target/nelisp-dynamic NEMACS_RUNTIME_DUMP=$PWD/build/nemacs-runtime-dyn.dump tools/emacs-module-smoke.sh` (all tests, threads included).
4. par rows par-threads, par-module-load, and the existing process/thread/backtrace/handler-bind ones:
   `python3 tools/ai/selfgate/run-par-dump-rows.py --tag x --root . --binary target/nelisp-dynamic --dump build/nemacs-runtime-dyn.dump --row par-NAME --evidence /tmp/ev`
Not run yet: preflight.sh, lisp-byte-compile, emacs-compat (tables name the deleted w302 file), ERT of nelisp-standalone-target-test,
native measurements/ledger note asked for by AGENTS.md, per-item commits, final report (35 lines, "anvil" section).

## How GC treats module values
An emacs_value is a handle (serial, index) into a Lisp vector per environment, or a global table; C never sees an object address,
so the collector may move objects, and the tables keep them alive. Finalizers run after garbage-collect or at the next module call.

## Traps
- Always export NEMACS_NELISP and NEMACS_RUNTIME_DUMP; otherwise bin/nemacs mixes binaries and prints void-function nelisp--gb-excursion.
- handoff-modules1/run-module-tests.sh expects /tmp/mt (layout as in the smoke script) and /tmp/pre.el; NOPRE=1 skips loading sources.
- `ptr-call' and `ptr-call-typed' carry fixnums only: pass doubles and 64-bit words through memory.
- The thread registry has 64 entries and never drops an exited thread; each later GC then waits and gives up. Hence the worker pool.
- `garbage-collect' in a worker thread hung; thread-1.el hands it to the main thread. Automatic GC in a worker is untested.
- GNU enters the debugger once per input event, so test debug-on-error in separate processes.
- After native edits run `bash tools/regen-native-pins.sh` (done for the current native sources).
- Known differences, not module bugs: `eq' of equal float literals is t; processes print as vectors; the debugger is entered
  only at the module boundary; handler-bind handlers run after unwinding.
