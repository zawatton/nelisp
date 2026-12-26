# Handoff: cloud/macos2 (macOS arm64 reader on libSystem)

Task: 5 items, one commit each (the owner's task text has the rules). Base `origin/lane/cloud-base-r188c`.

## Done and verified
- cloud/arm64 and cloud/macos1 merged (9bf915c5 is titled as both but holds only arm64; e958bd28 has macos1).
- Item 2, variadic calls: 63b37c24. ERT for variadic and pointer calls 3/3; the complete
  nelisp-mach-o-image-test.el was not rerun after its last edit.
- Item 1, the layer alone: all 15 tests of test/nelisp-darwin-libsystem-test.el passed (last seen in parts, not in
  one run). Each runs one native program on the x86-64 kernel and, through the layer, under qemu, and compares.

## Design
- One vocabulary everywhere: Linux x86-64 numbers, flags, errno and struct layouts. On macOS
  `nelisp-standalone--target-syscalls` rewrites `(syscall-direct N ..)` to `nl_sys_NAME`, or to
  `nl_os_linux_syscall` for dynamic numbers (-38 if unknown). A constant unknown number is a build error.
- Signal numbers stay native macOS numbers. lisp/nelisp-darwin-libsystem.el is the layer; nelisp-darwin-abi.el its tables.
- test/fixtures/macho-run.c: strict stand-in for dyld and libSystem (signature, 16 KiB pages, W^X, MAP_JIT, no SVC).
  Env: MACHO_RUN_TRACE=1, MACHO_RUN_COVERAGE=FILE, MACHO_RUN_QEMU=PROGRAM (exec of Mach-O children).

## Half done (all in the WIP commit)
- Item 1 build integration, scripts/nelisp-standalone-build.el: units compiled, but the full macOS build has NEVER
  reached the link. First try failed on "no call 56" (clone in nl_thread_spawn_dispatch), fixed in
  `nelisp-darwin-libsystem-rewrite`; the second was stopped by the handoff at the boot image stage, with no error so far.
- Item 3: Lisp files moved to the common vocabulary (edits listed in handoff-macos2/item3-edits-applied.py; already
  applied, don't rerun). Only their parentheses were checked; no test, no build since.
- Item 4: the runner exists; the reader was never started with it. Item 5: not started.

## Open problems
- `nl_sys_wait4` passes a continued child on as macOS's status #x137f, but emacs-process-posix-signals.el now expects
  #xffff. Translate it in the layer.
- packages/nelisp-sys/src/nelisp-sys.el still has a darwin number table; it should equal the Linux one
  (its tests, nelisp-sys-test.el 66-72 and 305-313, expect the old numbers).
- Tests that still expect the old macOS code: nelisp-standalone-target-test.el (about 2023, 2737, 3597, socket and
  thread gating), nelisp-arm64-linux-exec-test.el 473-506, probably nelisp-darwin-process-syscall-test.el and
  nelisp-macos-selfhost-test.el.
- Never called by a layer test: sigsuspend, tcdrain, tcgetsid, tcsendbreak, _NSGetExecutablePath. IPv6 is untested
  (the container has none).
- `realpath` and `_NSGetExecutablePath` were not checked against libSystem.tbd; the other imports were.
- No x86-64 build was made: that the Linux binary is unchanged is not shown.
- Not run: regen-native-pins after these edits, the final gates, preflight, tier-precheck, comparison tests.

## Next step
Run `JOBS=4 bash handoff-macos2/macbuild.sh target/nelisp-macos /tmp/mac.log "$PWD"` (over 10 minutes: use the
background), fix what the link reports, then start target/nelisp-macos with the runner and `--eval`. After that: update
the tests above, commit item 1, finish item 3 with its gate, item 4 (macOS heap image made with the runner, 50 comparison
tests), item 5 (scripts/macho-image-acceptance.sh), Doc 151, final checks.

## Commands that worked
- Layer tests: `bash handoff-macos2/layer-test.sh REGEXP TAG` (has the path /home/user/nelisp; log /tmp/t-TAG.log), then
  `python3 handoff-macos2/layer-diff.py /tmp/t-TAG.log` shows the results that differ.
- Runner: `aarch64-linux-gnu-gcc -O1 -static -pthread -o macho-run test/fixtures/macho-run.c`, then
  `qemu-aarch64-static macho-run PROGRAM ARGS`. Packages: qemu-user-static, gcc-aarch64-linux-gnu.
- Raw numbers in Lisp by file: `python3 handoff-macos2/raw-calls.py`.
- Apple's headers and libSystem.tbd: the ziglang wheel from PyPI (lib/libc/include/any-darwin-any, lib/libc/darwin);
  set NELISP_DARWIN_HEADERS to the former for the fixture test in nelisp-darwin-abi-test.el.

## Traps
- Literals #x10000000..#x10000fff become arena addresses in every unit (Linux SA_RESTART is one); the layer hides them
  with `nelisp-darwin-libsystem--hide-arena-numbers`.
- `make standalone-reader` for macOS overwrites target/nelisp; macbuild.sh sets another output.
- Lisp fast paths guarded by gnu/linux were left alone where they fall back to correct code.
- mknod (133) and pidfd_open (434) are not in the layer; their callers are Linux-only.
- Remove HANDOFF.md and handoff-macos2/ before the lane is merged (AGENTS.md allows no handoff files).
