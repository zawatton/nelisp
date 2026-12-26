# cloud/intake1: r189 integration (base lane/cloud-base-r188d, 72049330)

## State
All lanes are merged, plus lane/r188-next up to 75173ca0 (see INTAKE.md).  `check-merges.py`: 16 merges, 0
findings.  On the tip: unsafe-inventory, ns-gate, lisp-byte-compile, emacs-compat, reader-surface-audit,
native-inventory, ns-inventory, tier-precheck and the 12 preflight gates pass.  The final build, rows and ERT
were running when this was written.

## Conflicts
- org2: emacs-stub.el `ding`: org2's removal kept (emacs-cc-census-display-w301 has the GNU-shaped one).
- lib2: files-standalone-buffer.el: file name handlers of lib2 around the newer GNU parity bodies of the base;
  set-file-modes checks MODE before FILENAME as fileio.c does.  prelude `copy-file`: lib2's handler dispatch,
  base's errno text moved into `nelisp--copy-local-file`.
- arm64: standalone-build: both added blocks kept; pin files regenerated; one new unsafe call (arm64 clock).
- macos1: ns-inventory baseline only (both reasons, sum of both raises).
- files2: minibuffer batch read: both sides fixed it, base's kept (writes the prompt to stdout as minibuf.c does).
  prelude `copy-file`: files2's integer OK-IF-ALREADY-EXISTS and PRESERVE-UID-GID inside `nelisp--copy-local-file`.
- gui1: none.
- .mcp.json and tools/ai/cloud-anvil.sh of the lanes dropped.

- robust1: insert-byte, frexp and set-file-modes kept from the branch (closer to editfns.c/floatfns.c/fileio.c).
- langs2: eval-region honours both `load-read-function` and load-history recording.
- native1-s: its coding.c structure, with the branch's no-conversion-multibyte, `auto-save-coding', partial
  reads (cut character) and :stderr pipe delivery.
- net3-s: `buffer-swap-text' of the branch kept (also swaps multibyteness).
- gnutest4: net3-s's make-network-process and gnutls.c replace the lane's stubs; the branch's window
  configuration (point kept) and subprocess environment kept.
- libsweep1: `ding' stays census-display-w301's; `warn' and friends autoload GNU warnings.el.
- gnutest2: eval-buffer, eval-region and keyboard macros combine both; one eager-expansion variable
  (`emacs-load-eager-expansion'); killed buffers replaced on configuration restore; its test runner is
  tools/ai/gnu-test-run-single.py (gnutest4 owns gnu-test-run.py).
- fill2-s: indent-to takes the lane's condition and keeps the memory_full check of robust1.
- display1: one column scan (fill2-s's `files--column-scan') with display1's image and slice case.
- Ledger counts are the measured ones, each with its reason in the baseline file.

## Next step
Compare the final rows with the base rows, fix merge breakages, push.

## Open (not repaired)
- par-files2-backup, -compile, -eshell, -xref: the same output on the files2 lane tip.
- par-org2-export, -schedule-refile: the same output on the org2 lane tip.
