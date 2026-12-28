# cxnet2 handoff

## Progress
- Comparison rows run: 5 (`par-cxnet2-call-process-directory-program`, `par-network-connect`, `par-net3-sockets`, `par-cxnet2-network-process-nowait-and-names`, `par-cxnet2-GNU-NETWORK-PEER-METADATA`).
- Equal focused rows: 3 (call-process 4/4; nowait 4/4; peer metadata 7/7).
- Cleared entries: 3 (`call-process-directory-program`, `network-process-nowait-and-names`, `GNU-NETWORK-PEER-METADATA`).
- Open requested entries: 1 (`pty-process-tty-name`).
- The prebuilt `target/nelisp` remains older: network-connect 32/107 rows, net3-sockets 22/22 rows; first net3-sockets mismatch is missing subfeatures. After a 20-minute dynamic build, the focused nowait rowdiff was 4/4 equal.

## Failed network runtime attempts
Small case: create an IPv4 server on :service t, get its port, then create a client with :nowait t and inspect process-status.
1. Loading current nelisp-process-adapter.el into prebuilt target failed with (void-function nelisp--errno-text).
2. Loading current nelisp-stdlib-prelude.el first failed with (void-variable old) during buffer initialization.
The dynamic build contains the current adapter implementation. The focused nowait test matches GNU after capturing status before reading :remote. The row runner cannot consume the dynamic cold image: old build/nemacs-runtime.dump is rejected, and a dump baked from the dynamic binary fails because build/nemacs-bootstrap.el is absent. make build-nelisp-bootstrap failed with eager macro expansion (void-function nelisp--gb-edit).

## Anvil
Tools used: defs-index-rebuild, defs-search, nested-defun-list, nested-defun-read, file-read, file-create, file-delete-lines, file-replace-string, anvil-golden, anvil-rowdiff.
Anvil's file-batch schema only described operations as a generic JSON string and omitted per-operation fields. Patch `anvil-patch/0001-file-batch-operation-fields.patch` documents them and adds a test; Anvil ERT passed 71/71. My initial `replace not found` was also an exact source-string mismatch, not bad operation keys. The first nowait rowdiff read status after process-contact; corrected the test to capture status first.
Peer metadata: current `nelisp-net--accept` already derives the accepted child name, :remote/:host contact, accept log, and open sentinel text from the peer sockaddr; the new focused row matches GNU. The ERT check passed on GNU (1 test passed, MCU test skipped). The dynamic binary row runner remains blocked by dump bootstrap; focused `anvil-rowdiff` is the verification here. The pty entry has a source cause and proposed primitive-bridge design in known-defects.md. Its accessor remains unverified. The SMTP/TLS test is not implemented: GNU `src/gnutls.c` initializes GnuTLS with `GNUTLS_CLIENT` and exposes no server mode; this environment has no gnutls-serv/stunnel/socat, and OpenSSL s_server has no SMTP STARTTLS mode. A design decision is needed: add a server-side TLS test capability or allow an external TLS helper while the SMTP command server stays in Emacs Lisp. No Internet-based workaround is acceptable.

Push note: git push lost credentials after the setup env changed HOME; the Anvil patch commit was written with GitHub Git Data API, and local branch was reset to that remote head.


## Final checks
- PASS: unsafe-inventory, ns-gate, lisp-byte-compile, emacs-compat, reader-surface-audit, native-inventory, ns-inventory.
- PASS: tools/ai/preflight.sh.
- PASS: tier-precheck against origin/lane/cloud-base-r192 (no findings).
- GNU ERT for nelisp-divergence-ledger-test: 1 passed, 1 MCU-profile test skipped.
- Current setup script's Valgrind startup still reports missing memcheck.

## Remaining design decisions
- pty-process-tty-name remains documented with cause and primitive-bridge design in known-defects.md; dynamic runtime confirms the primitive returns nil although spawn metadata contains :tty-name.
- SMTP/STARTTLS/AUTH test remains unimplemented. GNU Emacs 31.1's gnutls-boot hardcodes GNUTLS_CLIENT and has no server role; available OpenSSL server lacks SMTP STARTTLS. Decide whether to add a server-side TLS test capability or allow a test-only external TLS helper with SMTP behavior controlled by Emacs Lisp.
