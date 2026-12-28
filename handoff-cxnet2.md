# cxnet2 handoff

## Progress
- Comparison rows run: 4 (`par-cxnet2-call-process-directory-program`, `par-network-connect`, `par-net3-sockets`, `par-cxnet2-network-process-nowait-and-names`).
- Equal rows: 2 (the cxnet2 call-process and nowait tests; both 4/4 cases).
- Cleared entries: 2 (`call-process-directory-program`, `network-process-nowait-and-names`).
- Open requested entries: 2 (`GNU-NETWORK-PEER-METADATA`, `pty-process-tty-name`).
- The prebuilt `target/nelisp` remains older: network-connect 32/107 rows, net3-sockets 22/22 rows; first net3-sockets mismatch is missing subfeatures. After a 20-minute dynamic build, the focused nowait rowdiff was 4/4 equal.

## Failed network runtime attempts
Small case: create an IPv4 server on :service t, get its port, then create a client with :nowait t and inspect process-status.
1. Loading current nelisp-process-adapter.el into prebuilt target failed with (void-function nelisp--errno-text).
2. Loading current nelisp-stdlib-prelude.el first failed with (void-variable old) during buffer initialization.
The dynamic build contains the current adapter implementation. The focused nowait test matches GNU after capturing status before reading :remote. The row runner cannot consume the dynamic cold image: old build/nemacs-runtime.dump is rejected, and a dump baked from the dynamic binary fails because build/nemacs-bootstrap.el is absent. make build-nelisp-bootstrap failed with eager macro expansion (void-function nelisp--gb-edit).

## Anvil
Tools used: defs-index-rebuild, defs-search, nested-defun-list, nested-defun-read, file-read, file-create, file-delete-lines, file-replace-string, anvil-golden, anvil-rowdiff.
file-batch operation fields were unclear after I guessed the replace keys; patch still needed. The first nowait rowdiff measured status after process-contact, which changed the observed result; corrected the test to capture status first.
Pty failures (two attempts): after loading the PTY spawn definition, make-process returned nil from process-tty-name; direct spawn stored :tty-name but the active primitive still returned nil. The defect note now records the primitive bridge design. Dynamic build completed; next test accepted-peer metadata, then SMTP/TLS, then final gates.
