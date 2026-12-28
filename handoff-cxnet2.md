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
file-batch operation fields were unclear after I guessed the replace keys; patch still needed. The first nowait rowdiff measured status after process-contact, which changed the observed result; corrected the test to capture status first.
Peer metadata: current `nelisp-net--accept` already derives the accepted child name, :remote/:host contact, accept log, and open sentinel text from the peer sockaddr; the new focused row matches GNU. The ERT check passed on GNU (1 test passed, MCU test skipped). The dynamic binary row runner remains blocked by dump bootstrap; focused `anvil-rowdiff` is the verification here. Next: pty primitive bridge design, then SMTP/TLS, then final gates.
