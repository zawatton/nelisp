# cxnet2 handoff

## Progress
- Comparison rows run: 3 (`par-cxnet2-call-process-directory-program`, `par-network-connect`, `par-net3-sockets`).
- Equal rows: 1 (`par-cxnet2-call-process-directory-program`, 4/4 cases).
- Fixed entries: 1 (`call-process-directory-program`, commit ee1bf870a).
- Open requested entries: 3 (`network-process-nowait-and-names`, `GNU-NETWORK-PEER-METADATA`, `pty-process-tty-name`).
- Current parity baseline: network-connect 32/107 rows; net3-sockets 22/22 rows; both differ; net3-sockets first differs in missing subfeatures.

## Failed network runtime attempts
Small case: create an IPv4 server on :service t, get its port, then create a client with :nowait t and inspect process-status.
1. Loading current nelisp-process-adapter.el into prebuilt target failed with (void-function nelisp--errno-text).
2. Loading current nelisp-stdlib-prelude.el first failed with (void-variable old) during buffer initialization.
The base adapter includes asynchronous connect setup in nelisp-net--open-socket; continue by isolating/loading only the changed definitions or fixing the missing runtime dependency. Do not infer behavior from this prebuilt binary.

## Anvil
Tools used: defs-index-rebuild, defs-search, nested-defun-list, nested-defun-read, file-read, file-create, file-delete-lines, file-replace-string, anvil-golden.
file-batch was misleading in practice: I guessed its replace operation keys and got replace not found; its schema should expose operation fields. No patch written yet.
Pty failures (two attempts): after loading the PTY spawn definition, make-process returned nil from process-tty-name; directly calling the spawn primitive showed `:tty-name` is set but the active primitive still returns nil. The source Lisp fallback is guarded by fboundp. Continue with the primitive bridge design before removing this entry. Next afterward: peer metadata, then SMTP/TLS and final gates.
