# cxnet1 handoff

## State
- Counts: 16 compared, 9 equal, 1 requirement fixed (7), 7 requirements left. Seven GNU goldens were checked; the wait row was also compared with the dynamic runtime.
- Commits pushed include wait pipe mode (`fee3b5281`), loopback rows (`b0b136fc4`), wait timing (`8a08e12e0`), HTTP transport (`7ff10a167`), and definition-gate repair (`fbf550c47`). The coding predicate row and prelude addition were removed because they added a third definition and made `ns-gate` fail; adding a new definition outside the owner was rejected.
- Committed HTTP URL transport (`7ff10a167`) removes curl, uses `url-retrieve-synchronously`, rejects CR/LF request fields, and emits generic errors. Response parsing now prefers GNU URL's `url-http-response-status` buffer-local status and falls back to the status line. Package ERT is 46 total, 44 passed, 2 skipped, 0 failed. A mocked transport check preserves an 8 MiB unibyte POST exactly; a binary response check covers every byte value. A redaction ERT verifies transport errors disclose neither Authorization/Cookie names nor a secret in the URL.
- Dynamic build completed after about 23 minutes. The comparison runner cannot use existing `build/nemacs-runtime.dump`; cold-image workaround needs manual reinit. Loading GNU URL source into runtime encounters missing coding helpers. Valgrind `callgrind` works despite missing default memcheck.

## Tests and conflicts
- GNU goldens cover listener, binary POST echoes at 1/256/8 MiB, redirect/status/headers/body, 100-request keep-alive plus idle close, CRLF behavior, and process wait.
- Binary coverage is currently plain HTTP; private CA and Emacs Lisp TLS server are outstanding.
- GNU Emacs 31.1 rejects interim 100 responses even before a later response. This conflicts with requested last-response behavior. GNU accepts CR/LF injection in `url-request-extra-headers`, which conflicts with requested refusal. Decision: honor explicit security refusal and redacted errors; custom handling for 100 remains unresolved.
- New TLS row `par-cxnet1-tls` generates a private CA plus a wrong-host leaf, an expired leaf, and a separate unknown CA under a private temp directory. With `gnutls-verify-error` set, GNU reports accepted, hostname mismatch, certificate verification code 402 (expired), and code 42 (unknown CA). Its golden was checked from `/tmp` under C.UTF-8/UTC. The runtime row is still blocked: its output is four `wrong-type-argument symbol integer` errors; runtime fixture start left the port list empty.
- Async cancel/resource census and performance tests (100 MB TLS, 1,000 connections) remain. Requirement 7 CPU test is 3 seconds and within 50 ms; JUST-THIS-ONE uses pipes.
- Speed probe: GNU Emacs received 100 MB over the existing local TLS fixture in 4.639 s. The runtime probe failed before transfer (`wrong-type-argument stringp` while fixture startup invoked `call-process`); 1,000 short connections and the GNU/runtime ratio are not measured. The fixture is Python, so it cannot satisfy the required Lisp-server proof.
- GNU 31.1 `gnutls-boot` documents that only client mode is supported; its tests start `gnutls-serv` externally. A private-CA TLS test with an Emacs Lisp TLS server therefore needs either server-side GnuTLS support or permission to use an external test server. The test requirement currently rules out the available GNU test approach.
- The HTTP package currently offers synchronous requests only. Full item 4 needs a public async callback/handle and cancellation contract (including DNS and TLS-handshake cancellation) before that implementation can be completed without guessing the API.

## anvil
- Used: defs-index-rebuild, file-read/create/insert/append/replace/delete, nested-defun-read/replace/parens-check, defs-search/references, file-outline, ert-run-distilled, anvil-golden, anvil-rowdiff.
- `anvil-log` is a shell command. ERT under GNU cannot load runtime-only `nelisp-gc`; row runner rejects stale/invalid `build/nemacs-runtime.dump`. No anvil patch written; no recurring missing feature identified yet.
- First required gates found divergent `coding-system-p` and `nelisp-http-get` definitions. Restoring the pre-edit `nelisp-http-get` form and removing the new prelude predicate cleared `ns-gate`; `ns-inventory` passes with stale collision pins noted as safe to drop. All seven required gates passed on the final tree. `preflight.sh` completed and wrote its per-gate logs under `target/preflight`.
- A first runtime benchmark attempt through `rt-eval.sh` misled by failing at fixture startup, before making any request. Callgrind itself successfully ran a minimal Emacs probe.
- `file-append` wrote literal backslash-n sequences in the appended Lisp test due shell escaping; detected by nested definition lookup and repaired with a literal patch. `defs-index-rebuild` first rejected a JSON-array path argument; comma-separated absolute paths worked.
- Fetching `origin/lane/cloud-base-r192` failed because the ref is unavailable; tier-precheck passes against `origin/lane/cloud-base-r188d`.

## Next
Next item is the async 200-request cancellation/resource census. The coordinator decided on local external TLS servers and `delete-process` cancellation; proceed with those contracts, then repair runtime fixture startup and speed. The TLS row already uses the permitted local Python SSL fixture. Request/status tests use mock transport; loopback HTTP tests remain plain HTTP.
