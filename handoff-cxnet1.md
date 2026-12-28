# cxnet1 handoff

## State
- 16 numbered comparison cases have GNU goldens; six were checked on GNU and the wait row was also compared with the dynamic runtime. Requirements 1–6 and 8 are not established; 7 is established for idle CPU and JUST-THIS-ONE process selection.
- Commits pushed: wait comparison pipe mode (`fee3b5281`), loopback rows (`b0b136fc4`), wait timing (`8a08e12e0`), and initial handoff (`ec7deb396`). Coding predicate fix `7a4ebec05` is local; a later push succeeded for `fee3b5281` after credential failures.
- Fixed missing `coding-system-p` in the prelude using GNU `coding.c` semantics for nil, common UTF-8/binary systems, and user-defined coding properties. Its 6-row GNU golden matches when the definition is loaded with `rt-eval`.
- Committed HTTP URL transport (`7ff10a167`) removes curl, uses `url-retrieve-synchronously`, rejects CR/LF request fields, and emits generic errors. Response parsing now prefers GNU URL's `url-http-response-status` buffer-local status and falls back to the status line. Package ERT is 46 total, 44 passed, 2 skipped, 0 failed. A mocked transport check preserves an 8 MiB unibyte POST exactly; a binary response check covers every byte value. A redaction ERT verifies transport errors disclose neither Authorization/Cookie names nor a secret in the URL.
- Dynamic build completed after about 23 minutes. The comparison runner cannot use existing `build/nemacs-runtime.dump`; cold-image workaround needs manual reinit. Loading GNU URL source into runtime encounters missing coding helpers. Valgrind is present but lacks `memcheck`.

## Tests and conflicts
- GNU goldens cover listener, binary POST echoes at 1/256/8 MiB, redirect/status/headers/body, 100-request keep-alive plus idle close, CRLF behavior, and process wait.
- Binary coverage is currently plain HTTP; private CA and Emacs Lisp TLS server are outstanding.
- GNU Emacs 31.1 rejects interim 100 responses even before a later response. This conflicts with requested last-response behavior. GNU accepts CR/LF injection in `url-request-extra-headers`, which conflicts with requested refusal. Decision: honor explicit security refusal and redacted errors; custom handling for 100 remains unresolved.
- Async cancel/resource census and performance tests (100 MB TLS, 1,000 connections) remain. Requirement 7 CPU test is 3 seconds and within 50 ms; JUST-THIS-ONE uses pipes.

## anvil
- Used: defs-index-rebuild, file-read/create/insert/append/replace/delete, nested-defun-read/replace/parens-check, defs-search/references, file-outline, ert-run-distilled, anvil-golden, anvil-rowdiff.
- `anvil-log` is a shell command. ERT under GNU cannot load runtime-only `nelisp-gc`; row runner rejects stale/invalid `build/nemacs-runtime.dump`. No anvil patch written; no recurring missing feature identified yet.
- Fetching `origin/lane/cloud-base-r192` failed because the ref is unavailable; tier-precheck passes against `origin/lane/cloud-base-r188d`.

## Next
TLS/private-CA, async cancellation/census, and speed remain. The request and status tests use mock transport; loopback tests are only plain HTTP. Keep push and preflight constraints in view.
