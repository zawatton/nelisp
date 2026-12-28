# cxnet1 handoff

## State
- 15 numbered comparison cases have GNU goldens; six were checked on GNU and the wait row was also compared with the dynamic runtime. Requirement 7 is established for idle CPU and JUST-THIS-ONE process selection; requirements 1–6 and 8 are not established.
- Commits pushed include wait pipe mode (`fee3b5281`), loopback rows (`b0b136fc4`), wait timing (`8a08e12e0`), and HTTP transport (`7ff10a167`). The coding predicate row and prelude addition are being removed because they added a third definition and made `ns-gate` fail; adding a new definition outside the owner was rejected.
- Committed HTTP URL transport (`7ff10a167`) removes curl, uses `url-retrieve-synchronously`, rejects CR/LF request fields, and emits generic errors. Response parsing now prefers GNU URL's `url-http-response-status` buffer-local status and falls back to the status line. Package ERT is 46 total, 44 passed, 2 skipped, 0 failed. A mocked transport check preserves an 8 MiB unibyte POST exactly; a binary response check covers every byte value. A redaction ERT verifies transport errors disclose neither Authorization/Cookie names nor a secret in the URL.
- Dynamic build completed after about 23 minutes. The comparison runner cannot use existing `build/nemacs-runtime.dump`; cold-image workaround needs manual reinit. Loading GNU URL source into runtime encounters missing coding helpers. Valgrind `callgrind` works despite missing default memcheck; no required HTTP profile has been run.

## Tests and conflicts
- GNU goldens cover listener, binary POST echoes at 1/256/8 MiB, redirect/status/headers/body, 100-request keep-alive plus idle close, CRLF behavior, and process wait.
- Binary coverage is currently plain HTTP; private CA and Emacs Lisp TLS server are outstanding.
- GNU Emacs 31.1 rejects interim 100 responses even before a later response. This conflicts with requested last-response behavior. GNU accepts CR/LF injection in `url-request-extra-headers`, which conflicts with requested refusal. Decision: honor explicit security refusal and redacted errors; custom handling for 100 remains unresolved.
- Async cancel/resource census and performance tests (100 MB TLS, 1,000 connections) remain. Requirement 7 CPU test is 3 seconds and within 50 ms; JUST-THIS-ONE uses pipes.

## anvil
- Used: defs-index-rebuild, file-read/create/insert/append/replace/delete, nested-defun-read/replace/parens-check, defs-search/references, file-outline, ert-run-distilled, anvil-golden, anvil-rowdiff.
- `anvil-log` is a shell command. ERT under GNU cannot load runtime-only `nelisp-gc`; row runner rejects stale/invalid `build/nemacs-runtime.dump`. No anvil patch written; no recurring missing feature identified yet.
- First required gates found divergent `coding-system-p` and `nelisp-http-get` definitions. Restoring the pre-edit `nelisp-http-get` form and removing the new prelude predicate cleared `ns-gate`; `ns-inventory` passes with stale collision pins noted as safe to drop. The other five required gates passed.
- Fetching `origin/lane/cloud-base-r192` failed because the ref is unavailable; tier-precheck passes against `origin/lane/cloud-base-r188d`.

## Next
Commit the gate repair. TLS/private-CA, async cancellation/census, and speed remain. Request and status tests use mock transport; loopback tests are only plain HTTP. GNU URL source loading on the cold runtime remains blocked by missing runtime coding helpers. Keep push and preflight constraints in view.
