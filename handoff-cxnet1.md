# cxnet1 handoff

## State
- Comparison rows: 16 compared, 10 equal, 1 requirement fixed, 7 requirements left.
- Requirement 7 passes in GNU and the dynamic runtime: idle 3 s uses at most 50 ms CPU, process-specific wait leaves the second pipe process output pending, and a general wait drains it.
- Fixed missing `coding-system-p` in the prelude using GNU `coding.c` semantics for nil, common UTF-8/binary systems, and user-defined coding properties. Its 6 row GNU golden matches when the exact definition is loaded with `rt-eval`.
- `nelisp-http-get-binary` has an uncommitted transport change to existing `url-retrieve-synchronously`; request errors are generic and CR/LF header fields are rejected. A loopback ERT was added, but runtime server bind fails with `Operation not permitted` in this route.
- `make standalone-reader-dynamic ... FORCE_REBUILD=1` completed after about 23 minutes. It created `target/nelisp-dynamic` and its cold image. `run-par-dump-rows.py` cannot use `build/nemacs-runtime.dump` (not a packed image); its cold-image workaround lacks `nemacs-runtime-dump-reinit` unless loaded manually. Tests that use GNU URL still stop at missing coding helpers after loading URL source.
- Valgrind is on PATH, but `valgrind --version` fails because the `memcheck` tool is unavailable.

## Tests and conflicts
- Six loopback GNU goldens checked stable: listener, binary POST echo for 1/256/8 MiB, redirect/status/headers/body, 100-request keep-alive plus idle close, CRLF header behavior, and process wait.
- Binary test is plain HTTP; private CA and an Emacs Lisp TLS server are outstanding.
- GNU Emacs 31.1 rejects interim 100 responses even if a later redirect follows (`HTTP responses in class 1xx not supported (100)`). The requirement asks for the last response.
- GNU Emacs 31.1 accepts CR/LF injection in `url-request-extra-headers`; its constructor concatenates values. The requirement asks to refuse it. Decision: enforce the explicit rejection and redacted errors despite this observed GNU mismatch. A custom response path is still needed for 100 handling.
- Async cancel at DNS/TLS/headers/body with resource census, and performance tests (100 MB TLS, 1,000 connections), remain.

## anvil
- Used: defs-index-rebuild, file-read/create/insert/append/replace/delete, nested-defun-read/replace/parens-check, defs-search/references, file-outline, ert-run-distilled, anvil-golden.
- `anvil-log` is a shell command, not an `anvil-call` tool. `ert-run-distilled` under GNU cannot load runtime-only `nelisp-gc`. The row runner fails with the stale/invalid `build/nemacs-runtime.dump`; direct runtime loading works for simple rows. No anvil patch written.
- Attempt to fetch `origin/lane/cloud-base-r192` failed because the remote branch was unavailable; `tier-precheck` passes against fetched `origin/lane/cloud-base-r188d`.

## Next
Commit/push the coding predicate row. Then make the HTTP transport changes testable through the intended runtime, remove curl-only code/tests, build TLS/async coverage, and continue fixes one requirement per commit.
