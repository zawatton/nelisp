# cxnet1 handoff

## State
- Comparison cases: 6 GNU goldens, 10 output rows; runtime rows: 4 compared, 3 equal, 0 fixed, 7 of 8 requirements left.
- `par-cxnet1-wait` passed (3/3). Its GNU golden is stable on two runs. `par-network-url` and `par-cxnet1-listen` fail before producing rows because the prebuilt runtime passes `:service t` to an integer-only socket helper.
- A forced dynamic build from current Lisp source is still running in `/tmp/cxnet-build.log` (about 22 minutes). Its latest output reached boot-image composition.
- Source work in progress: `nelisp-http-get-binary` now uses existing GNU URL request helper; request errors are redacted and header CR/LF is rejected. Not committed or runtime-tested yet.
- Bootstrap finds the valgrind wrapper, but `valgrind --version` fails because the `memcheck` tool is missing.

## Tests and specification conflicts
- Added GNU comparison goldens for listener, binary echo (1/256/8 MiB), redirects/status/header/body, 100-request keep-alive and idle close, URL CRLF header behavior, and process waiting/CPU. All six goldens passed `anvil-golden --check`.
- Binary test currently uses plain loopback HTTP; private CA and an Emacs Lisp TLS server remain to be built.
- GNU Emacs 31.1 rejects an interim 100 response with `HTTP responses in class 1xx not supported (100)`, even when a redirect follows. The stated requirement asks for the last response.
- GNU Emacs 31.1 accepts CR/LF injection in `url-request-extra-headers`; its request constructor concatenates the header value. The stated requirement asks for refusal. I will implement the requested refusal despite this observed GNU 31.1 behavior; the interim-response design still needs a transport path that can consume 1xx before GNU URL aborts.
- Async cancellation across DNS/TLS/header/body and resource census, plus 100 MB/1,000-connection performance tests, remain.

## anvil
- Used: defs-index-rebuild, file-read/create/insert/delete/replace, nested-defun-read/replace/parens-check, defs-search/references, file-outline, ert-run-distilled, anvil-golden.
- `anvil-log` is available as a shell command, not an `anvil-call` tool. `ert-run-distilled` under GNU failed before tests because the runtime-only `nelisp-gc` feature is absent; use the NeLisp runtime for package ERT.
- No anvil patches written.

## Next
Finish or diagnose dynamic build. Run the six par rows on the dynamic runtime. Then add TLS server/CA and async cancellation tests, fix one requirement per commit, replace/remove curl helpers, and profile performance.
