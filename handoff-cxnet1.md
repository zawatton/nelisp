# cxnet1 handoff

## State
- Rows compared: 0; equal: 0; fixed: 0; left: 8 numbered requirements.
- No implementation or comparison-test commit has been made on `cloud/cxnet1`.
- Setup from `origin/lane/cloud-base-r188d` completed. `valgrind` resolves on PATH, but bootstrap reports its `memcheck` tool cannot start.

## Failed attempts
- Item 1 test draft: a Lisp loopback POST echo test for 1, 256, and 8,388,608 bytes failed twice under GNU Emacs: response handling hung or returned nil. Draft removed; no golden recorded. Minimal cause found in first version: body framing compared bytes after `Content-Length` header text instead of bytes after header terminator. Second version still hung, so move on and rebuild the test using `test/par-network-url.el`'s known-good per-process filter pattern.

## anvil
- Used: defs-index-rebuild, file-read, file-create, nested-defun-read, nested-defun-replace, file-replace-string, defs-search, file-outline.
- Failed/misled: nested-defun-list requires both `file` and exact `name`; nested-defun-replace argument is `new_form`; anvil-call `@FILE` only works after the file exists. The drafted binary test server did not interoperate with GNU URL.
- Patches written: none.

## Next
Create a binary echo fixture by adapting the established per-process filter in `test/par-network-url.el`, get two clean GNU runs and golden, then test the runtime. Continue requirements 1–7 before transport fixes; then profile requirement 8.
