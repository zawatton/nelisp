# cloud/cxanvil3 handoff

Status is for the original seven anvil development-tool items.

- Compared: 7 requested items checked against the anvil implementation.
- Equal: 0 runtime comparison rows run in this work.
- Fixed: 7 items (nested paren locations; asynchronous index rebuild; quoted-definition marks; definition winner query; ERT tree compare; log context/status; hang sampler).
- Left: 0 numbered anvil items.
- Item 1: anvil ERT 66/66 passed; call-list 49/49 passed.
- Item 2: anvil defs ERT 45 passed, 11 skipped; call-list 49/49 passed.
- Item 3: anvil defs ERT 46 passed, 11 skipped; call-list 49/49 passed.
- Item 4: anvil defs ERT 47 passed, 11 skipped; call-list 50/50 passed.
- Item 5: comparison fixture passed; verifies state-only output, first failure condition, 13 omitted tests, and under 2,000 characters. Call-list 50/50 passed.
- Item 6: log fixture passed for two-line context, kind-independent diagnostics, and stale activity; call-list 50/50 passed.
- Item 7: three-sample gdb/proc fixture passed with common symbol frames; call-list 50/50 passed.
- Next: final nelisp checks and push the last patch artifact.
