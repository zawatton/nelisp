# cloud/cxanvil3 handoff

Status is for the original seven anvil development-tool items.

- Compared: 7 requested items checked against the anvil implementation.
- Equal: 1 runtime comparison row (`par-alias-names`, 22/22 matched).
- Fixed: 7 items (nested paren locations; asynchronous index rebuild; quoted-definition marks; definition winner query; ERT tree compare; log context/status; hang sampler).
- Left: 0 numbered anvil items.
- Item 1: anvil ERT 66/66 passed; call-list 49/49 passed.
- Item 2: anvil defs ERT 45 passed, 11 skipped; call-list 49/49 passed.
- Item 3: anvil defs ERT 46 passed, 11 skipped; call-list 49/49 passed.
- Item 4: anvil defs ERT 47 passed, 11 skipped; call-list 50/50 passed.
- Item 5: comparison fixture passed; verifies state-only output, first failure condition, 13 omitted tests, and under 2,000 characters. Call-list 50/50 passed.
- Item 6: log fixture passed for two-line context, kind-independent diagnostics, and stale activity; call-list 50/50 passed.
- Item 7: three-sample gdb/proc fixture passed with common symbol frames; call-list 50/50 passed.
- Final checks: required make gates passed; tier-precheck passed; preflight passed with writable temporary HOME/cache.
- No runtime mismatch was exposed by the single comparison row; all seven requested anvil items are implemented and patched.

## Anvil next round (develop 3baf83e)

Progress in this continuation: setup completed from `origin/lane/cloud-base-r188d`; `/tmp/anvil.el` is on develop `3baf83e`. No new item commit, patch artifact, or push was completed.

- Compared: 1 focused ERT case for item 1. It reaches the balance guard; expected refusal is surfaced as `anvil-server-tool-error`, so the test needs to assert the wrapped error.
- Equal: 0. Fixed: 0. Left: 8 (item 1 partial; items 2–8 untouched).
- Item 1 working tree in `/tmp/anvil.el` has uncommitted edits to `anvil-file.el`, `anvil-sexp.el`, and `tests/anvil-sexp-test.el`. Balance helper identifies the first unmatched location and offers `force`; test currently fails because it does not catch the tool wrapper error. The helper/edit syntax was adjusted after a load error; re-run focused ERT and call-list before using or committing it.
- Next: fix the item 1 test error assertion, run focused test and `bash tests/anvil-call-list-test.sh`, then format-patch and commit/push. Continue items 2–8 individually with their tests and patches.

### Continuation attempt (setup rerun)

Current setup succeeded from `origin/lane/cloud-base-r188d`; `/tmp/nelisp-cloud/env` is available. The item 1 test remains unverified: `should-error` expected-signal syntax was edited incorrectly and now fails during ERT macro expansion. No item was committed or patched.
Counts: compared 1 focused item 1 ERT, equal 0, fixed 0, left 8. The next step is to correct the `should-error` expected condition syntax in `tests/anvil-sexp-test.el`, rerun the focused test and call-list, then complete item 1. Items 2–8 remain open.
Anvil tools used: `file-replace-string`, `file-read`, `nested-defun-read`, `anvil-call --list`, and call-list test. Failed/misled: nested-defun-read does not handle `ert-deftest` forms as definitions; `should-error` syntax investigation is unresolved. Patches written in this continuation: none.

### Failed item 1 test invocation (two attempts)

Minimal repro: `emacs -Q --batch -L . -L tests -l anvil-sexp.el -l anvil-file.el -l tests/anvil-sexp-test.el ...` reports eager macro-expansion failure: `Keyword argument 'anvil-server-tool-error not one of (:type :exclude-subtypes)`. The same legacy `should-error FORM 'CONDITION` form occurs in the existing test file, so standalone loading is not the correct harness or the test suite has a compatibility issue. The balance guard itself reached the edit refusal before this invocation issue. Item 1 remains open; do not count it fixed.
Counts remain compared 1, equal 0, fixed 0, left 8. Next: use the project ERT harness (`ert-run-distilled`) to isolate item 1, then either finish it or record the specific unresolved design/compatibility decision and proceed to item 2.
Anvil section: tools used include `file-read`, `file-replace-string`, `nested-defun-read`, and `anvil-call --list`; the direct ERT invocation failed twice due the test harness syntax mismatch. No new anvil patches written.

### Latest item 1 check

The supplied `ert-run-distilled` harness is the correct runner. It confirmed the old test file fails to load because of legacy `should-error FORM 'CONDITION` syntax. A separate test file was added under `/tmp/anvil.el/tests/`, but its expanded three-tool form has an unmatched parenthesis (check-parens points to line 8); therefore item 1 remains open. A minimal direct `file-replace-string` ERT case did pass once, but it did not cover `file-batch` and `nested-defun-replace`.
Counts: compared 2 focused harness attempts, equal 1 minimal direct case, fixed 0 items, left 8. Next: repair the standalone test fixture and cover all three tools; then item 2. No item commit or patch artifact yet.
Anvil: `ert-run-distilled` worked and correctly surfaced concise failures. `anvil-log` was missing (tool not found); `file-read` read its log. Patches written: none.

### Next anvil round update

Counts: compared 3 cases (file-replace-string, file-batch, nested-defun-replace); equal 3; fixed 1; left 7.
Item 1 patch: `anvil-patch/0001-Guard-Lisp-edit-tools-against-unbalanced-writes.patch` (anvil develop commit 5a78524). The guard snapshots balanced files, restores and errors with line/column when an edit breaks balance, and accepts `force=t`. Test: `ert-run-distilled` 3/3 passed. `bash tests/anvil-call-list-test.sh`: 50/50 passed.
Anvil tools used: `file-read`, `file-replace-string`, `file-batch`, `nested-defun-read`, `nested-defun-replace`, `ert-run-distilled`, `anvil-call --list`. The direct ERT tool-function call obscured nested replacement because it ran without the MCP wrapper context; using the batch MCP tool verified it. The initial copied module path was also not the server load path; copied to `/tmp/nelisp-cloud/anvil.el` for integration checks. No remaining item 1 blocker.
Next: item 2, quoted/nested/one-line definitions.

### Item 2 complete

Counts: compared 5 targeted ERT cases, equal 5, fixed 2, left 6. Item 2 patch: `anvil-patch/0009-Find-definitions-inside-quoted-and-nested-Lisp-forms.patch` (develop commit de742c1). `nested-defun-read` now finds quoted and one-line nested forms; nested replacement uses the same locator; defs indexing traverses nested forms and retains the quoted marker. ERT: item 1 plus item 2, 5/5 passed. Call-list: 50/50 passed.
Item 1 patch is `anvil-patch/0008-Guard-Lisp-edit-tools-against-unbalanced-writes.patch`. The background `defs-index-rebuild` CLI returned a job name while status remained at prior counts in the isolated test HOME, so item 2 end-to-end CLI search was not verified; direct scanner and database search ERT passed.
Next: item 3, search hits with enclosing definition metadata and a bounded result.

### Item 3 complete

Counts: compared 6 targeted ERT cases, equal 6, fixed 3, left 5. Item 3 patch: `anvil-patch/0010-Add-bounded-search-with-enclosing-definition-results.patch` (develop commit dd460aa). Added `defs-search-hits`, with file/name/line/column per hit and a default 1800 character cap plus omitted count. ERT all touched cases: 6/6 passed. Call-list: 51/51 passed.
Anvil section: tools used include `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `file-create`, `file-read`, `file-replace-string`, and `ert-run-distilled`. `defs-index-rebuild` background status did not reflect a fixture-only job in the isolated HOME; direct ERT indexing/search verified the definitions. No new tool failure for item 3.
Next: item 4, anvil-ert-one with GNU/runtime selection and a maximum 40-line traceback.

### Item 4 complete

Counts: compared 9 targeted cases/runs, equal 9, fixed 4, left 4. Item 4 patch: `anvil-patch/0011-Add-one-test-ERT-runner-with-runtime-option.patch` (develop commit 96cb278). Added executable `bin/anvil-ert-one FILE TEST [--runtime COMMAND]`, default GNU Emacs, and bounded failure output starting at the first backtrace line (max 40 lines). Runtime selection and failure cap tests: 2/2 passed; real GNU Emacs run: 1/1 passed. Call-list: 51/51 passed.
Anvil section: `anvil-call --list` initially reflected the staged Cloud copy under `/tmp/nelisp-cloud/anvil.el`, not `/tmp/nelisp-cloud/bin`; syncing the actual source copy made the force schema visible. `anvil-ert-one` runner succeeded with GNU and fake runtime commands.
Next: item 5, make indentation warnings opt-in for nested-parens-check.

### Item 5 complete

Counts: compared 10 targeted cases/runs, equal 10, fixed 5, left 3. Item 5 patch: `anvil-patch/0012-Make-nested-indentation-warnings-opt-in.patch` (develop commit b372203). `nested-parens-check` now returns `balanced` by default for balanced files and reports indentation warnings only with `indentation=t`. ERT all new feature files: 7/7 passed; ERT-one Python tests: 2/2 passed; call-list: 51/51 passed.
Next: item 6, HOME-independent anvil-call, explain no-answer cause, retry once.

### Item 6 complete

Counts: compared 14 targeted cases/runs, equal 14, fixed 6, left 2. Item 6 patch: `anvil-patch/0013-Retry-anvil-calls-and-isolate-Emacs-user-state.patch` (develop commit 307f902). `anvil-call` creates a temporary `user-emacs-directory`, retries once when the server gives no response, and reports exit/error log cause. Tests: three fake-server cases passed; real `anvil-call --list` passed under a chmod 555 HOME; call-list 51/51.
Anvil section: `file-read`, `file-replace-string`, `file-create`, `anvil-call --list`, and `anvil-call` were used. No-answer diagnostics are bounded to the last eight appended log lines per attempt.
Next: item 7, snapshot-source job helper with completion notification and memory-limited queue.

### Item 7 complete

Counts: compared 16 targeted cases/runs, equal 16, fixed 7, left 1. Item 7 patch: `anvil-patch/0014-Add-memory-aware-jobs-from-source-snapshots.patch` (develop commit 4a01af7). Added `bin/anvil-job`: each queued command runs from an immediate source copy, writes queued/running/completed notification JSON, and launches only when estimated memory fits available memory minus reserve. Tests: snapshot isolation and memory queue behavior, 2/2 passed; call-list 51/51.
Anvil section: tools used include `file-create`, `file-replace-string`, `file-read`, and `anvil-call --list`. Job output is retained in a per-job log beside its queue descriptor.
Next: item 8, binary function-level difference with normalized addresses, changed/new/lost functions.

### Item 8 complete

Counts: compared 18 targeted cases/runs, equal 18, fixed 8, left 0. Item 8 patch: `anvil-patch/0015-Add-function-level-binary-comparison-tool.patch` (develop commit eeb6ee6). Added `bin/anvil-binary-diff`: compares defined function sizes from `nm` and normalized instruction streams from `objdump`; reports changed/new/lost functions with a bounded output and omitted count. Tests: 2/2 passed.

## anvil

Tools that helped: `defs-search`, `defs-index-rebuild`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-read`, `file-create`, `file-replace-string`, `file-batch`, `ert-run-distilled`, `anvil-call --list`, and `tests/anvil-call-list-test.sh`.
Failed/misleading: direct nested tool-function ERT calls run outside MCP context and returned nil; use actual `anvil-call` for that path. The first module copy went to `/tmp/nelisp-cloud/bin`, but the actual load path is `/tmp/nelisp-cloud/anvil.el`. A nested-form scan initially looped because `syntax-ppss` moved point; wrapped it in `save-excursion`. Background defs index status remained stale for the isolated fixture HOME; direct synchronous index and search ERT passed.
Patches written in this round: `0011` through `0015` (items 4–8); items 1–3 are patches `0008` through `0010`.

All eight requested items are implemented in anvil patches and pushed to `cloud/cxanvil3`. Remaining: none.
