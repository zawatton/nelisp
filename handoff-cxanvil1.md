# cxanvil1 handoff

## Status

- Compared: 725 (the 720-row census plus five focused rows).
- Equal: 683; fixed: `par-watcher-set` (one census row, three mismatch causes), focused `par-watcher-makunbound` (1/1), focused `par-last-coding-used` (1/1), focused `par-codec-dos` (1/1), and focused `par-hash-contains` (1/1).
- Left: 42 divergent comparisons: 41 census rows plus focused `par-insert-char-invalid-zero` in the rebuilt default runtime.
- Incomplete: 25; no summary: 24.

## Findings and decisions

The largest group is still `par-watcher-safe`: 388 mismatches in that row use a builtin name symbol in `wrong-number-of-arguments` data where GNU prints the original subr object. GNU `src/eval.c` signals with `original_fun`. The error originates in the Rust builtin apply bridge before Lisp wrapper code runs. Correcting it requires preserving the function object at dispatch or normalizing condition data; this requires a runtime design decision because the task rules prohibit Rust edits.

`par-hash-contains` isolates the Emacs 31.1 `hash-table-contains-p` contract: a key whose value is nil is present, and an absent key is not. GNU defines it in `lisp/subr.el` as a `gethash` lookup with a unique sentinel. Added the equivalent documented helper to `lisp/nelisp-stdlib-hash.el`; GNU and a runtime with that definition loaded match (1/1), while the pre-fix runtime signals void-function. Loading the entire hash source after runtime initialization is not a valid harness because its fallback `gethash` replaces native hash handling and fails on internal hash records; focused validation therefore loads only the new definition. The definition is in the standard hash owner for the normal source/build path.

The next small string mismatch is in `par-pt1-str`'s default ellipsis. GNU's `lisp/international/mule-util.el` asks `char-displayable-p` and gets `unicode` for U+2026 in batch; the runtime gets nil, so it emits `...`. Loading the GNU implementation of `truncate-string-to-width` from the current Lisp owner does not change the output because the mismatch is in frame character-displayability, not truncation. This needs a frame/display backend design decision before changing runtime behavior. Minimal expression: `(list (char-displayable-p ?…) (truncate-string-to-width "abcdefgh" 3 nil nil t))`.

The `anvil-call file-batch` tool rejected append operations twice with `wrong-type-argument char-or-string-p nil`; the test fixture was created using shell redirection after those failures. `nested-defun-replace` successfully applied the Lisp owner change. The temporary GNU truncation port was reverted after a loaded-source comparison confirmed the row stayed at 16 differences.

`par-insert-char-invalid-zero` isolates `(insert-char -1 0)`. GNU `src/editfns.c` calls `CHECK_CHARACTER` before checking COUNT. Loading the current Lisp owner `packages/emacs-lib-core/src/emacs-buffer-builtins.el` makes the row match (1/1), but the rebuilt default runtime still takes the older primitive path and differs. The owner already contains the correct guard; resolving the default path appears to require changing or regenerating a generated native row, which the task rules prohibit.

Two focused codec cases pass in the source-loaded runtime: `(decode-coding-string "" 'utf-8)` and `(decode-coding-string "" 'utf-8-unix)` preserve their exact names in `last-coding-system-used`; UTF-8-DOS encoding/decoding preserves CRLF behavior. GNU `src/coding.c` sets the resolved coding-system name. The Lisp wrappers save and call the original native conversion functions when available, and the fallback path handles UTF-8-DOS directly. The full codecs row remains unresolved: the default runtime has 244 mismatches, and loading the current wrappers plus coding owners has 278 (823/829 rows). A compiled encode/decode call on `"a\nb"` with `utf-8-unix` still reports `utf-8`; the focused interpreted call reports `utf-8-unix`. The remaining difference appears to bypass the Lisp wrapper through a compiled call site and needs a generated/native owner decision.

`par-selfinsert` differs on a non-character event because the default runtime omits GNU's bell byte. GNU `src/cmds.c` calls `bitch_at_user`; the Lisp owner `emacs-edit--self-insert-command` calls `ding`. With its source stack loaded, the non-character case now emits the expected bell, but the full row remains incomplete or divergent (14 differing rows) because more runtime buffer helpers and initialization state are missing. Minimal case: `(let ((last-command-event 'f1)) (self-insert-command 1))` inside the row's state capture.

`par-nested-env` still differs on `big call twice`: two calls to the same closure leave its environment length check false in the runtime, while GNU returns true. Loading `lisp/nelisp-stdlib-eval-core.el` does not change the result; direct runs of the rebuilt evaluator reproduce it. The visible Lisp apply wrapper only passes the captured closure environment through. The owner appears to be closure capture/application in the runtime evaluator, so the remaining change likely needs an evaluator design decision before editing a prohibited Rust/native path.

`par-char-around` remains at four differences after loading `emacs-syntax-table.el`. Its compiled reader retains default syntax codes after the test changes a private syntax table; the Lisp mutation owner does not change the result. Minimal case is the row's compiled lambda reading `char-syntax` after `(modify-syntax-entry ?% "w" table)`. This appears to be native compiled syntax-table lookup behavior and needs owner tracing.

`par-pt1-timefmt` is down to one mismatch after loading `nelisp-timefns.el`: `(format-time-string (propertize "%Y-%m" 'face 'b) 0 t)` returns a propertized string in the compiled test call, while GNU returns plain text. The Lisp time formatter already strips format-string properties; the unchanged result after source loading points to the compiled call bypassing that wrapper.

Three watcher defects were fixed in two commits. The standalone `makunbound` wrapper now overrides the substrate primitive when the env globals bridge exists and notifies watchers before clearing a local value. The watcher notifier uses `local-variable-if-set-p` so automatic buffer-local variables report the current buffer. `set-default-toplevel-value` sends an internal `set-default` marker, which the notifier reports to user callbacks as GNU's `set` with no buffer. GNU source for these paths is `src/data.c` (`notify_variable_watchers` and `Fmakunbound`). The focused watcher row matches all 15 GNU rows after loading the current source owners.

## Next step

Continue with the remaining divergent rows, separating source-owner fixes from stale or generated runtime behavior. Start by implementing the next supported coding-system cases in `par-codecs-eol`, then return to `par-pbuf-insert-errors`. Keep the Rust dispatch and generated insert-char path blockers documented if those prohibited changes remain necessary.
