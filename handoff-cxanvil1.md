# cxanvil1 handoff

## Status

- Compared: 722 (the 720-row census plus two focused rows).
- Equal: 680; fixed: `par-watcher-set` (one census row, three mismatch causes) and focused `par-watcher-makunbound` (1/1).
- Left: 42 divergent comparisons: 41 census rows plus focused `par-insert-char-invalid-zero` in the rebuilt default runtime.
- Incomplete: 25; no summary: 24.

## Findings and decisions

The largest group is still `par-watcher-safe`: 388 mismatches in that row use a builtin name symbol in `wrong-number-of-arguments` data where GNU prints the original subr object. GNU `src/eval.c` signals with `original_fun`. The error originates in the Rust builtin apply bridge before Lisp wrapper code runs. Correcting it requires preserving the function object at dispatch or normalizing condition data; this requires a runtime design decision because the task rules prohibit Rust edits.

`par-insert-char-invalid-zero` isolates `(insert-char -1 0)`. GNU `src/editfns.c` calls `CHECK_CHARACTER` before checking COUNT. Loading the current Lisp owner `packages/emacs-lib-core/src/emacs-buffer-builtins.el` makes the row match (1/1), but the rebuilt default runtime still takes the older primitive path and differs. The owner already contains the correct guard; resolving the default path appears to require changing or regenerating a generated native row, which the task rules prohibit.

`par-selfinsert` differs on a non-character event because the default runtime omits GNU's bell byte. GNU `src/cmds.c` calls `bitch_at_user`; the Lisp owner `emacs-edit--self-insert-command` already calls `ding`. Loading that owner and its edit gate still fails because the incomplete runtime lacks `global-minor-modes` and `buffer-enable-undo`. Minimal case: `(let ((last-command-event 'f1)) (self-insert-command 1))` inside the row's state capture. It needs the package initialization dependencies loaded before the Lisp owner can be compared.

Three watcher defects were fixed in two commits. The standalone `makunbound` wrapper now overrides the substrate primitive when the env globals bridge exists and notifies watchers before clearing a local value. The watcher notifier uses `local-variable-if-set-p` so automatic buffer-local variables report the current buffer. `set-default-toplevel-value` sends an internal `set-default` marker, which the notifier reports to user callbacks as GNU's `set` with no buffer. GNU source for these paths is `src/data.c` (`notify_variable_watchers` and `Fmakunbound`). The focused watcher row matches all 15 GNU rows after loading the current source owners.

## Next step

Continue with the remaining divergent rows, separating source-owner fixes from stale or generated runtime behavior. Start with `par-pbuf-insert-errors`; its current source owner validates characters and counts, but the default runtime path still differs. Keep the two design blockers above documented if the prohibited Rust or generated-row changes remain necessary.
