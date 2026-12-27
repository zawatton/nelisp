## Progress

- Branch: `cloud/cxman4`, latest pushed commit `7ca2fab3c`. The working tree has only setup-created untracked `.emacs.d/` and `.nelisp-cloud/` directories.
- Manual census: 97 marked blocks, 222 result/error/print marks and 222 extracted forms. There are 968 definition directives and 615 unique callable names; 518 are mentioned in tests, leaving 97 unmentioned.
- Packed-runtime sweep: 290 rows compared, 234 equal and 56 different, with no runner failures. The deterministic format-time row was renamed to avoid the runner's `-time` exclusion and matches all three cases.
- Fixed `lookup-key` at its owner: GNU returns nil for a nil keymap, and the updated dynamic runtime now does too. Direct normal and edge results match; wrong-arity data still differs.
- Fixed `event-basic-type` at its owner for standard mouse event symbols `mouse-1`, `mouse-2`, `mouse-3` and `mouse-movement`. Added mouse predicates with normal, edge and wrong-argument cases. Ordinary return values match GNU; wrong-arity object identity remains different.
- Added deterministic coverage for pure position accessors, `process-running-child-p`, `process-thread`, `set-process-thread`, and both shell process starters. Ordinary outputs and edge cases match GNU; wrong-arity data differs in the function object representation. Process thread results are reduced to booleans/types to avoid unstable thread identities.
- The dynamic runtime built successfully. `run-par-dump-rows.py` now skips dump reinitialization when absent, so targeted rows can run against the self-contained binary. Its full startup lacks many package functions (51/284 matched in the earlier sweep), so it is not a parity baseline. Loading the keymap census owner makes the keymaps row complete; its remaining difference is a compiled-function object in wrong-arity data.
- Open design blocker: represent native subr and compiled-function identity in error data exactly as GNU does, or accept the corresponding differences. The remaining 97 callable names need deterministic coverage or classification, especially safe non-window cases. Window, prompt, platform and process-specific names still need individual review.
- Failed twice: GNU batch `yes-or-no-p` reached EOF without input; stubbing `read-string` did not intercept its input path. Removed that incomplete fixture. Resume only with a bounded minibuffer input mechanism.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-create`, `file-replace-string` and `anvil-golden`. Read and edited `lookup-key`, event classification, mouse predicates and GNU position accessors through Anvil; modified Lisp files pass balanced-parentheses checks.
- `defs-index-rebuild` expects comma-separated path text, not a JSON array. `nested-defun-replace` requires `new_form`. `anvil-golden` needs absolute load paths in its isolated working directory. A malformed search invocation and one mismatched old string returned errors; corrected calls succeeded.
- No Anvil patch was warranted. Setup reported that valgrind could not start `memcheck` for `amd64-linux`; callgrind was not verified.
