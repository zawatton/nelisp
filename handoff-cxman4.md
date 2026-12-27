## Progress

- Branch: `cloud/cxman4`, latest pushed commit `67e4195ff`. The local working tree has only setup-created untracked `.emacs.d/` and `.nelisp-cloud/` directories.
- Manual census: 97 marked example blocks, 222 result/error/print marks and 222 extracted forms. There are 968 definition directives and 615 unique callable names; 506 names are mentioned by tests, leaving 109 unmentioned.
- Current packed-runtime sweep: 284 rows compared, 234 equal, 50 different. `par-cxman4-format-time` was excluded solely because its name ended in `-time`; renamed it `par-cxman4-format-time-string`, verified its three rows match GNU, and removed the excluded duplicate.
- Fixed `lookup-key` at its owner in `scripts/nelisp-stdlib-prelude.el`: GNU returns nil for a nil keymap, and the new dynamic runtime now does too. Its new row agrees for nil-map, bound, empty-key and unbound-key results; wrong-arity data still differs because the native subr object has no equivalent runtime representation.
- The dynamic runtime rebuilt successfully. I added a `fboundp` guard around `nemacs-runtime-dump-reinit` in `run-par-dump-rows.py`, so row comparisons can run against a self-contained dynamic binary. A full dynamic sweep is not a valid parity baseline yet: only 51/284 rows match because that boot has many functions/packages unavailable. Loading the command-remapping owner makes the keymaps row complete; its only remaining mismatch is a compiled-function object in wrong-arity data. The packed-runtime sweep remains authoritative.
- Current design blocker: exact GNU identity for native subr and compiled-function objects in wrong-arity data. The row mismatches are largely this representation issue. Do not count rows as fixed until the implementation can return matching error data.
- Failed twice: GNU batch `yes-or-no-p` reached EOF without input; stubbing `read-string` did not intercept its input path. Removed that incomplete fixture. Resume only with a bounded minibuffer input mechanism; otherwise classify it as interactive.
- Next: continue covering the 109 names absent from tests, prioritizing deterministic non-window and non-interactive operations, and then decide the error-object representation. Window, prompt, display, platform and process-specific functions still need individual classification.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-create`, `file-replace-string`, and `anvil-golden`. `lookup-key` was read and edited through Anvil; its source passed the balanced-parentheses check.
- `defs-index-rebuild` expects comma-separated path text, not a JSON array. `nested-defun-replace` requires `new_form`. `anvil-golden` needs absolute load paths because it runs from an isolated directory. A malformed `defs-search` call and a mismatched `file-replace-string` old string returned errors; corrected invocations were successful.
- No Anvil patch was warranted. Setup reported that valgrind could not start `memcheck` for `amd64-linux`; callgrind was not verified.
