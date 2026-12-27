## Progress

- Branch: `cloud/cxman4`, latest pushed commit `2dbcf52f6`. The working tree has only setup-created untracked `.emacs.d/` and `.nelisp-cloud/` directories.
- Manual census: 97 marked blocks, 222 result/error/print marks and 222 extracted forms. There are 968 definition directives and 615 unique callable names; 507 are mentioned by tests, leaving 108 unmentioned.
- Packed-runtime sweep: 286 rows compared, 234 equal and 52 different, with no runner failures. `par-cxman4-format-time` was excluded solely by its `-time` suffix; it is now `format-time-string` and matches in all three cases.
- Fixed `lookup-key` at its owner: GNU returns nil for a nil keymap, and the updated dynamic runtime now does too. The direct row matches nil-map, bound, empty-key and unbound-key values. The row remains different on wrong-arity object data.
- Fixed `event-basic-type` at its owner for the standard mouse event symbols `mouse-1`, `mouse-2`, `mouse-3` and `mouse-movement`; the packed runtime had no event-symbol properties for those symbols. Added the GNU `mouse-event-p` and `mouse-movement-p` definitions and normal, edge, and wrong-argument cases. Their ordinary return values match; only wrong-arity object identity differs.
- The dynamic runtime built successfully. `run-par-dump-rows.py` now skips dump reinitialization when that optional function is absent. Targeted rows run against the self-contained dynamic runtime, but its full startup lacks many package functions (51/284 matched in the previous full dynamic sweep), so that sweep is not a parity baseline. Loading `emacs-cc-census-buffer-w201.el` makes the keymaps row complete; its remaining difference is a compiled-function object in wrong-arity data.
- Open design blocker: represent native subr and compiled-function identity in error data exactly as GNU does, or accept the corresponding row differences. Do not count these differences as fixed until error data matches.
- Failed twice: GNU batch `yes-or-no-p` reached EOF without input; stubbing `read-string` did not intercept its input path. Removed that incomplete fixture. Next: continue deterministic coverage for the 108 names absent from tests, prioritizing non-window and non-interactive behavior; classify prompt, display, platform and process-specific names individually.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-create`, `file-replace-string` and `anvil-golden`. Read and edited `lookup-key`, `event-basic-type`, and the mouse predicates through Anvil; changed Lisp files pass balanced-parentheses checks.
- `defs-index-rebuild` expects comma-separated path text, not a JSON array. `nested-defun-replace` requires `new_form`. `anvil-golden` needs absolute load paths in its isolated working directory. A malformed search call and one mismatched `file-replace-string` old string returned errors; corrected calls succeeded.
- No Anvil patch was warranted. Setup reported that valgrind could not start `memcheck` for `amd64-linux`; callgrind was not verified.
