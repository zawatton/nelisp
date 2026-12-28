# cxdef3 handoff

Counts: compared 1, equal 0, fixed 0, left 11. The first item is reproduced and has a design note; no code fix is recorded yet.

Next: item 2, `make-byte-code-accepts-bad-arguments`.

Setup: checked out `cloud/cxdef3`; r188d startup script fetched explicitly because the first `git show` lacked its remote-tracking ref. Its generated `/tmp/nelisp-cloud/bin/emacs` symlink was self-referential, repaired to the existing GNU Emacs 31.1 binary in `/workspace/nelisp-toolchain`. Set `HOME=/tmp/nelisp-cloud/home` for anvil because the default HOME is read-only.

## anvil

Used `defs-index-rebuild`, `defs-search`, `nested-defun-read`, and `anvil-golden`. Initial index omitted `src`; rebuilt over `src,lisp,packages,scripts`. `anvil-rowdiff` is not exposed as a tool/command, so comparison uses `rt-eval.sh` and `run-par-dump-rows.py`. Startup's emacs symlink and default HOME needed repair as above. No anvil patches yet.
