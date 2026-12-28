# cxdef3 handoff

Counts: compared 4, equal 1, fixed 1, design dispositions 2, left 7. Items 1 and 2 are reproduced with design notes. Item 3 is equal after loading the current watcher implementation and its ledger entry is removed. Item 6 (`stray-declare-is-silent`) is fixed with a comparison row and its ledger entry is removed.

Setup: checked out `cloud/cxdef3`; r188d startup script fetched explicitly because the first `git show` lacked its remote-tracking ref. Its generated `/tmp/nelisp-cloud/bin/emacs` symlink was self-referential, repaired to the existing GNU Emacs 31.1 binary in `/workspace/nelisp-toolchain`. Set `HOME=/tmp/nelisp-cloud/home` for anvil because the default HOME is read-only.

## anvil

Used `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, and `anvil-golden`. Initial index omitted `src`; rebuilt over `src,lisp,packages,scripts`. `anvil-rowdiff` is not exposed as a tool/command, so comparison uses `rt-eval.sh` and `run-par-dump-rows.py`. Startup's emacs symlink and default HOME needed repair as above. No anvil patches yet.
