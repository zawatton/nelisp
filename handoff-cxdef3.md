# cxdef3 handoff

Counts: compared 6, equal 1, fixed 1, design dispositions 4, left 5. Items 1, 2, 4, and 5 have design dispositions. Item 3 is equal after loading the current watcher implementation. Item 6 is fixed; both removed entries have comparison rows.

Setup: checked out `cloud/cxdef3`; r188d startup script fetched explicitly because the first `git show` lacked its remote-tracking ref. Its generated `/tmp/nelisp-cloud/bin/emacs` symlink was self-referential, repaired to the existing GNU Emacs 31.1 binary in `/workspace/nelisp-toolchain`. Set `HOME=/tmp/nelisp-cloud/home` for anvil because the default HOME is read-only.

## anvil

Used defs-index-rebuild, defs-search, nested-defun-read, nested-defun-replace, nested-parens-check, and anvil-golden.
