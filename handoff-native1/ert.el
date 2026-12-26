(add-to-list 'load-path "/home/user/nelisp/packages/emacs-lib-core/test")
(require 'ert)
(load "/home/user/nelisp/packages/emacs-lib-core/test/files-coding-test.el" nil t)
(ert-run-tests-batch)
