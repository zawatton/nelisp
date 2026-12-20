;;; par-doc-string-elt.el --- declare properties of preloaded and autoloaded macros  -*- lexical-binding: t; -*-
;; GNU keeps `doc-string-elt', `lisp-indent-function' and `no-font-lock-keyword'
;; of a macro on its symbol, from `declare' or from loaddefs.
(dolist (m '(combine-change-calls
             defclass
             define-auto-insert
             define-ccl-program
             define-derived-mode
             define-generic-mode
             define-ibuffer-filter
             define-ibuffer-op
             define-ibuffer-sorter
             define-treesit-generic-mode
             dlet
             ert-deftest
             ert-font-lock-deftest
             ert-font-lock-deftest-file
             ignore-error
             ignore-errors
             prog2
             save-window-excursion
             transient-append-suffix
             transient-inline-group
             transient-insert-suffix
             transient-remove-suffix
             transient-replace-suffix
             which-key-add-keymap-based-replacements
             which-key-add-major-mode-key-based-replacements
             with-local-quit
             with-memoization
             with-temp-file
             with-temp-message
             without-remote-files
             defun defmacro defvar defconst defcustom defgroup defface defsubst
             define-minor-mode with-current-buffer save-excursion when unless dolist dotimes
             with-temp-buffer condition-case-unless-debug define-obsolete-function-alias))
  (princ (format "%s %S %S %S\n" m (function-get m 'doc-string-elt)
                 (let ((i (function-get m 'lisp-indent-function))) (if (eq m 'define-minor-mode) 'skip i))
                 (function-get m 'no-font-lock-keyword))))
;;; par-doc-string-elt.el ends here
