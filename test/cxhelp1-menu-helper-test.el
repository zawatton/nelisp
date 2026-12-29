;;; cxhelp1-menu-helper-test.el --- Startup menu tests -*- lexical-binding: t; -*-

(require 'ert)
(load-file (expand-file-name "../packages/emacs-lib-core/src/nemacs-loadup.el"
                             (file-name-directory load-file-name)))
(load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                             (file-name-directory load-file-name)))

(ert-deftest cxhelp1-generated-c-variable-source-is-c ()
  (should (eq (find-lisp-object-file-name 'track-mouse 'defvar) 'C-source)))

(ert-deftest cxhelp1-apropos-has-lisp-directory ()
  (require 'apropos)
  (should (stringp lisp-directory)))

(ert-deftest cxhelp1-default-face-fontset-is-nil ()
  (should (null (face-attribute 'default :fontset))))

(ert-deftest cxhelp1-emacs-internal-coding-compatibility ()
  (should (equal (encode-coding-string "x" 'emacs-internal) "x")))

(provide 'cxhelp1-menu-helper-test)
;;; cxhelp1-menu-helper-test.el ends here
