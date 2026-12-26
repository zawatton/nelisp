;;; par-cxman4-keymap-construction.el --- keymap construction parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((test-file (or load-file-name buffer-file-name)))
  (unless (subrp (symbol-function 'prin1-to-string))
    (load-file (expand-file-name "../lisp/nelisp-stdlib-prn.el"
                                 (file-name-directory test-file)))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap.el"
                                 (file-name-directory test-file)))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
                                 (file-name-directory test-file)))))
(prin1 (list (prin1-to-string (make-keymap))
             (prin1-to-string (make-keymap 17))
             (cxman4-capture-call #'make-keymap 1 2)))
(terpri)
