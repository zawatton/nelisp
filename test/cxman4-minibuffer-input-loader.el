;;; cxman4-minibuffer-input-loader.el --- current minibuffer test source -*- lexical-binding: t; -*-

(defun cxman4-minibuffer-load-forms (source needles)
  (with-temp-buffer
    (insert-file-contents source)
    (dolist (needle needles)
      (goto-char (point-min))
      (search-forward needle)
      (backward-char (length needle))
      (eval (read (current-buffer)) t))))

(when (and load-file-name (fboundp 'nelisp--write-stdout-bytes))
  (let ((directory (file-name-directory load-file-name)))
    (dolist (group
             '(("../lisp/nelisp-stdlib-misc.el"
                "(defvar nelisp--stdin-read-pending"
                "(unless (fboundp 'nelisp--stdin-read-line)"
                "(unless (fboundp 'nelisp--stdin-read-line-with-default)")
               ("../packages/emacs-lib-core/src/emacs-minibuffer.el"
                "(defun emacs-minibuffer--read-line-default"
                "(defun emacs-minibuffer--read-line"
                "(defun emacs-minibuffer-read-from-minibuffer"
                "(defun emacs-minibuffer-read-string"
                "(defun emacs-minibuffer-read-command"
                "(defun emacs-minibuffer-read-buffer"
                "(defun emacs-minibuffer-completing-read"
                "(defun emacs-minibuffer--yes-or-no-read"
                "(defun emacs-minibuffer-yes-or-no-p"
                "(defun read-answer")
               ("../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
                "(when (emacs-minibuffer-builtins--install-function-p 'read-from-minibuffer)"
                "(when (emacs-minibuffer-builtins--install-function-p 'read-string)"
                "(when (emacs-minibuffer-builtins--install-function-p 'read-command)"
                "(when (emacs-minibuffer-builtins--install-function-p 'read-buffer)"
                "(when (emacs-minibuffer-builtins--install-function-p 'yes-or-no-p)"
                "(when (emacs-minibuffer-builtins--install-function-p 'completing-read)")
               ("../packages/emacs-lib-core/src/emacs-cc-minibuf-1.el"
                "(defun read-variable")
               ("../packages/emacs-lib-core/src/emacs-files-gnu.el"
                "(defun read-file-modes")
               ("../packages/emacs-lib-core/src/emacs-stub.el"
                "(defun y-or-n-p")))
      (cxman4-minibuffer-load-forms
       (expand-file-name (car group) directory) (cdr group)))))
