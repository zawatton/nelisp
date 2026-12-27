;;; par-cxman4-tabulated-list-tags.el --- Tabulated list tag parity -*- lexical-binding: t; -*-
(require 'tabulated-list)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-list.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defvar emacs-list--original-tabulated-list-put-tag")
      (backward-char
       (length "(defvar emacs-list--original-tabulated-list-put-tag"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun tabulated-list-put-tag (&rest arguments)")
      (backward-char
       (length "(defun tabulated-list-put-tag (&rest arguments)"))
      (eval (read (current-buffer)) t)
      (search-forward "(defvar emacs-list--original-tabulated-list-clear-all-tags")
      (backward-char
       (length "(defvar emacs-list--original-tabulated-list-clear-all-tags"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun tabulated-list-clear-all-tags (&rest arguments)")
      (backward-char
       (length "(defun tabulated-list-clear-all-tags (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (setq tabulated-list-padding 1)
  (insert " entry\n")
  (put-text-property (point-min) (1- (point-max)) 'tabulated-list-entry ["entry"])
  (goto-char (point-min))
  (dolist (value
           (list
            (progn (tabulated-list-put-tag "D") (equal (char-to-string (char-after)) "D"))
            (progn (tabulated-list-put-tag "") (equal (char-to-string (char-after)) " "))
            (cxman4-capture-call #'tabulated-list-put-tag 42)
            (cxman4-capture-call #'tabulated-list-put-tag)
            (cxman4-capture-call #'tabulated-list-put-tag "D" nil nil)
            (progn (tabulated-list-put-tag "D") (tabulated-list-clear-all-tags)
                   (equal (char-to-string (char-after)) " "))
            (tabulated-list-clear-all-tags)
            (cxman4-capture-call #'tabulated-list-clear-all-tags nil)))
    (prin1 value) (terpri)))
