;;; par-cxman4-face-documentation.el --- Face docs parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-census-other-w301.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun face-documentation ")
      (backward-char (length "(defun face-documentation "))
      (eval (read (current-buffer)))))
  (unless (fboundp 'nelisp--syscall-path-int) (require 'faces)))
(put 'cxman4-face 'face-documentation "Face docs")
(put 'cxman4-face-alias 'face-alias 'cxman4-face)
(prin1 (face-documentation 'cxman4-face))
(terpri)
(prin1 (face-documentation 'cxman4-face-alias))
(terpri)
(prin1 (face-documentation 'cxman4-no-documentation))
(terpri)
(prin1 (condition-case err (face-documentation 42)
         (error (list (car err) (cdr err)))))
(terpri)
