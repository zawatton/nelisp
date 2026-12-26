;;; par-cxman4-modes.el --- Derived mode checks -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (defvar nelisp-stdlib-misc--provided-mode-derived-implementation
      (symbol-function 'provided-mode-derived-p))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../lisp/nelisp-stdlib-misc.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun provided-mode-derived-p (&rest arguments)")
      (backward-char (length "(defun provided-mode-derived-p (&rest arguments)"))
      (eval (read (current-buffer))))))

(put 'par-cxman4-child 'derived-mode-parent 'par-cxman4-parent)
(put 'par-cxman4-parent 'derived-mode-parent 'fundamental-mode)
(prin1 (list (provided-mode-derived-p 'par-cxman4-child 'par-cxman4-parent)
             (provided-mode-derived-p 'par-cxman4-child '(text-mode fundamental-mode))
             (provided-mode-derived-p 'par-cxman4-child 'missing-mode)))
(terpri)
(prin1 (list (provided-mode-derived-p 'par-cxman4-child 'text-mode 'fundamental-mode)
             (provided-mode-derived-p 'fundamental-mode 'fundamental-mode)))
(terpri)
(prin1 (let ((major-mode 'par-cxman4-child))
         (list (derived-mode-p 'par-cxman4-parent)
               (derived-mode-p '(text-mode fundamental-mode))
               (derived-mode-p 'missing-mode))))
(terpri)
(prin1 (condition-case err (provided-mode-derived-p)
         (error (list (car err) (cdr err)))) )
(terpri)
