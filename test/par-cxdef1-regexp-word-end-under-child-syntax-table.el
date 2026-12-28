;;; par-cxdef1-regexp-word-end-under-child-syntax-table.el --- word ends -*- lexical-binding: t; -*-
(defun cxdef1-word-end-case (regexp start)
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "R A.")
    (set-syntax-table (make-syntax-table emacs-lisp-mode-syntax-table))
    (goto-char start)
    (condition-case err
        (list (re-search-forward regexp nil t) (match-data t))
      (error (list 'error (car err) (cdr err))))))
(prin1 (list (cxdef1-word-end-case "\\>" 1)
             (cxdef1-word-end-case "A\\>" 1)
             (cxdef1-word-end-case "\\>" 3)
             (cxdef1-word-end-case "[" 1)))
(terpri)
