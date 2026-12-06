;;; par-regexp-cache-generation.el --- Inherited regexp syntax bitmaps -*- lexical-binding: t; -*-

(defvar par-regexp-generation-compiles 0)
(defun par-regexp-generation-compile (&rest _)
  (setq par-regexp-generation-compiles (1+ par-regexp-generation-compiles)))

(let* ((parent (copy-syntax-table))
       (child (make-char-table 'syntax-table nil))
       (other (copy-syntax-table))
       (regexp "\\`[[:space:]]\\w\\'")
       (case-fold-search nil)
       (native (fboundp 'nlre--nat-compile)))
  (set-char-table-parent child parent)
  (modify-syntax-entry ?x "w" parent)
  (with-syntax-table child
    (prin1 (string-match regexp "xa"))
    ;; An inherited syntax edit changes the child's bitmap.
    (modify-syntax-entry ?x " " parent)
    (prin1 (string-match regexp "xa"))
    (when native
      (advice-add 'nlre--nat-compile :before #'par-regexp-generation-compile))
    (unwind-protect
        (progn
          (modify-syntax-entry ?x "." other)
          (prin1 (string-match regexp "xa"))
          (when (and native (> par-regexp-generation-compiles 0))
            (error "An unrelated syntax-table edit recompiled a pattern")))
      (when native
        (advice-remove 'nlre--nat-compile #'par-regexp-generation-compile))))
  (terpri))
