;;; par-cxdef1-regexp-simple-search-count.el --- counted simple search -*- lexical-binding: t; -*-
(defun cxdef1-simple-count (text pattern count wide)
  (let ((table (copy-case-table (standard-case-table)))
        (old (current-case-table)))
    (unwind-protect
        (progn
          (when wide
            (aset table ?a ?a) (aset table ?α ?α) (aset table ?a ?α)
            (dotimes (i 3) (set-char-table-extra-slot table i nil)))
          (with-temp-buffer
            (set-case-table table)
            (insert text)
            (setq-local case-fold-search t)
            (set-match-data '(2 3))
            (condition-case err
                (let ((answer (search-forward pattern nil t count)))
                  (list answer (match-data t)))
              (error (list 'error (car err) (cdr err))))))
      (set-case-table old))))
(prin1 (list (cxdef1-simple-count "x a" "x" 2 t)
             (cxdef1-simple-count "x a x" "x" 2 t)
             (cxdef1-simple-count "x a" "x" 2 nil)
             (cxdef1-simple-count "x" "x" "bad" nil)))
(terpri)
