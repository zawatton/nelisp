;;; par-cxdef1-case-table-changed-in-place.el --- installed case table snapshots -*- lexical-binding: t; -*-
(when (and (fboundp 'nelisp-casetab--ensure-extra-slots) load-file-name)
  (load (expand-file-name "../lisp/nelisp-stdlib-casetab.el"
                          (file-name-directory load-file-name)) nil t t)
  (load (expand-file-name "../lisp/nelisp-stdlib-regexp.el"
                          (file-name-directory load-file-name)) nil t t))
(defun cxdef1-case-result (pattern text)
  (condition-case err
      (string-match pattern text)
    (error (list 'error (car err) (cdr err)))))
(let ((table (copy-case-table (standard-case-table)))
      (old (current-case-table)))
  (unwind-protect
      (progn
        (set-case-table table)
        ;; GNU keeps the canon table installed by set-case-table even after
        ;; the helper clears the case table's extra slots.
        (set-case-syntax-pair ?a ?z table)
        (let ((case-fold-search t))
          (let ((stale (cxdef1-case-result "a" "z"))
                (identity (cxdef1-case-result "a" "a"))
                (bad (cxdef1-case-result 7 "z")))
            ;; Reinstalling the mutated table derives a fresh canon.
            (set-case-table table)
            (prin1 (list stale identity
                         (cxdef1-case-result "a" "z")
                         bad))
            (terpri))))
    (set-case-table old)))
