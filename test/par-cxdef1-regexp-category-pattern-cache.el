;;; par-cxdef1-regexp-category-pattern-cache.el --- cached category first map -*- lexical-binding: t; -*-
(when (and (fboundp 'nlre--string-match-entry) load-file-name)
  (load (expand-file-name "../lisp/nelisp-stdlib-regexp.el"
                          (file-name-directory load-file-name)) nil t t))
(defun cxdef1-category-match (regexp text)
  (if (fboundp 'nlre--string-match-entry)
      (nlre--string-match-entry regexp text)
    (string-match regexp text)))
(defun cxdef1-category-buffer-search (regexp table)
  (with-temp-buffer
    (set-category-table table)
    (insert "za")
    (goto-char 1)
    (let ((first (if (fboundp 'nlre--re-search-forward-lisp)
                     (nlre--re-search-forward-lisp regexp nil t)
                   (re-search-forward regexp nil t))))
      (modify-category-entry ?z ?X table)
      (goto-char 1)
      (list first
            (if (fboundp 'nlre--re-search-forward-lisp)
                (nlre--re-search-forward-lisp regexp nil t)
              (re-search-forward regexp nil t))))))

(defun cxdef1-category-error (regexp text)
  (condition-case err
      (cxdef1-category-match regexp text)
    (error (list 'error (car err) (cdr err)))))
(let ((table (copy-category-table (category-table)))
      (old (category-table)))
  (unwind-protect
      (progn
        (set-category-table table)
        (define-category ?X "cxdef1 category X" table)
        (let ((first (cxdef1-category-match "\\cX" "za")))
          (modify-category-entry ?z ?X table)
          (prin1
           (list first
                 ;; The cached X first-character map is stale after mutation.
                 (cxdef1-category-match "\\cX" "za")
                 (cxdef1-category-buffer-search "\\cX"
                                                (copy-category-table table))
                 ;; Neighboring category and negated-category cases.
                 (cxdef1-category-match "\\cX+" "z")
                 (cxdef1-category-match "\\CX" "a")
                 (cxdef1-category-error 7 "za")))
          (terpri)))
    (set-category-table old)))
