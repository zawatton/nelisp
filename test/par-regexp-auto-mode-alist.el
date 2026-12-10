;;; par-regexp-auto-mode-alist.el --- Stock mode alist regexp parity -*- lexical-binding: t; -*-

(load (expand-file-name "../tools/ai/selfgate/ir-ram-row.el"
                        (file-name-directory load-file-name)) nil t t)

(let ((case-fold-search t)
      (alist (selfgate-ram-read-alist))
      hits changed-misses)
  (dotimes (i (length selfgate-ram-file-names))
    (let ((file (aref selfgate-ram-file-names i)))
      (set-match-data '(1 2))
      (let ((mode (assoc-default file alist #'string-match))
            (data (match-data t)))
        (if mode
            (push (list file mode data) hits)
          (unless (equal data '(1 2))
            (push (list file data) changed-misses))))))
  (prin1 (list (length alist) (length selfgate-ram-file-names)
               (nreverse hits) (nreverse changed-misses)))
  (terpri))

(let* ((case-fold-search t)
       (pattern (copy-sequence "\\.ab\\'"))
       (alist (list (cons pattern 'first) '("\\.zz\\'" . second)))
       (values nil))
  (dolist (filename '("src/A.AB" "src/B.zz" "src/C.AB"))
    (push (list (assoc-default filename alist #'string-match) (match-data t)) values))
  (aset pattern 2 ?c)
  (dolist (filename '("src/D.AB" "src/E.cb" "src/F.AB"))
    (push (list (assoc-default filename alist #'string-match) (match-data t)) values))
  (let ((case-fold-search nil))
    (push (list (assoc-default "src/G.CB" alist #'string-match) (match-data t)) values))
  (prin1 (nreverse values))
  (terpri))
