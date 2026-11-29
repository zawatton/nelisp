;;; par-regexp-fixed-cost.el --- Literal and file handler dispatch -*- lexical-binding: t; -*-

(let ((pattern (copy-sequence "\\`C-"))
      (case-fold-search t))
  (string-match "\\(x\\)" "xx")
  (prin1 (list 'prefix
               (string-match-p pattern "c-c") (match-data t)
               (let ((inhibit-changing-match-data t))
                 (string-match pattern "C-c"))
               (match-data t)
               (string-match pattern "c-c") (match-data t)
               (string-match pattern "c")
               (let ((case-fold-search nil)) (string-match pattern "c-c"))
               (string-match pattern "xC-c" 1)
               (string-match pattern "C-é")
               (progn (aset pattern 2 ?D) (string-match pattern "c-c"))
               (string-match pattern "D-c")))
  (terpri))

(let ((case-fold-search t))
  (prin1 (list 'fallback
               (string-match "\\`k-" "K-")
               (let ((search-spaces-regexp "-+"))
                 (string-match "\\`C c" "C---c"))
               (match-data t)))
  (terpri))

(prin1
 (list 'compiled-prefix
       (if (fboundp 'nelisp--rx-exec)
           (let* ((case-fold-search t)
                  (captures (and (fboundp 'nlre--sm-quick)
                                 (nlre--sm-quick "\\`C-" "C-c"))))
             (and (vectorp captures) (equal (aref captures 0) '(0 . 2))))
         (eql (string-match "\\`C-" "C-c") 0))))
(terpri)

(let ((file-name-handler-alist '(("\\.foo\\'" . suffix)
                                ("foo" . first-at-same-position)
                                ("fo[o]" . second-at-same-position)
                                ("\\`/tmp/" . root)))
      (original (symbol-function 'string-match))
      (public-calls 0))
  (string-match "x" "ax")
  (let ((before (match-data t)) result)
    (unwind-protect
        (progn
          (fset 'string-match (lambda (&rest arguments)
                                (setq public-calls (1+ public-calls))
                                (apply original arguments)))
          (setq result (find-file-name-handler "/tmp/a.foo" 'file-exists-p)))
      (fset 'string-match original))
    (prin1 (list 'handler result (equal before (match-data t)) (zerop public-calls)))
    (terpri)))
