;;; par-regexp-multibyte-starters.el --- Starter scans over multibyte text -*- lexical-binding: t; -*-

(let ((pattern "\\(\\<https://[a-z]+\\|\\[\\[[^]]+\\]\\]\\|\\<id:[0-9]+\\)")
      (text (concat (make-string 800 ?日) " HTTPS://example 日本語 [[資料]] id:17")))
  (dolist (fold '(t nil))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let ((case-fold-search fold) spans)
        (while (re-search-forward pattern nil t)
          (push (list (match-beginning 0) (match-end 0)
                      (match-beginning 1) (match-end 1))
                spans))
        (prin1 (list fold (nreverse spans)))
        (terpri))))
  (let ((case-fold-search t))
    (prin1
     (list 'starter-program
           (if (fboundp 'nelisp--rx-exec)
               (and (fboundp 'nlre--starter-program)
                    (consp (nlre--starter-program
                            (nlre--compiled-pattern pattern) t)))
             (integerp (string-match pattern text)))))
    (terpri)))

(let ((case-fold-search t)
      (pattern "\\(\\<kelvin\\|\\<small\\|\\[\\[資料\\]\\]\\)")
      (table (copy-syntax-table)))
  (modify-syntax-entry ?日 "w" table)
  (modify-syntax-entry ?本 "." table)
  (with-syntax-table table
    (let ((text "日本kelvin 日本 Kelvin ſmall [[資料]]")
          (start 0) spans)
      (while (string-match pattern text start)
        (push (match-data t) spans)
        (setq start (match-end 0)))
      (prin1 (list 'fold-partners (nreverse spans)))
      (terpri))))

(let ((case-fold-search nil)
      (text "日本語"))
  (prin1 (list 'non-ascii-or-empty
               (string-match "語\\|[a-z]" text)
               (string-match "x\\|" text 3)
               (match-data t)))
  (terpri))

(with-temp-buffer
  (insert "日本\nid:17\n")
  (buffer-string)
  (goto-char 4)
  (let* ((pattern "\\(\\<id:[[:digit:]]+\\)")
         (first (and (looking-at pattern) (butlast (match-data t)))))
    (delete-region 7 9)
    (goto-char 4)
    (let ((after-edit (looking-at pattern)))
      (goto-char 7)
      (insert "31")
      (save-restriction
        (narrow-to-region 4 9)
        (goto-char 4)
        (prin1 (list 'buffer-bounds first after-edit
                     (and (looking-at pattern) (butlast (match-data t))))))
      (terpri))))
