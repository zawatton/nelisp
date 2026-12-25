;;; par-regexp-live-canon.el --- Case translation after a warm lookup -*- lexical-binding: t; -*-
(with-temp-buffer
  (let ((case-fold-search t)
        (table (copy-case-table (current-case-table)))
        (pattern "\\`z\\'"))
    (set-case-table table)
    (let ((canon (char-table-extra-slot table 1)))
      (prin1
       (list (string-match-p pattern "Q")
             (progn (set-char-table-range canon ?Q ?z)
                    (string-match-p pattern "Q"))
             (let ((case-fold-search nil)) (string-match-p pattern "Q"))
             (string-match-p "\\`z" "Q")
             (progn (set-char-table-range canon ?Q ?q)
                    (string-match-p pattern "Q"))))
      (terpri))))
