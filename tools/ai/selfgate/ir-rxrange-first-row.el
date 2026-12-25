;;; ir-rxrange-first-row.el --- First folded wide-range search -*- lexical-binding: t; -*-
(defun selfgate-rxrange-first (n)
  "Measure the first search, including compilation of one new wide range."
  (with-temp-buffer
    (let ((case-fold-search t) (matches 0))
      (dotimes (_ 200) (insert "あ点検ab 12 会議\n"))
      (dotimes (_ n)
        (goto-char 1)
        (while (re-search-forward "[一-龠]+[0-9０-９]*" nil t)
          (setq matches (1+ matches))))
      (when (and (> n 0) (/= matches (* n 400)))
        (error "First-search range matches: %S" matches))
      (setq selfgate-sink matches)))
  (princ "RXRANGE-FIRST-COMPLETE\n"))
