;;; plain patterns searched in buffers whose case table maps ASCII to wide characters -*- lexical-binding: t; -*-
;; GNU searches them as strings: pattern and text are both translated.
(let ((second (copy-case-table (standard-case-table))) (third (copy-case-table (standard-case-table))))
 (set-case-syntax-pair ?Z ?é second) (aset third ?x ?x) (aset third ?か ?か) (aset third ?x ?か) (dotimes (i 3) (set-char-table-extra-slot third i nil))
 (dolist (tb (list second third))
  (with-temp-buffer (insert "ab zzz é zz xか かx x Z é日") (set-case-table tb) (let ((case-fold-search t))
   (dolist (re (list "zzz" "z" "é" "Z" "x" "か" "xか" "かx" " x" "x " (string-to-multibyte "zzz") (string-to-multibyte "x") "é日" "z+" "xx?" "\\(x\\)"))
    (prin1 (list re (multibyte-string-p re)))
    (dolist (cnt '(1 2)) (set-match-data '(1 1)) (goto-char 1) (prin1 (let ((r (re-search-forward re nil t cnt))) (list r (and r (butlast (match-data t)))))) (set-match-data '(1 1)) (goto-char (point-max)) (prin1 (let ((r (re-search-backward re nil t cnt))) (list r (and r (butlast (match-data t)))))))
    (goto-char 4) (prin1 (looking-at re)) (prin1 (string-match re "ab zzz é zz xか かx x Z é日")) (terpri))))))
t
