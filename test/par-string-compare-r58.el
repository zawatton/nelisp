;;; par-string-compare-r58.el --- whole-string and range comparison parity -*- lexical-binding: t; -*-

(let* ((ascii (make-string 80 ?a))
       (han (make-string 80 ?漢))
       (raw (unibyte-string 169))
       (raw-wide (string-to-multibyte raw)))
  (prin1
   (list (compare-strings ascii 0 nil (copy-sequence ascii) 0 nil)
         (compare-strings han nil nil (copy-sequence han) 0 nil)
         (compare-strings (concat han "字") 0 nil (concat han "一") 0 nil)
         (compare-strings (concat han raw) 0 nil (concat han "©") 0 nil)
         (compare-strings raw nil nil raw-wide nil nil)
         (compare-strings (concat "x" han "y") 1 -1 han 0 nil)
         (compare-strings "abc" 0 nil "ABC" 0 nil t)))
  (terpri))
