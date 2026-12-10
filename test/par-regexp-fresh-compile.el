;;; par-regexp-fresh-compile.el --- Fresh compilation and fallback parity -*- lexical-binding: t; -*-

(defun regexp-fresh-row (label &rest values)
  (prin1 (cons label values))
  (terpri))

(let* ((case-fold-search t)
       (regexp (concat "\\.\\(" (regexp-opt '("el" "elm" "elc" "lisp" "scm"))
                       "\\)-[[:xdigit:]]+\\'")))
  (regexp-fresh-row 'extension (string-match regexp "file.ELM-a19") (match-data t)
                    (string-match regexp "file.ELM-a19x")))

(let ((regexp (copy-sequence "\\(a\\)\\cj+\\'")))
  (regexp-fresh-row 'portable (string-match regexp "za日本語") (match-data t))
  (aset regexp 2 ?b)
  (regexp-fresh-row 'edited-regexp (string-match regexp "za日本語")
                    (string-match regexp "zb日本語") (match-data t)))

(let ((regexp "a b\\'") (search-spaces-regexp (copy-sequence "-+")))
  (regexp-fresh-row 'spaces (string-match-p regexp "za---b"))
  (aset search-spaces-regexp 0 ?=)
  (regexp-fresh-row 'edited-spaces (string-match-p regexp "za---b")
                    (string-match-p regexp "za===b")))

(let ((case-fold-search nil))
  (regexp-fresh-row 'set-maps
                    (string-match-p "[h-j]+\\'" "Jj")
                    (string-match-p "[^h-j]+\\'" "jJ")
                    (let ((case-fold-search t))
                      (list (string-match-p "\\`[h-j]+" "Jj")
                            (string-match-p "\\`[^h-j]+" "jJ")))))

(let ((subjects '("hX" "JX" "aX" "jY" "JY" "aY" "字Y"))
      (variants '((nil "[h-j]+X") (t "[^h-j]+X")
                  (nil "[^h-j]+X") (t "[h-j]+X")
                  (t "[h-j]+Y") (nil "[^h-j]+Y")
                  (t "[^h-j]+Y") (nil "[h-j]+Y"))))
  (regexp-fresh-row
   'packed-set-maps
   (mapcar (lambda (variant)
             (let ((case-fold-search (car variant))
                   (regexp (concat "\\`" (cadr variant) "\\'")))
               (mapcar (lambda (text) (string-match-p regexp text)) subjects)))
           variants)))
