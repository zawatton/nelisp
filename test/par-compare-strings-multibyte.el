;;; par-compare-strings-multibyte.el --- compare-strings on multibyte text  -*- lexical-binding: t; -*-
;; Every pair of texts with the difference at each place of an eight-byte word,
;; characters of one to five bytes, raw-byte characters and mixed unibyte text.
(let* ((raw (string (unibyte-char-to-multibyte 200)))
       (raw2 (string (unibyte-char-to-multibyte 255)))
       (big (string #x1fffff)) (bigger (string #x200000))
       (marks (list "" "a" "z" "é" "ê" "あ" "い" "語" "😀" raw raw2 big bigger))
       (h 0) (n 0))
  (dolist (k '(0 1 2 3 4 5 6 7 8 9 15 16 17))
    (dolist (lead (list (make-string k ?x) (make-string k ?あ) (concat (make-string k ?b) "é")))
      (dolist (x marks)
        (dolist (y marks)
          (dolist (tail '("" "q" "漢字abc"))
            (let ((r (compare-strings (concat lead x tail) nil nil (concat lead y tail) nil nil)))
              (setq n (1+ n) h (logand (+ (* h 31) (if (eq r t) 7 (+ r 1000))) #xfffffff))))))
      (princ (format "%d %S %d %d\n" k lead n h))))
  (dolist (pair (list (cons "あ" "あ") (cons "あい" "あう") (cons "あう" "あい") (cons "あ" "あい") (cons "あい" "あ")
                      (cons raw "語") (cons "語" raw) (cons raw raw2) (cons raw2 raw) (cons raw big) (cons bigger raw)
                      (cons "é" "\351") (cons raw "\310") (cons "" "あ") (cons "あ" "")))
    (princ (format "%S %S %S %S\n"
                   (compare-strings (car pair) nil nil (cdr pair) nil nil)
                   (compare-strings (car pair) 0 nil (cdr pair) 0 nil)
                   (compare-strings (car pair) nil nil (cdr pair) nil nil t)
                   (compare-strings (concat "x" (car pair)) 1 nil (cdr pair) nil 5000)))))
