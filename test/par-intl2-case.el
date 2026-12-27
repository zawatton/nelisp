;;; par-intl2-case.el --- case conversion, special casing, titlecase -*- lexical-binding: t; -*-

(defun par-intl2-hash (x) (substring (md5 (format "%S" x)) 0 10))

;; Every character: the three conversions, and what `char-equal' folds.
(let ((i 0))
  (while (< i #x110000)
    (let (up down cap (j 0))
      (while (< j #x800)
        (let ((c (+ i j)))
          (push (upcase c) up)
          (push (downcase c) down)
          (push (capitalize c) cap))
        (setq j (1+ j)))
      (unless (equal (list up down cap) (list nil nil nil))
        (princ (format "C %x %s %s %s\n" i (par-intl2-hash up)
                       (par-intl2-hash down) (par-intl2-hash cap)))))
    (setq i (+ i #x800))))

;; Special casing: every cased character inside a string.
(defun par-intl2-case-row (s)
  (list (upcase s) (downcase s) (capitalize s) (upcase-initials s)))

(let ((i 0))
  (while (< i #x20000)
    (let (l (j 0))
      (while (< j #x400)
        (let ((c (+ i j)))
          (unless (and (>= c #xd800) (< c #xe000))
            (push (par-intl2-case-row (string c ?a c ?\s c)) l)))
        (setq j (1+ j)))
      (princ (format "S %x %s\n" i (par-intl2-hash (nreverse l)))))
    (setq i (+ i #x400))))

(dolist (s '("" "hello world" "HELLO-WORLD foo_bar" "ß ﬁ ﬂ ﬀ ŉ ǰ ΐ և" "Σ ΣΑΣ ΟΔΟΣ. ΑΒΓ Σ" "ΣΣ" "aΣ Σa aΣ1 Σ'"
             "İıIi" "ǅǆǄ ǈ ǋ ǲ" "ᾳ ᾼ ῳ" "don't o'neil x2y 3rd" "éCOLE ÉCOLE" "привет МИР"
             "աբգ ԱԲԳ" "ｆｕｌｌ ＷＩＤＴＨ" "𐐨𐐀 𞤢" "a\u0307B" "DŽ Lj" "\351x" "word.word,word;word" "123abc ABC123"))
  (princ (format "%S %S\n" s (par-intl2-case-row s))))

(dolist (s (list "\xe9\x41" (unibyte-string 97 233 66) (string #x3fffe9 ?a)))
  (princ (format "%S\n" (mapcar (lambda (x) (append x nil)) (par-intl2-case-row s)))))

(dolist (s '("hello WORLD ß ﬁsh ΟΔΟΣ" "o'neil don't"))
  (with-temp-buffer
    (dolist (f (list #'upcase-region #'downcase-region #'capitalize-region
                     #'upcase-initials-region))
      (erase-buffer)
      (insert s)
      (funcall f (point-min) (point-max))
      (princ (format "R %S %d\n" (buffer-string) (point))))
    (dolist (f (list #'upcase-word #'downcase-word #'capitalize-word))
      (erase-buffer)
      (insert s)
      (goto-char 3)
      (funcall f 2)
      (princ (format "W %S %d\n" (buffer-string) (point))))))

;; The tables themselves.
(let ((table (current-case-table)) l)
  (dotimes (c #x600)
    (push (list (aref table c)
                (aref (char-table-extra-slot table 0) c)
                (aref (char-table-extra-slot table 1) c)
                (aref (char-table-extra-slot table 2) c))
          l))
  (princ (format "table %s\n" (par-intl2-hash (nreverse l)))))

;; Case folding in searching and comparing.
(let ((case-fold-search t) r)
  (dolist (pair '(("σ" "Σ") ("ς" "Σ") ("σ" "ς") ("ǅ" "ǆ") ("ǅ" "Ǆ") ("ß" "ẞ") ("i" "İ") ("I" "ı")
                  ("é" "É") ("ﬁ" "FI") ("k" "\u212a") ("å" "\u212b") ("µ" "μ") ("ſ" "s")))
    (push (list pair
                (and (string-match-p (car pair) (cadr pair)) t)
                (char-equal (aref (car pair) 0) (aref (cadr pair) 0))
                (string-prefix-p (car pair) (cadr pair) t)
                (eq t (compare-strings (car pair) nil nil (cadr pair) nil nil t))
                (string-collate-equalp (car pair) (cadr pair) nil t)
                (string-equal-ignore-case (car pair) (cadr pair)))
          r))
  (dolist (x (nreverse r)) (princ (format "%S\n" x))))

(require 'titlecase nil t)
(dolist (s '("the quick brown fox of the year" "a tale: of two cities" "iPhone and the NASA"
             "ǆungla and ﬁsh"))
  (princ (format "%S %S\n" (capitalize s) (upcase-initials s))))

;; Language environments that change the rules.
(dolist (env '("Turkish" "Dutch" "Lithuanian" "Greek" "English"))
  (set-language-environment env)
  (with-temp-buffer
    (princ (format "%s %S %S %S %S\n" env
                   (mapcar #'par-intl2-case-row '("iIıİ" "ijsland IJ" "i̇ J̇"))
                   (upcase ?i) (downcase ?I) (capitalize "ijs")))))

;;; par-intl2-case.el ends here
