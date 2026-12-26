;;; par-intl2-width.el --- char-width, string-width, truncation over all of Unicode -*- lexical-binding: t; -*-

(defun par-intl2-hash (x) (substring (md5 (format "%S" x)) 0 10))

(defun par-intl2-widths (label)
  (let ((i 0))
    (while (< i #x110000)
      (let (l (j 0))
        (while (< j #x1000) (push (char-width (+ i j)) l) (setq j (1+ j)))
        (princ (format "W %s %x %s\n" label i (par-intl2-hash (nreverse l)))))
      (setq i (+ i #x1000)))))

(par-intl2-widths 'default)

(defvar par-intl2-strings
  (list "" "abc" "日本語テキスト" "a\tb\nc" (string #x300 ?a #x301) "👨‍👩‍👧" "한글"
        (string #x3fff80 ?x #x80 1 127) "ｱｲｳ…—" "e\u0301e\u0301e\u0301" "中a中a中"
        (propertize "abcdef" 'display "XXXXX") (propertize "abc" 'invisible t)))

(dolist (s par-intl2-strings)
  (princ (format "%S %S %S\n" s (string-width s)
                 (condition-case e (string-width s 1 2) (error (car e)))))
  (let (r)
    (dolist (n '(0 1 2 3 4 5 8 20))
      (dolist (args '((nil nil nil) (0 ?. nil) (1 nil "…") (0 ?\s t) (0 nil t)
                      (2 ?_ "..>") (0 nil "")))
        (push (condition-case e
                  (apply #'truncate-string-to-width s n args)
                (error (car e)))
              r)))
    (setq r (nreverse r))
    (princ (format "T %S %s %S\n" s (par-intl2-hash r) (seq-take r 14))))
  (princ (format "F %S\n" (list (format "%-8s|" s) (format "%8s|" s)
                                (format "%.3s|" s) (format "%-8.3S|" s))))
  (with-temp-buffer
    (insert s "xyz")
    (let (r)
      (dolist (col '(0 1 2 3 5 9))
        (goto-char (point-min))
        (push (list (move-to-column col) (point) (current-column)) r))
      (princ (format "C %S\n" (nreverse r))))))

(dolist (v '(3 6 8))
  (let ((tab-width v))
    (princ (format "%S %S\n" (string-width "a\tb\tc")
                   (truncate-string-to-width "a\tbcdef" 5)))))
(let ((ctl-arrow nil))
  (princ (format "%S %S\n" (char-width 1) (string-width (string 1 2)))))

(dolist (env '("Japanese" "Chinese-GB" "Chinese-BIG5" "Korean" "Chinese-EUC-TW"
               "Thai" "UTF-8" "English"))
  (set-language-environment env)
  (princ (format "E %s %S\n" env
                 (mapcar #'char-width
                         (list ?… ?α ?① ?■ ?日 ?a ?Ａ ?­ ?° ?§ #x2500 #x0e34))))
  (par-intl2-widths env))

;;; par-intl2-width.el ends here
