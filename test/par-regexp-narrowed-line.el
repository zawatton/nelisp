;;; par-regexp-narrowed-line.el --- looking-at in a large narrowed region -*- lexical-binding: t; -*-
;; In a narrowed region over 16384 characters `looking-at' after an edit
;; matches on point's line only.  The results must not differ from GNU for
;; any regexp, position or narrowing, and such a loop must not copy the region.

(defun par-nline-try (regexp)
  (condition-case err
      (let ((value (looking-at regexp)))
        (list value (and value (match-data t))))
    (error (car err))))

(defun par-nline-run (label multibyte lines-before)
  (with-temp-buffer
    (unless multibyte (set-buffer-multibyte nil))
    (dotimes (_ lines-before) (insert "filler line of words ;; and more\n"))
    (let ((mark (point)))
      (insert "alpha beta_1 ;;; gamma\n"
              "   \t \n"
              "\n"
              (if multibyte "éé€ É caf\u00e9;; naïve\n" "ee E cafe;; naive\n")
              "aaab ab AbAb   \n"
              "(x y)\t\n")
      (let ((long (point)))
        (insert (make-string 5000 ?x) " tail\n")
        (dotimes (_ 600) (insert "trailing filler line ;; words\n"))
        (dolist (narrowing (list (cons (+ mark 2) (- (point-max) 3))
                                 (cons mark (+ long 9))
                                 (cons (- mark 40) (+ mark 60))
                                 (cons (- mark 40) (+ mark 24))
                                 (cons 1 (+ mark 15))))
          (widen)
          (narrow-to-region (car narrowing) (cdr narrowing))
          (dolist (fold '(nil t))
            (dolist (regexp '("$" "^" "\\`" "\\'" "\\=" "\\b" "\\_<" "\\_>" "\\<" "\\>"
                              "x$" "^;+ *" "[ \t]*$" " *" ";+ *" "\\(a*\\)\\(b\\)?$"
                              "[^\n]*" "[^;]*" ".*?$" "\\(?:ab\\|a\\)*$" "é+" "[é€ ]+" "A+B"
                              "\\=a+" "\\`a*" "a*\\'" "\\s-*\\_<" "\\sw+" "[[:alpha:]]+"
                              "[[:space:]]*" "\\w+\\b" "filler\\(?: line\\)?" "x+ tail"))
              (let ((out nil))
                (dolist (position (list (point-min) (1+ (point-min))
                                        mark (+ mark 5) (+ mark 13) (+ mark 22) (+ mark 23)
                                        (+ mark 24) (+ mark 28) (+ mark 29) (+ mark 30)
                                        (+ mark 34) (+ mark 41) (+ mark 52) (+ mark 59)
                                        long (+ long 4990) (1- (point-max)) (point-max)))
                  (when (and (>= position (point-min)) (<= position (point-max)))
                    ;; An edit drops any remembered copy of the region.
                    (goto-char (point-min))
                    (insert "q")
                    (delete-char -1)
                    (goto-char position)
                    (let ((case-fold-search fold))
                      (push (list position (par-nline-try regexp)) out))))
                (princ (format "%s %S %s %S %S\n" label narrowing fold regexp
                               (nreverse out)))))))))))

(par-nline-run "multibyte" t 600)
(par-nline-run "unibyte" nil 600)

;; An edit and `looking-at' loop over a large narrowed region does not copy it.
(with-temp-buffer
  (dotimes (i 900) (insert (format ";; comment line %d é  \n" i)))
  (narrow-to-region 3 (- (point-max) 4))
  (when (boundp 'nlre--nat-narrow-memo)
    (setq nlre--nat-narrow-memo nil nlre--nat-narrow-seen nil))
  (goto-char (point-min))
  (let ((count 0))
    (while (< (point) (- (point-max) 40))
      (forward-line 1)
      (insert " ")
      (when (looking-at ";+ *") (setq count (1+ count)))
      (when (looking-at "[ \t]*$") (setq count (1+ count))))
    (princ (format "loop %d %d\n" count (point))))
  (princ (format "region copied %S\n"
                 (and (boundp 'nlre--nat-narrow-memo) nlre--nat-narrow-memo t))))

;; Repeated matches without an edit move to the region copy after a few.
(with-temp-buffer
  (dotimes (i 900) (insert (format ";; comment line %d é  \n" i)))
  (narrow-to-region 3 (- (point-max) 4))
  (goto-char (point-min))
  (forward-line 5)
  (let ((out nil))
    (dotimes (_ 14)
      (push (and (looking-at "\\(;+\\) *") (match-data t)) out))
    (princ (format "repeat %S\n" out))))
;;; par-regexp-narrowed-line.el ends here
