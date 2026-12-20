;;; par-syntax-map-switch.el --- searches across several syntax tables -*- lexical-binding: t; -*-

(defun par-sms-probe (table text)
  "Return the \\sw+ and \\_< match lengths of TEXT under TABLE."
  (with-temp-buffer
    (insert text)
    (with-syntax-table table
      (goto-char 1)
      (list (and (looking-at "\\sw+") (- (match-end 0) (match-beginning 0)))
            (and (looking-at "\\(?:\\s_\\|\\sw\\)+") (match-end 0))
            (and (looking-at "[[:alpha:]_]+") (match-end 0))
            (and (re-search-forward "\\_<[a-z_]+\\_>" nil t) (match-end 0))))))

(let* ((a (copy-syntax-table)) (b (copy-syntax-table)) (c (make-syntax-table a))
       (text "ab_cd-ef gh"))
  (modify-syntax-entry ?_ "w" b)
  (modify-syntax-entry ?- "w" c)
  (dotimes (_ 2)
    (prin1 (list (par-sms-probe a text) (par-sms-probe b text) (par-sms-probe c text)
                 (par-sms-probe a text) (par-sms-probe b text)))
    (terpri))
  ;; Modify the current table, a saved table and the parent between searches.
  (modify-syntax-entry ?_ "w" a)
  (prin1 (list (par-sms-probe a text) (par-sms-probe b text) (par-sms-probe c text)))
  (terpri)
  (modify-syntax-entry ?- "_" a)
  (prin1 (list (par-sms-probe c text) (par-sms-probe a text) (par-sms-probe b text)))
  (terpri)
  (modify-syntax-entry ?- "w" b)
  (prin1 (list (par-sms-probe b text) (par-sms-probe a text) (par-sms-probe c text)))
  (terpri)
  ;; Raw writes (char-table epoch) on the saved and the parent table.
  (aset b ?_ '(1))
  (prin1 (list (par-sms-probe a text) (par-sms-probe b text) (par-sms-probe c text)))
  (terpri)
  (aset a ?- '(2))
  (prin1 (list (par-sms-probe c text) (par-sms-probe b text) (par-sms-probe a text)))
  (terpri))

;; More tables than any small cache holds, visited twice in two orders.
(let ((tables nil) (text "x_y-z.w"))
  (dotimes (i 9)
    (let ((tb (copy-syntax-table)))
      (modify-syntax-entry (aref "_-.xyzw!" (% i 8)) "w" tb)
      (when (= i 8) (modify-syntax-entry ?_ "." tb))
      (push tb tables)))
  (setq tables (nreverse tables))
  (dotimes (round 2)
    (prin1 (mapcar (lambda (tb) (par-sms-probe tb text))
                   (if (= round 0) tables (reverse tables))))
    (terpri)))

;; Switching in a loop with the matches kept between switches.
(with-temp-buffer
  (insert "a_b c-d")
  (let ((u (copy-syntax-table)) (v (copy-syntax-table)) (out nil))
    (modify-syntax-entry ?_ "w" u)
    (modify-syntax-entry ?- "w" v)
    (dotimes (i 6)
      (with-syntax-table (if (= 0 (% i 2)) u v)
        (goto-char 1)
        (looking-at "\\sw+")
        (push (list (match-end 0) (progn (goto-char 5) (looking-at "\\sw+") (match-end 0))) out)))
    (prin1 (nreverse out))
    (terpri)))

;; Case tables do not disturb the syntax maps.
(let ((u (copy-syntax-table)))
  (modify-syntax-entry ?_ "w" u)
  (with-temp-buffer
    (insert "AB_cd ab_CD")
    (let ((out nil))
      (dolist (fold '(t nil t))
        (let ((case-fold-search fold))
          (with-syntax-table u (goto-char 1) (push (and (re-search-forward "\\sw+ \\sw+" nil t) (match-end 0)) out))
          (goto-char 1) (push (and (re-search-forward "ab\\sw*cd" nil t) (match-end 0)) out)))
      (prin1 (nreverse out))
      (terpri))))
