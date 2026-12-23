;;; par-rxcls1.el --- Native regexp classes and live character tables -*- lexical-binding: t; -*-

(defun par-rxcls1-report (label operation)
  (let ((result (condition-case err
                    (funcall operation)
                  (error (car err)))))
    (prin1 (list label result (point) (mapcar (lambda (slot)
                                      (if (bufferp slot) (eq slot (current-buffer)) slot))
                                    (match-data t))))
    (terpri)))

(defun par-rxcls1-search (regexp)
  (goto-char (point-min))
  (par-rxcls1-report
   (list regexp 'forward) (lambda () (re-search-forward regexp nil t)))
  (goto-char (point-max))
  (par-rxcls1-report
   (list regexp 'backward) (lambda () (re-search-backward regexp nil t)))
  (goto-char (point-min))
  (par-rxcls1-report (list regexp 'anchored) (lambda () (looking-at regexp))))

(with-temp-buffer
  (insert "あん日本語 word ꞵ Ω。い ７ _語\n")
  (dolist (regexp '("\\w+" "\\<" "\\_<" "\\cj+" "\\c|" "[[:alnum:]]"
                    "[あ-ん]+" "\\([あ-ん]+\\)日" "[^あ-ん]+" "[あ-おん]+" "[あ-ん]\\{2,3\\}"))
    (par-rxcls1-search regexp))
  (let ((case-fold-search nil))
    (par-rxcls1-search "[あ-ん]+")
    (par-rxcls1-search "[[:alnum:]]"))
  (save-restriction
    (narrow-to-region 2 (1- (point-max)))
    (par-rxcls1-search "[ \t]\\|\\c|.\\|.\\c|")
    (par-rxcls1-search "\\( [ \t]*\\)\\(\\c|\\)?"))
  (goto-char (point-min))
  (looking-at "[あ-ん]+")
  (par-rxcls1-report 'miss (lambda () (re-search-forward "[ぬ-ね]+" 3 t)))
  (par-rxcls1-report 'failed (lambda () (re-search-forward "[ぬ-ね]+" 3)))
  (let ((inhibit-changing-match-data t))
    (par-rxcls1-report 'inhibited (lambda () (re-search-forward "\\cj+" nil t))))
  (goto-char (point-min))
  (par-rxcls1-report 'backward-bound (lambda () (re-search-backward "\\c|" 3 t))))

(let ((table (copy-category-table)))
  (with-temp-buffer
    (insert "aあb")
    (set-category-table table)
    (par-rxcls1-search "\\c|")
    ;; GNU's cached ASCII search fastmap is independent of the live
    ;; consuming check. Exercise an ASCII edit with an anchored match.
    (modify-category-entry ?a ?| table)
    (goto-char (point-min))
    (par-rxcls1-report 'ascii-category-added (lambda () (looking-at "\\c|")))
    (aset (aref table ?a) ?| nil)
    (par-rxcls1-report 'ascii-category-cleared (lambda () (looking-at "\\c|")))
    (modify-category-entry ?あ ?| table t)
    (par-rxcls1-search "\\c|")
    (with-temp-buffer
      (insert "aあb")
      (par-rxcls1-search "\\c|"))
    (modify-category-entry ?あ ?| table)
    (par-rxcls1-search "\\c|")
    (goto-char (point-min))
    (par-rxcls1-report 'string-category (lambda () (string-match "\\C|+" "あb")))))

(with-temp-buffer
  (insert "abc")
  (let ((case-fold-search nil)
        (table (copy-category-table)))
    (modify-category-entry ?b ?j table)
    (set-category-table table)
    (par-rxcls1-search "\\cj+")))

(with-temp-buffer
  (insert "ああい")
  (let ((table (copy-syntax-table)))
    (set-syntax-table table)
    (par-rxcls1-search "\\w+")
    (modify-syntax-entry ?あ "." table)
    (par-rxcls1-search "\\w+")
    (aset table ?あ (cons 3 nil))
    (par-rxcls1-search "\\_<")
    (setcar (aref table ?あ) 2)
    (par-rxcls1-search "\\w+")
    (let ((parse-sexp-lookup-properties t))
      (put-text-property 1 2 'syntax-table (cons 1 nil))
      (par-rxcls1-search "\\w+"))))

(with-temp-buffer
  (insert "あん")
  (goto-char (point-min))
  (let ((old (symbol-function 'looking-at))
        (observer (lambda (&rest _) (princ "advised\n"))))
    (unwind-protect
        (progn
          (advice-add 'looking-at :before observer)
          (par-rxcls1-report 'advice (lambda () (looking-at "[あ-ん]+")))
          (advice-remove 'looking-at observer)
          (fset 'looking-at (lambda (&rest _) 'redefined))
          (par-rxcls1-report 'definition (lambda () (looking-at "[あ-ん]+"))))
      (fset 'looking-at old))))

(when (fboundp 'nlre--nat-looking-at-program)
  (with-temp-buffer
    (insert "あん")
    (goto-char (point-min))
    (let ((table (copy-syntax-table)))
      (set-syntax-table table)
      (unless (eq (nlre--nat-looking-at-program "\\w+") 'yes)
        (error "Wide syntax lookup declined"))
      (modify-syntax-entry ?あ "." table)
      (unless (null (nlre--nat-looking-at-program "\\w+"))
        (error "Wide syntax cache retained a changed entry"))
      (aset table ?あ (cons 2 nil))
      (unless (eq (nlre--nat-looking-at-program "\\w+") 'yes)
        (error "Wide syntax cache retained a replaced entry"))
      (setcar (aref table ?あ) 1)
      (unless (null (nlre--nat-looking-at-program "\\w+"))
        (error "Wide syntax cache retained a changed cons")))
    (unless (eq (nlre--nat-looking-at-program "[あ-おん]+") 'yes)
      (error "Compound wide range declined"))
    (unless (equal (match-data t) (list 1 3 (current-buffer)))
      (error "Compound wide range lost the second interval"))))
