;;; par-regexp-bitmap-admission.el --- Keep syntax bitmap programs native -*- lexical-binding: t; -*-
(dolist (regexp '("[_[:alpha:]][_[:word:]]*"
                  "\\_<def[[:space:]]+\\([_[:alpha:]][_[:word:]]*\\)"))
  (with-temp-buffer
    (insert "def _name42\n")
    (let ((case-fold-search nil))
      (when (fboundp 'nlre--nat-program-cls)
        (let ((entry (nlre--nat-program-cls regexp nil)))
          (unless (and entry (/= 0 (logand (aref (car entry) 8) 64)))
            (error "Syntax bitmap program declined: %s" regexp))))
      (goto-char 1)
      (let ((answer (re-search-forward regexp nil t)))
        (prin1 (list regexp answer (match-data t)))
        (terpri)))))

;; Native string matches return either an integer span, nil, or a decline.
;; Keep publication identical for a whole match, groups, misses and fallback.
(dolist (spec '(("bar" "/usr/share/foo/bar.el")
                ("\\.elc\\'" "foo.elc")
                ("\\`[a-z]+-\\([0-9]+\\)\\.\\(el\\|elc\\)\\'" "foo-12.elc")
                ("missing" "foo") ("\\(a\\).*\\1" "aba")))
  (let ((case-fold-search t))
    (set-match-data nil)
    (let ((answer (string-match (car spec) (cadr spec))))
      (prin1 (list answer (match-data t)))
      (terpri))))
