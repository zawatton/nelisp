;;; par-regexp-set-classes.el --- Syntax-dependent bracket classes -*- lexical-binding: t; -*-

(defvar parse-sexp-lookup-properties)

(dolist (row '(("[[:space:]]+" "x \t")
               ("[^[:space:]]+" " \tAé ")
               ("[[:space:]b-d!]+" "x!C\tD.")
               ("[^[:space:]b-d!]+" " !Cé.")
               ("[[:word:]!]+" " _É!")
               ("[[:space:][:word:]_]+" ". é_")
               ("[[:space:]]+" "a\u00a0b")
               ("[[:space:]]+" "a\u2003b")))
  (let ((case-fold-search t))
    (set-match-data nil)
    (prin1 (list (string-match (car row) (cadr row)) (match-data t)))
    (terpri)))

(let ((table (copy-syntax-table))
      (case-fold-search t)
      (pattern "\\`[[:space:]0-9]+\\'"))
  (with-syntax-table table
    (let ((before (string-match-p pattern "a7")))
      (modify-syntax-entry ?A " " table)
      (let ((folded (string-match-p pattern "a7"))
            (exact (let ((case-fold-search nil))
                     (string-match-p pattern "a7"))))
        (modify-syntax-entry ?A "w" table)
        (prin1 (list 'syntax-mutation before folded exact
                     (string-match-p pattern "a7")))
        (terpri)))))

(with-temp-buffer
  (insert " \tA7 a9")
  (let ((pattern "[[:space:]a-z0-9]+") (case-fold-search t)
        (parse-sexp-lookup-properties t))
    (goto-char (point-min))
    (prin1
     (list 'native-forward
           (= (if (fboundp 'nelisp--rx-exec)
                  (let ((result (nlre--nat-bsearch-cls pattern nil t)))
                    ;; The first attempt can request a buffer snapshot.
                    (when (eq result t)
                      (setq result (nlre--nat-bsearch-cls pattern nil t)))
                    (if (integerp result) result 0))
                (re-search-forward pattern nil t))
              (point-max))
           (list (match-beginning 0) (match-end 0))))
    (terpri)))

;; GNU's compiled ASCII bitmap survives a raw edit. A different pattern
;; compiles with the new syntax, and modify-syntax-entry invalidates both.
(with-syntax-table (copy-syntax-table)
  (let ((pattern "[[:space:]]") (case-fold-search nil))
    (prin1
     (list 'ascii-cache
           (string-match-p pattern "!")
           (progn (aset (syntax-table) ?! (cons 0 nil))
                  (string-match-p pattern "!"))
           (string-match-p "[[:space:]]+" "!")
           (progn (modify-syntax-entry ?! " ")
                  (string-match-p pattern "!"))))
    (terpri)))

(let ((pattern "[[:space:]0-9]+") (text "é 7") (case-fold-search t))
  (set-match-data nil)
  (prin1
   (list 'native-multibyte-offset
         (if (fboundp 'nelisp--rx-exec)
             (nlre--nat-sm-cls pattern text 1 nil)
           (string-match pattern text 1))
         (match-data t)))
  (terpri))

(with-temp-buffer
  (insert "a7")
  (put-text-property 1 2 'syntax-table (string-to-syntax " "))
  (goto-char (point-min))
  (let ((parse-sexp-lookup-properties t))
    (prin1 (list 'syntax-property-guard
                 (if (fboundp 'nelisp--rx-exec)
                     (let ((entry (nlre--nat-program-cls
                                   "[[:space:]a-z0-9]+" case-fold-search)))
                       (and entry (not (nlre--nat-cls-ensure entry))))
                   (not (null (get-text-property 1 'syntax-table))))))
    (terpri)))

(let ((plain (copy-syntax-table))
      (modified (copy-syntax-table))
      (pattern "[[:space:]0-9]+")
      (case-fold-search nil))
  (modify-syntax-entry ?! " " modified)
  (modify-syntax-entry ?\n " " modified)
  (prin1
   (list 'table-switch
         (with-syntax-table plain
           (string-match-p pattern "!"))
         (with-syntax-table modified
           (string-match pattern "!\n7")
           (match-data t))
         (with-syntax-table plain
           (string-match-p pattern "!"))))
  (terpri))
