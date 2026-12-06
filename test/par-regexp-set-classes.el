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
  (insert "abx cd")
  (put-text-property 3 4 'syntax-table (string-to-syntax " "))
  (put-text-property 4 5 'syntax-table (string-to-syntax "w"))
  (dolist (parse-sexp-lookup-properties '(nil t))
    (dolist (pattern '("[[:space:]]" "[[:word:]]" "[^[:space:]]"
                       "\\s-" "\\sw" "\\w" "\\W" "\\_<" "\\_>"
                       "\\b" "\\B" "\\<" "\\>"))
      (goto-char 3)
      (let* ((forward (re-search-forward pattern nil t))
             (span (and forward (butlast (match-data t)))))
        (goto-char 3)
        (let ((anchored (looking-at pattern)))
          (goto-char 6)
          (let ((backward (re-search-backward pattern nil t)))
            (prin1 (list parse-sexp-lookup-properties pattern span
                         (and anchored t) backward))
            (terpri))))))
  ;; Restriction edges still provide the correct boundary context.
  (let ((parse-sexp-lookup-properties t))
    (save-restriction
      (narrow-to-region 3 5)
      (goto-char (point-min))
      (prin1 (list 'narrowed-syntax (looking-at "\\s-")
                   (re-search-forward "\\sw" nil t)))
      (terpri)))
  ;; A face interval cannot influence the class of otherwise unchanged text.
  (set-text-properties 3 5 '(face bold))
  (let ((parse-sexp-lookup-properties t))
    (goto-char 3)
    (prin1 (list 'face-only (looking-at "\\sw") (re-search-forward "\\s-" nil t)))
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

;; A probe for the entire short literal must also honor case, bounds and
;; mismatches after the first byte.
(dolist (case-fold-search '(nil t))
  (dolist (text '("bar" "BaR" "ba" "abaz" "日本BaR" "先bar"))
    (let ((start (string-match "bar" text)))
      (prin1 (list 'short-literal case-fold-search text start
                   (and start (match-data t))))
      (terpri))))
(with-temp-buffer
  (insert "abAr")
  (let ((case-fold-search t))
    (goto-char 1)
    (prin1 (list 'literal-bound (re-search-forward "bar" 4 t)
                 (re-search-forward "bar" 5 t)
                 (butlast (match-data t))))
    (terpri)))
(with-temp-buffer
  (let ((table (copy-syntax-table))
        (parse-sexp-lookup-properties t))
    (modify-syntax-entry ?日 " " table)
    (insert "a日x")
    (put-text-property 2 3 'syntax-table table)
    (goto-char 1)
    (prin1 (list 'syntax-table-property (re-search-forward "\\s-" nil t)
                 (re-search-forward "\\sw" nil t)))
    (terpri)))
(let ((parse-sexp-lookup-properties t)
      (subject (propertize "xx" 'syntax-table (string-to-syntax "."))))
  (prin1 (list 'string-syntax-property
               (string-match-p "\\w" subject) (string-match-p "\\s." subject)
               (string-match-p "[[:word:]]" subject)))
  (terpri))
