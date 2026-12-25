;;; par-regexp-category-program.el --- live category VM semantics -*- lexical-binding: t; -*-
;; These cases cover raw category bits, GNU's translated start fastmap,
;; backtracking/captures, byte8 characters, table replacement and raw mutation.
(defvar par-counters
  (and (fboundp 'nelisp--debug-switch)
       (list (nelisp--debug-switch 87) (nelisp--debug-switch 88))))
(let ((case-fold-search nil))
  (dolist (pattern '("\\cj" "\\Cj" "x\\cj+y" "\\(\\cj+\\)\\cj\\1"
                     "\\(?:\\cj\\|a\\)+?b" "\\cj\\{1,3\\}b" "\\cj*?b"))
    (dolist (subject '("abc" "xあ日本y" "あああ" "ああb" "ab" ""))
      (let ((result (string-match pattern subject)))
        (prin1 (list pattern subject result (and result (match-data t))))
        (terpri)))))
(with-temp-buffer
  (let ((table (make-category-table)) (case-fold-search t))
    (define-category ?q "test category" table)
    (modify-category-entry ?A ?q table)
    (modify-category-entry ?あ ?q table)
    (set-category-table table)
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (dolist (pattern '("\\cq" "\\Cq" "\\cq+a" "x\\cq+y"))
          (dolist (subject '("A" "aA" "あA" "xAAy"))
            (let ((result (string-match pattern subject)))
              (prin1 (list fold pattern subject result (and result (match-data t))))
              (terpri))))))
    ;; Warm the program before changing a live set object and table entries.
    (string-match-p "x\\cqy" "xAy")
    (aset (aref table ?A) ?q nil)
    (prin1 (list 'raw-bit (string-match-p "x\\cqy" "xAy"))) (terpri)
    (modify-category-entry ?z ?q table)
    (prin1 (list 'table-write (string-match-p "x\\cqy" "xzy"))) (terpri)
    (set-category-table (standard-category-table))
    (prin1 (list 'table-switch (string-match-p "x\\cqy" "xzy"))) (terpri)))
(let ((case-fold-search nil))
  (dolist (subject (list (unibyte-string 128 255) (string #x3fff80 #x3fffff)))
    (prin1 (list 'byte8 (string-match "\\Cj+" subject) (match-data t))) (terpri)))
(with-temp-buffer
  (let ((table (make-category-table)))
    (define-category ?q "Byte8 and folded first-map unions" table)
    (dolist (c '(?A #x3fff80 #x3fffff)) (aset table c (make-category-set "q")))
    (set-category-table table)
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (dolist (regexp '("\\cq" "\\(\\cq\\)" "\\(?:\\cq\\|a\\)" "\\cq+"
                          "\\(?:\\cq\\)+?" "\\cq*a" "\\cq?a" "x\\cq"
                          "\\(?:\\cq*\\)*a" "[a-z]\\|\\cq"
                          "\\(\\cq\\|[[:alpha:]]\\)" "\\(\\cq\\|\\sw\\)"))
          (dolist (text (list "A" (unibyte-string 128) (unibyte-string 255)
                             (concat "x" (unibyte-string 128))
                             (string #x3fff80)))
            (let ((result (string-match regexp text)))
              (prin1 (list 'first-map fold regexp (multibyte-string-p text)
                           (append text nil) result (and result (match-data t)))) (terpri))))))))
(with-temp-buffer
  (set-buffer-multibyte nil)
  (let ((table (make-category-table)) (case-fold-search t))
    (define-category ?q "Anchored category bypasses the search fastmap" table)
    (dolist (c '(?A #x3fff80)) (aset table c (make-category-set "q")))
    (set-category-table table)
    (dolist (text (list "A" (unibyte-string 128)))
      (erase-buffer) (insert text) (goto-char 1)
      (let ((result (looking-at "\\(\\cq\\)")))
        (prin1 (list 'anchored-category (append text nil) result
                     (and result (butlast (match-data t))))) (terpri)))))
;; Reusing a category program must follow a replaced live canonical table.
(with-temp-buffer
  (let ((categories (make-category-table))
        (standard (current-case-table))
        (changed (copy-case-table (current-case-table)))
        (case-fold-search t))
    (define-category ?q "Canonical table replacement" categories)
    (aset categories ?K (make-category-set "q"))
    (set-category-table categories)
    (set-case-syntax-pair ?K ?k changed)
    (dolist (table (list standard changed standard))
      (set-case-table table)
      (let ((expected (string-match "\\cq" "Ka")))
        (prin1 (list 'canon-replaced expected (and expected (match-data t)))) (terpri)))))

;; A category retry keeps its registers, and `string-match-p' and a word
;; assertion leave the match data as GNU does.
(let ((case-fold-search t))
  (dolist (row '(("\\cj+" "abc日本語テキストdef") ("\\(\\cj+\\)" "abc日本語テキストdef")
                 ("\\bbar\\b" "x bar!")))
    (prin1 (list 'published (car row) (string-match (car row) (cadr row))
                 (match-data t)))
    (terpri)
    (set-match-data '(7 8))
    (prin1 (list 'predicate (car row) (string-match-p (car row) (cadr row))
                 (string-match-p (car row) "abcdef") (match-data t)))
    (terpri)))
(prin1 (cons 'lisp-counters
             (if par-counters
                 (list (- (nelisp--debug-switch 87) (car par-counters))
                       (- (nelisp--debug-switch 88) (cadr par-counters)))
               '(0 0))))
(terpri)
