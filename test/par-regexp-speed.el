;;; par-regexp-speed.el --- Regexp compile and match-data parity -*- lexical-binding: t; -*-

;; On NeLisp the prefilter cache is dynamically isolated by the last row.
(defvar nlre--sm-plans)
(defvar nlre--nat-set-maps)
(let ((case-fold-search t)
      (pattern (copy-sequence "\\`abc")))
  (prin1
   (list 'prefilter-after-mutation
         (string-match pattern "abz")
         (progn (aset pattern 4 ?z) (string-match pattern "ABZ"))
         (match-data t)
         (string-match "\\`abc" "ABZ")))
  (terpri))

(dolist (row '(("\\`[[:alnum:]]+\\([0-9]\\)\\1\\'" "aZ99")
               ("[[:digit:]]*?[a-c]+" "x23aBc")
               ("[^B]\\{1,3\\}\\(b\\)\\'" "xAB")
               ("\\_<é\\_>" "é")
               ("\\=ab" "ab" 0)))
  (let ((case-fold-search t))
    (set-match-data nil)
    (prin1 (list 'compiled (apply #'string-match row) (match-data t)))
    (terpri)))

(let ((search-spaces-regexp "-+")
      (case-fold-search nil))
  (prin1 (list 'expanded-space (string-match "abc [0-9]+" "xabc--123")
               (match-data t)))
  (terpri))

(with-temp-buffer
  (insert "abc123")
  (goto-char (point-min))
  (re-search-forward "abc")
  (let ((inhibit-changing-match-data t))
    (prin1
     (list 'inhibit-changing-match-data
           (string-match "\\([[:digit:]]+\\)" "xx123")
           (list (match-beginning 0) (match-end 0))
           (eq (car (last (match-data t))) (current-buffer))
           (string-match "\\`abc" "mismatch")
           (eq (car (last (match-data t))) (current-buffer))))
    (terpri)))

;; A folded suffix can only be rejected by the regexp engine.  It never
;; needs a second cache entry for a case-sensitive or anchored prefilter.
(let ((case-fold-search t)
      (pattern "\\.regexp-speed\\'"))
  (prin1
   (list 'folded-suffix-prefilter
         (if (boundp 'nlre--sm-plans)
             (let ((nlre--sm-plans (make-hash-table :test 'equal)))
               (string-match pattern "a.regexp-speed")
               (not (gethash pattern nlre--sm-plans)))
           (eql (string-match pattern "a.regexp-speed") 1))))
  (terpri))

(let ((case-fold-search nil)
      (pattern "[a-z]+"))
  (prin1
   (list 'shared-ascii-set-map
         (if (fboundp 'nelisp--rx-exec)
             (let* ((ast (aref (nlre--compiled-pattern pattern) 0))
                    (node (nth 1 (car (nlre--seq-nodes ast))))
                    (nlre--nat-set-maps nil))
               (eq (nlre--nat-set-map node) (nlre--nat-set-map node)))
           (eql (string-match-p pattern "123abc") 3))))
  (terpri))
