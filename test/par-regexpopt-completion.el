;;; par-regexpopt-completion.el --- Completion and regexp consumers -*- lexical-binding: t; -*-

(require 'regexp-opt)
(require 'rx)

(defun par-regexpopt-row (name value)
  (prin1 (list name value))
  (terpri))

(let ((completion-ignore-case t))
  (par-regexpopt-row
   'case-fold
   (list (try-completion "f" '("Foo" "food"))
         (try-completion "ca" '("CAT" "cat"))
         (try-completion "foo" '("Foo" "FOO"))
         (all-completions "a" '("Ab" "aC" "b"))
         (test-completion "ALPHA" '("Alpha"))
         (test-completion "NIL" '(nil "NIL")))))

(let* ((completion-ignore-case nil)
       (seen nil)
       (predicate (lambda (entry) (push (car entry) seen) (cdr entry)))
       (table '(("abc" . 1) ("abd" . 2) ("ab" . 3))))
  (par-regexpopt-row
   'alist
   (list (try-completion "ab" table predicate)
         (reverse seen)
         (all-completions "ab" table predicate)
         (test-completion "abd" table predicate)
         (test-completion "ab" '(("ab") ("ab" . accepted)) predicate))))

(let* ((table (list "alpha" "albert"))
       (predicate (lambda (name)
                    (when (equal name "alpha") (setcdr table nil))
                    t)))
  (par-regexpopt-row 'saved-tail (all-completions "al" table predicate)))

(let* ((wide "é")
       (raw (unibyte-string 233))
       (byte8 (string-to-multibyte raw))
       (table (list "é-wide" (cons (concat raw "-raw") nil)
                    (concat byte8 "-byte8") "" "😀face" "z"))
       (completion-ignore-case nil)
       (completion-regexp-list nil))
  (par-regexpopt-row
   'single-wide-prefix
   (mapcar (lambda (prefix)
             (mapcar #'string-to-list (all-completions prefix table)))
           (list wide raw byte8 "😀" "界"))))

(let* ((prefix (unibyte-string 233))
       (predicate (lambda (_name) (aset prefix 0 246) t))
       (completion-ignore-case nil)
       (completion-regexp-list nil))
  (par-regexpopt-row
   'predicate-mutates-wide-prefix
   (mapcar #'string-to-list
           (all-completions prefix (mapcar (lambda (ch) (unibyte-string ch ?x))
                                           '(233 233 246))
                            predicate))))

(let* ((table (make-hash-table :test 'equal))
       (completion-ignore-case t)
       (predicate (lambda (_key value) value)))
  (puthash "Alpha" 'accepted table)
  (puthash "also" nil table)
  (par-regexpopt-row
   'hash-table
   (list (try-completion "al" table predicate)
         (all-completions "al" table predicate)
         (test-completion "ALPHA" table predicate))))

(let ((table (obarray-make))
      (completion-ignore-case t))
  (intern "Alpha" table)
  (intern "also" table)
  (let ((predicate (lambda (symbol)
                     (and (equal (symbol-name symbol) "Alpha") 'accepted))))
    (par-regexpopt-row
     'obarray
     (list (try-completion "al" table predicate)
           (all-completions "al" table predicate)
           (test-completion "ALPHA" table predicate)))))

(let* ((words '("delta" "delta" "dem" "a" "]" "-" "^" "é" "f" "g" "h"))
       (original (copy-sequence words)))
  (par-regexpopt-row
   'paren-and-keep-order
   (list (mapcar (lambda (paren) (regexp-opt words paren))
                 '(words symbols nil))
         (equal words original)
         (sort '((2 . a) (1 . b) (2 . c) (1 . d)) :key #'car))))

(par-regexpopt-row 'rx-mapcar (rx-to-string '(seq "ab" "." "c" "de") t))

(let ((case-fold-search nil))
  (par-regexpopt-row
   'match-data
   (list (string-match "\\(ab\\)\\(c\\)?" "xabc")
         (match-data t)
         (string-match "missing" "xabc")
         (match-data t)
         (string-match "ab" "xabc" nil t)
         (match-data t)
         (string-match "ab" "xabc")
         (match-data t)
         (string-match "ab" "éabc")
         (match-data t))))

(let ((case-fold-search nil))
  (par-regexpopt-row
   'unanchored-literal
   (if (fboundp 'nlre--sm-quick)
       (let ((span (nlre--sm-quick "ab" "xabc")))
         (and (fixnump span) (aref (nlre--caps-vector span) 0)))
     (when (string-match "ab" "xabc")
       (cons (match-beginning 0) (match-end 0))))))

(let ((original (symbol-function 'concat)) (calls 0) result)
  (unwind-protect
      (progn
        (fset 'concat (lambda (&rest args)
                        (setq calls (1+ calls))
                        (apply original args)))
        (setq result (reverse "aé界ézö界éz")))
    (fset 'concat original))
  (par-regexpopt-row
   'reverse-string
   (list result (<= calls 1)
         (text-properties-at 1 (reverse (propertize "aé界" 'face 'bold))))))

(let* ((cache-refresh 'emacs-char-table--owner-refresh-ascii-cache)
       (original (and (fboundp cache-refresh) (symbol-function cache-refresh)))
       (table (make-char-table 'par-regexpopt))
       (calls 0))
  (unwind-protect
      (progn
        (when original
          (fset cache-refresh
                (lambda (arg)
                  (setq calls (1+ calls))
                  (funcall original arg))))
        (aset table ?a 'first)
        (aset table ?b 'second))
    (when original (fset cache-refresh original)))
  (par-regexpopt-row
   'char-table-write
   (list (aref table ?a) (aref table ?b) (aref table ?c) (zerop calls))))

;; On NeLisp, the baked GNU regexp builders and their Lisp primitives
;; acquire native bodies through the same row mechanism.
(par-regexpopt-row
 'compiled-chain
 (or (not (boundp 'nelisp-nc--converted))
     (and (memq 'regexp-opt-charset nelisp-nc--converted)
          (memq 'rx--translate nelisp-nc--converted)
          (memq 'regexp-quote nelisp-nc--converted)
          t)))
