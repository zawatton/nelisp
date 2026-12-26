;;; par-syntax-lookup-all.el --- char-syntax, syntax-after and friends  -*- lexical-binding: t; -*-

;; Every character class, table shape, buffer kind and property source; each
;; line is one group of results.

(defun par-sl-try (f &rest args)
  "Result of F on ARGS in a new buffer, or its error.
Of an arity error only the count: the first datum shows how the function is
represented."
  (condition-case err (with-temp-buffer (apply f args))
    (wrong-number-of-arguments (list (car err) (car (last err))))
    (error err)))

(defun par-sl-line (&rest objects)
  (prin1 objects)
  (terpri))

(defvar par-sl-bytecode
  (make-byte-code 257 (unibyte-string #o211 122 #o207) [] 2)
  "The compiled (lambda (c) (char-syntax c)), so that the byte code runs too.")

(defconst par-sl-chars
  '(#x80 #x85 #xa0 #xa9 #xb5 #xb7 #xd7 #xe9 #xff #x100 #x17f #x300 #x3a9 #x5d0
    #x2003 #x2018 #x201c #x2028 #x20ac #x3000 #x3001 #x300c #x3042 #x4e00 #xac00
    #xfeff #xff08 #x1f600 #x1ffff #x10ffff #x110000 #x3fff7f #x3fff80 #x3fffe9
    #x3fffff))

(defun par-sl-table-a ()
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?a "." table)
    (modify-syntax-entry ?_ "w" table)
    (modify-syntax-entry ?- " " table)
    (modify-syntax-entry ?\( ")(" table)
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?# "|" table)
    (modify-syntax-entry ?! "!" table)
    (modify-syntax-entry ?b "@" table)
    (modify-syntax-entry ?\u3042 "(\u3044" table)
    (modify-syntax-entry '(#x4e00 . #x4eff) "_" table)
    (modify-syntax-entry ?\u00e9 "$" table)
    (modify-syntax-entry #x3fffe9 "/" table)
    table))

;; char-syntax: every ASCII character and samples of the rest, by table and by
;; buffer kind, through the function, funcall and the byte code.
(dolist (kind '(standard elisp text own child))
  (dolist (multibyte '(t nil))
    (with-temp-buffer
      (unless multibyte (set-buffer-multibyte nil))
      (pcase kind
        ('elisp (emacs-lisp-mode))
        ('text (text-mode))
        ('own (set-syntax-table (par-sl-table-a)))
        ('child (set-syntax-table (make-syntax-table (par-sl-table-a)))))
      (dotimes (row 16)
        (par-sl-line kind multibyte row
                     (let (out)
                       (dotimes (i 16) (push (char-syntax (+ (* row 16) i)) out))
                       (concat (nreverse out)))))
      ;; GNU converts the character as a byte in a unibyte buffer, and crashes
      ;; above 255.
      (par-sl-line kind multibyte 'more
                   (mapcar (lambda (c) (list (char-syntax c) (funcall #'char-syntax c)
                                             (funcall par-sl-bytecode c)))
                           (if multibyte par-sl-chars '(0 65 #x80 #xa0 #xe9 #xff)))))))

(dolist (args (list nil '(nil) '(a) '("a") '(-1) '(1.5) '(#x400000) '(#x3fffff) '(0)
                    '(97 98) (list most-positive-fixnum) (list (+ 1 most-positive-fixnum))
                    (list (copy-marker 1))))
  (par-sl-line 'char-syntax (apply #'par-sl-try 'char-syntax args)))
(dolist (arg (list nil 'a -1 #x400000 1.5 "a"))
  (par-sl-line 'bytecode (car (let ((r (par-sl-try par-sl-bytecode arg))) (if (consp r) r (list r))))))

;; syntax-class-to-char and syntax-class.
(dolist (args (append (mapcar #'list (number-sequence -2 18))
                      (list nil '(nil) '(a) '(2.0) '("w") '(1 2) '(65537)
                            (list most-negative-fixnum) (list most-positive-fixnum)
                            (list (+ 1 most-positive-fixnum)) (list (copy-marker 1)))))
  (par-sl-line 'to-char (apply #'par-sl-try 'syntax-class-to-char args)))
(dolist (args (list nil '(nil) '((2)) '((1 . 41)) '((131073)) '((65535)) '((65536)) '((196610 . 3))
                    '(5) '(a) '((a)) '((nil)) '((2) 3)))
  (par-sl-line 'class (let ((r (apply #'par-sl-try 'syntax-class args)))
                        (if (and (consp r) (eq (car r) 'wrong-type-argument))
                            (list (car r) (nth 1 r)) r))))

;; syntax-table: the buffer's own table, across buffers and rebinding.
(let* ((ta (par-sl-table-a)) (tb (make-syntax-table ta))
       (b1 (generate-new-buffer " *par-sl-1*")) (b2 (generate-new-buffer " *par-sl-2*")))
  (with-current-buffer b1 (set-syntax-table ta))
  (par-sl-line 'table
               (with-temp-buffer (eq (syntax-table) (standard-syntax-table)))
               (with-current-buffer b1 (eq (syntax-table) ta))
               (with-current-buffer b2 (eq (syntax-table) (standard-syntax-table)))
               (with-current-buffer b2 (with-syntax-table tb (list (eq (syntax-table) tb) (char-syntax ?a))))
               (with-current-buffer b2 (list (eq (syntax-table) (standard-syntax-table)) (char-syntax ?a)))
               (with-current-buffer b1 (with-syntax-table tb
                                         (with-current-buffer b2 (char-syntax ?a))))
               (with-current-buffer b1 (list (eq (syntax-table) ta) (char-syntax ?a) (char-syntax ?_)))
               (syntax-table-p (syntax-table))
               (par-sl-try 'syntax-table 1))
  (modify-syntax-entry ?a "_" ta)
  (par-sl-line 'changed (with-current-buffer b1 (char-syntax ?a))
               (with-syntax-table tb (char-syntax ?a))
               (with-current-buffer b1 (kill-all-local-variables) (eq (syntax-table) (standard-syntax-table))))
  (kill-buffer b1)
  (kill-buffer b2))

;; Entries that are no cons, and an empty table.
(with-temp-buffer
  (let ((table (make-char-table 'syntax-table)))
    (insert "abc\u3042")
    (aset table ?a '(2))
    (aset table ?b 2)
    (set-char-table-parent table nil)
    (set-syntax-table table)
    (par-sl-line 'odd (mapcar #'char-syntax '(?a ?b ?c ?\u3042))
                 (mapcar #'syntax-after '(1 2 3 4 5)))))

;; syntax-after: each position of several texts, narrowed or not.
(defun par-sl-after (tag)
  (dolist (narrow '(nil t))
    (when (and narrow (> (buffer-size) 6))
      (narrow-to-region (+ (point-min) 2) (- (point-max) 2)))
    (let (out)
      (dotimes (i (+ 4 (buffer-size))) (push (syntax-after (1- i)) out))
      (par-sl-line tag narrow (nreverse out)))
    (widen)))

(dolist (entry (list (cons 'empty "") (cons 'ascii "ab (c)_.\"'\n\t;x\\")
                     (cons 'ja "\u3042a\u3044 \u3001\u300c\u732b\u00e9\u00a0")
                     (cons 'raw (concat "a" (string #x3fff80 #x3fffe9) "\u00e9" "b"))
                     (cons 'uni (unibyte-string ?a #x80 #xe9 ?b #xff ?\s))))
  (dolist (kind '(standard elisp own))
    (with-temp-buffer
      (when (eq (car entry) 'uni) (set-buffer-multibyte nil))
      (pcase kind ('elisp (emacs-lisp-mode)) ('own (set-syntax-table (par-sl-table-a))))
      (insert (cdr entry))
      (goto-char (/ (+ (point-min) (point-max)) 2))
      (insert "x")
      (delete-region (1- (point)) (point))
      (par-sl-after (list (car entry) kind)))))

;; The property sources, with `parse-sexp-lookup-properties' on and off.
(put 'par-sl-category 'syntax-table '(1))
(put 'par-sl-plain 'face 'bold)
(dolist (lookup '(t nil))
  (with-temp-buffer
    (setq-local parse-sexp-lookup-properties lookup)
    (insert "abc_(\u3042 k")
    (let ((table (make-syntax-table)))
      (modify-syntax-entry ?_ "." table)
      (modify-syntax-entry ?\u3042 "$" table)
      (par-sl-after (list 'none lookup))
      (put-text-property 1 2 'syntax-table '(1))
      (put-text-property 2 3 'syntax-table '(4 . ?x))
      (put-text-property 3 4 'face 'bold)
      (par-sl-after (list 'cons lookup))
      (put-text-property 3 8 'syntax-table table)
      (par-sl-after (list 'table lookup))
      (let ((ov (make-overlay 2 5)))
        (par-sl-after (list 'plain-overlay lookup))
        (overlay-put ov 'syntax-table '(3))
        (par-sl-after (list 'overlay lookup))
        (overlay-put ov 'syntax-table nil)
        (delete-overlay ov))
      (set-text-properties 1 9 nil)
      (put-text-property 2 5 'category 'par-sl-category)
      (put-text-property 5 6 'category 'par-sl-plain)
      (put-text-property 4 5 'syntax-table '(3))
      (par-sl-after (list 'category lookup))
      (set-text-properties 1 9 nil)
      (put-text-property 3 5 'par-sl-alias '(7))
      (let ((char-property-alias-alist '((syntax-table par-sl-alias))))
        (par-sl-after (list 'alias lookup)))
      (let ((default-text-properties '(syntax-table (8))))
        (put-text-property 6 7 'syntax-table '(2))
        (par-sl-after (list 'default lookup)))
      (put-text-property 1 2 'syntax-table 'nonsense)
      (put-text-property 2 3 'syntax-table [1 2])
      (dolist (pos '(1 2 3))
        (par-sl-line 'nonsense lookup pos (condition-case err (syntax-after pos)
                                            (error (car err))))))))

;; The descriptor of a property and of a table is the object itself.
(with-temp-buffer
  (setq-local parse-sexp-lookup-properties t)
  (insert "ab")
  (let ((d (list 1 ?z)))
    (put-text-property 1 2 'syntax-table d)
    (par-sl-line 'same (eq d (syntax-after 1)) (eq (syntax-after 2) (aref (syntax-table) ?b))
                 (syntax-class (syntax-after 1)) (syntax-class (syntax-after 2))
                 (syntax-class-to-char (syntax-class (syntax-after 2))))))

;; Positions.
(with-temp-buffer
  (insert "a(b)")
  (let ((other (with-temp-buffer (insert "xyz") (copy-marker 2))))
    (dolist (args (list nil '(nil) '(a) '("1") '(1.0) '(1 2) '(0) '(5) '(4) '(-3) '(99)
                        (list (copy-marker 2)) (list (point-min-marker)) (list (point-max-marker))
                        (list (make-marker)) (list other)
                        (list most-positive-fixnum) (list most-negative-fixnum)
                        (list (+ 1 most-positive-fixnum))))
      (par-sl-line 'pos (condition-case err (apply #'syntax-after args)
                          (wrong-number-of-arguments (list (car err) (car (last err))))
                          (error err))))))
(let ((buffer (generate-new-buffer " *par-sl-m*")) marker)
  (with-current-buffer buffer (insert "wxyz") (setq marker (copy-marker 2)))
  (with-temp-buffer (insert "a(b)") (par-sl-line 'foreign (syntax-after marker)))
  (kill-buffer buffer))

(par-sl-line 'kinds (mapcar (lambda (f) (list f (subrp (symbol-function f)) (func-arity f)))
                            '(char-syntax syntax-table syntax-class-to-char syntax-class syntax-after)))
(with-temp-buffer
  (insert "one two_three")
  (emacs-lisp-mode)
  (par-sl-line 'users (capitalize "foo_bar baz-qux") (upcase-initials "foo_bar baz")
               (progn (goto-char 1) (forward-word) (point))))
