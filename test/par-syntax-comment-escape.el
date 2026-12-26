;;; par-syntax-comment-escape.el --- escaped comment ends, bounds  -*- lexical-binding: t; -*-

(defun par-sce-p (x) (princ (format "%S\n" x)))
(defmacro par-sce-try (form)
  `(condition-case e ,form
     (args-out-of-range (list 'args-out-of-range (cddr e)))
     (error e)))

(defvar par-sce-table
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?/ ". 124b" st)
    (modify-syntax-entry ?* ". 23" st)
    (modify-syntax-entry ?\n "> b" st)
    (modify-syntax-entry ?{ "(}" st)
    (modify-syntax-entry ?} "){" st)
    (modify-syntax-entry ?\\ "\\" st)
    st))

(dolist (escaped '(nil t))
  (dolist (text '("{ // a \\\n}\n}" "{ // a \\\\\n}\n}" "{ /* a *\\/ b */ }"
                  "{ /* a \\*/ }\n */ }" "// a \\" "/* a \\" "/* \\*/ x */ y"
                  "// b \\\nc\n d" "{ /* a \\\\*/ }"))
    (with-temp-buffer
      (set-syntax-table par-sce-table)
      (setq-local parse-sexp-ignore-comments t)
      (setq-local comment-end-can-be-escaped escaped)
      (insert text)
      (par-sce-p (list escaped text))
      (goto-char 1)
      (par-sce-p (list (par-sce-try (forward-comment 1)) (point)))
      (goto-char (point-max))
      (par-sce-p (list (par-sce-try (forward-comment -1)) (point)))
      (par-sce-p (par-sce-try (scan-lists 1 1 0)))
      (par-sce-p (par-sce-try (scan-sexps 1 1)))
      (par-sce-p (par-sce-try (scan-lists (point-max) -1 0)))
      (par-sce-p (par-sce-try (parse-partial-sexp 1 (point-max))))))
  (with-temp-buffer
    (setq-local parse-sexp-ignore-comments t)
    (setq-local comment-end-can-be-escaped escaped)
    (emacs-lisp-mode)
    (setq-local comment-end-can-be-escaped escaped)
    (insert "; a \\\n; b\n(x)")
    (goto-char 1)
    (par-sce-p (list (forward-comment 1) (point)))
    (par-sce-p (list (forward-comment 5) (point)))
    (par-sce-p (par-sce-try (scan-lists 1 1 0)))))

(with-temp-buffer
  (insert "foo")
  (dolist (a (list '(2 1) '(1 9) '(0 2) '(1 1) '(4 4) '(3 2) '(a 2) '(2 a)
                   (list (copy-marker 3) (copy-marker 2)) (list (make-marker) 2)
                   (list 2.0 1)))
    (par-sce-p (par-sce-try (apply #'parse-partial-sexp a))))
  (narrow-to-region 2 3)
  (dolist (a '((1 2) (2 4) (3 2)))
    (par-sce-p (par-sce-try (apply #'parse-partial-sexp a)))))

(with-temp-buffer
  (set-buffer-multibyte nil)
  (let ((st (make-syntax-table)))
    (modify-syntax-entry (unibyte-char-to-multibyte 128) "_" st)
    (modify-syntax-entry 160 "." st)
    (set-syntax-table st)
    (par-sce-p (mapcar (lambda (c) (string (char-syntax c)))
                       (list 128 129 160 (unibyte-char-to-multibyte 128) ?a)))
    (par-sce-p (mapcar (lambda (c) (string (eval `(char-syntax ,c) t))) '(128 160)))))

;;; par-syntax-comment-escape.el ends here
