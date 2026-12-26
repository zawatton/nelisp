;;; -*- lexical-binding: t; -*-
(defun cxspeed5-sort-string-observe (name values predicate vectorp)
  (princ (format "%s " name))
  (condition-case err
      (prin1 (sort (if vectorp (vconcat values) (copy-sequence values)) predicate))
    (error (prin1 (list (car err) (cdr err)))))
  (terpri))
(let ((string-less (byte-compile (quote (lambda (a b) (string< a b)))))
      (value-less (byte-compile (quote (lambda (a b) (value< a b)))))
      (cases (list
              (list "ascii" (list "b" "a" "aa" ""))
              (list "unicode" (list "é" "e" "日本" "a"))
              (list "raw-byte" (list "é" "日本" "\\377" (string-to-multibyte "\\301")))
              (list "nul" (list "a\\0b" "ab" "a" ""))
              (list "wrong-type" (list 3 1 2)))))
  (dolist (case cases)
    (cxspeed5-sort-string-observe (car case) (cadr case) string-less nil)
    (cxspeed5-sort-string-observe (concat (car case) "-vector") (cadr case) string-less t))
  (cxspeed5-sort-string-observe "value-less" (cadr (nth 2 cases)) value-less nil))