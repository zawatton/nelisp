;;; par-cxman4-minibuffer-readers.el --- Minibuffer reader helpers parity -*- lexical-binding: t; -*-
(require 'replace)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-with-minibuffer-input (input function &rest arguments)
  (let ((original (symbol-function 'read-from-minibuffer)))
    (unwind-protect
        (progn
          (fset 'read-from-minibuffer
                (lambda (&rest arguments)
                  (if (nth 3 arguments) (read input) input)))
          (apply function arguments))
      (fset 'read-from-minibuffer original))))
(prin1
 (list
  (list (cxman4-with-minibuffer-input "(+ 1 2)" #'read-minibuffer "Lisp")
        (cxman4-capture-call #'cxman4-with-minibuffer-input "" #'read-minibuffer "Lisp")
        (cxman4-capture-call #'read-minibuffer "Lisp" "x" "extra"))
  (list (cxman4-with-minibuffer-input "(+ 2 3)" #'eval-minibuffer "Eval")
        (cxman4-capture-call #'cxman4-with-minibuffer-input "" #'eval-minibuffer "Eval")
        (cxman4-capture-call #'eval-minibuffer "Eval" "x" "extra"))
  (list (cxman4-with-minibuffer-input "word" #'read-no-blanks-input "Value")
        (cxman4-with-minibuffer-input "" #'read-no-blanks-input "Value")
        (cxman4-capture-call #'read-no-blanks-input "Value" "x" nil t))
  (list (cxman4-with-minibuffer-input "a+" #'read-regexp "Regexp")
        (cxman4-with-minibuffer-input "" #'read-regexp "Regexp" "fallback")
        (cxman4-capture-call #'read-regexp "Regexp" nil nil nil))))
(terpri)
