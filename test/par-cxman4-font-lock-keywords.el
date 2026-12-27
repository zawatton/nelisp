;;; par-cxman4-font-lock-keywords.el --- Font lock keyword parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (with-temp-buffer
   (let ((keywords '(("alpha" . font-lock-keyword-face))))
     (list (font-lock-add-keywords nil keywords)
           (and (member (car keywords) font-lock-keywords) t)
           (font-lock-add-keywords nil nil)
           (font-lock-remove-keywords nil keywords)
           (member (car keywords) font-lock-keywords)
           (cxman4-capture-call #'font-lock-add-keywords nil 17)
           (cxman4-capture-call #'font-lock-remove-keywords nil 17)))))
(terpri)
