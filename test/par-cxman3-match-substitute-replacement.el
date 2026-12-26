;; -*- lexical-binding: t; -*-
(defun cxman3-substitute-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
(string-match "\\(a\\)\\(b\\)" "xab")
(prin1 (list (match-substitute-replacement "<\\2\\1>" nil nil "xab")
             (match-substitute-replacement "\\&" t nil "xab")
             (cxman3-substitute-capture (lambda () (match-substitute-replacement 7)))
             (cxman3-substitute-capture (lambda () (match-substitute-replacement)))))
(terpri)
