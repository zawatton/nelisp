;;; -*- lexical-binding: t; -*-
;; raw-closure-environment-special-names
(defvar cxdef3-special-a 1)
(defvar cxdef3-special-b 2)
(defun cxdef3-raw-env (environment body)
  (let ((closure (eval `(lambda () ,body) environment)))
    (delq t (copy-sequence (aref (funcall closure) 2)))))
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label
                  (condition-case e ,form (error e)))))
(cxdef3-row "example"
            (cxdef3-raw-env '(cxdef3-special-a cxdef3-special-b t)
                            '(let ((cxdef3-lex 4)) (lambda () cxdef3-lex))))
(cxdef3-row "neighbor-no-lexical-pair"
            (cxdef3-raw-env '(cxdef3-special-a cxdef3-special-b t)
                            '(lambda () 1)))
(cxdef3-row "neighbor-special-used"
            (cxdef3-raw-env '(cxdef3-special-a cxdef3-ns t)
                            '(let ((cxdef3-lex 4))
                               (lambda () (let ((cxdef3-ns 2))
                                           (+ cxdef3-lex cxdef3-ns))))))
(cxdef3-row "error-bad-aref" (aref 17 2))
