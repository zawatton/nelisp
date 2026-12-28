;;; -*- lexical-binding: t; -*-
;; wrong-arity-data-of-a-subr-called-by-funcall
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label (condition-case e ,form (error e)))))
(cxdef3-row "example" (funcall #'format))
(cxdef3-row "neighbor-too-few" (funcall #'substring "abc"))
(cxdef3-row "neighbor-valid" (funcall #'substring "abc" 1))
(cxdef3-row "error-nonfunction" (funcall 17))
