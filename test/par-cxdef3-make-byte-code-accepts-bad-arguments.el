;;; -*- lexical-binding: t; -*-
;; make-byte-code-accepts-bad-arguments
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label
                  (condition-case e ,form (error e)))))
(cxdef3-row "example" (make-byte-code "zz" "a" [1 2] 1))
(cxdef3-row "neighbor-unibyte" (make-byte-code nil (string-as-unibyte "zz") [] 1))
(cxdef3-row "neighbor-valid-empty" (make-byte-code nil (string-as-unibyte "") [] 0))
(cxdef3-row "error-bad-depth" (make-byte-code nil (string-as-unibyte "") [] -1))
