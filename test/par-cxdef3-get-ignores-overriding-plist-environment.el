;;; -*- lexical-binding: t; -*-
;; get-ignores-overriding-plist-environment
(put 'cxdef3-get-symbol 'cxdef3-base 9)
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label
                  (condition-case e ,form (error e)))))
(cxdef3-row "example"
            (let ((overriding-plist-environment '((cxdef3-get-symbol cxdef3-key 1))))
              (get 'cxdef3-get-symbol 'cxdef3-key)))
(cxdef3-row "neighbor-base-plist" (get 'cxdef3-get-symbol 'cxdef3-base))
(cxdef3-row "neighbor-override-miss"
            (let ((overriding-plist-environment '((cxdef3-get-symbol cxdef3-other 2))))
              (get 'cxdef3-get-symbol 'cxdef3-base)))
(cxdef3-row "error-non-symbol" (get 17 'cxdef3-key))
