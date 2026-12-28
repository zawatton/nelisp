;;; -*- lexical-binding: t; -*-
;; stray-declare-is-silent
(add-to-list 'load-path
             (expand-file-name "../packages/emacs-lib-core/src"
                               (file-name-directory load-file-name)))
(load "emacs-network-syscall-shim" nil t)
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label
                  (condition-case e ,form (error e)))))
(cxdef3-row "example" (macroexpand '(declare (cxdef3-hint))))
(cxdef3-row "neighbor-leading-declaration"
            (macroexpand '(defun cxdef3-f () (declare (indent 0)) t)))
(cxdef3-row "neighbor-no-declaration" (macroexpand '(ignore)))
(cxdef3-row "error-nonfunction" (funcall 17))
