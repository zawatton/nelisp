;;; par-cxdef4-GNU-CL-HEAD-FIELDS.el --- Head specializer trailing fields -*- lexical-binding: t; -*-
(require 'cl-generic)
(defun cx4-head-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case err (funcall thunk)
                   (error (list 'error (car err)))))))
(cl-defgeneric cx4-head-fields (obj))
(cl-defmethod cx4-head-fields ((obj t)) 'fallback)
(cl-defmethod cx4-head-fields ((obj (head tag trailing-data))) 'head-match)
(cx4-head-row "head with trailing field" (lambda () (cx4-head-fields '(tag . value))))
(cl-defgeneric cx4-head-neighbor (obj))
(cl-defmethod cx4-head-neighbor ((obj t)) 'fallback)
(cl-defmethod cx4-head-neighbor ((obj (head exact))) 'exact-match)
(cx4-head-row "ordinary head specializer" (lambda () (cx4-head-neighbor '(exact . value))))
(cx4-head-row "different head" (lambda () (cx4-head-neighbor '(other . value))))
(cx4-head-row "wrong arity" (lambda ()
  (eval '(cl-defmethod))))
;;; par-cxdef4-GNU-CL-HEAD-FIELDS.el ends here
