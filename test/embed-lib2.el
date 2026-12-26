;;; embed-lib2.el --- second library of the test -*- lexical-binding: t; -*-

;; `emb-add' comes from the first library, through the shared runtime.
(defun emb2-twice-add (a b) (* 2 (emb-add a b)))

;;; embed-lib2.el ends here
