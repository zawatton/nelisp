;;; par-commandp-empty-cell.el --- Live empty-cell classification -*- lexical-binding: t; -*-

(let* ((symbol (make-symbol "par-commandp-empty-cell"))
       (alias (make-symbol "par-commandp-empty-alias"))
       (objects (list nil t 0 "" [] [nil] (record 'short-record) symbol alias))
       (checked 0))
  (fset alias symbol)
  (dolist (definition '(nil (lambda () nil) (lambda () (interactive)) "macro"))
    (if definition (fset symbol definition) (fmakunbound symbol))
    (dolist (object objects)
      (dolist (keyboard '(nil t))
        (let ((answer (commandp object keyboard)))
          ;; The native entry and the ordinary Lisp implementation share no
          ;; classifier code. Exercise both against live, changing cells.
          (when (fboundp 'nelisp--commandp-reference)
            (unless (eq (not (null answer))
                        (not (null (nelisp--commandp-reference object keyboard))))
              (error "commandp/reference mismatch: %S %S" object keyboard)))
          (setq checked (1+ checked)))))
    (prin1 (list (not (null (commandp symbol)))
                 (not (null (commandp alias)))
                 (not (null (commandp alias t)))))
    (terpri))
  (princ (format "checked=%d\n" checked)))
