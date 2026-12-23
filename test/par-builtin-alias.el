;;; par-builtin-alias.el --- aliases of builtin functions -*- lexical-binding: t; -*-
;; `fset' and `defalias' store a builtin's own object, so an alias behaves as
;; the builtin does, and redefining one side leaves the other alone.

(setq text-quoting-style (quote curve))
(setq print-escape-newlines t)

(defun par-ba-row (label value)
  (princ (format "%s %S\n" label value)))

(defun par-ba-state (s)
  (list (fboundp s)
        (and (fboundp s) (eq (symbol-function s) (symbol-function 'recordp)))
        (and (fboundp s) (subrp (symbol-function s)))
        (and (fboundp s) (subr-name (symbol-function s)))
        (and (fboundp s) (funcall s 1))))

(fset 'par-ba-fset (symbol-function 'recordp))
(defalias 'par-ba-defalias (symbol-function 'recordp))
(defalias 'par-ba-symbol 'recordp)
(fset 'par-ba-indirect (indirect-function 'recordp))
(dolist (s '(par-ba-fset par-ba-defalias par-ba-indirect))
  (par-ba-row (symbol-name s)
              (list (par-ba-state s)
                    (type-of (symbol-function s))
                    (subr-arity (symbol-function s)))))
(par-ba-row "symbol" (list (symbol-function 'par-ba-symbol)
                           (eq (indirect-function 'par-ba-symbol) (symbol-function 'recordp))))
(par-ba-row "compiled" (funcall (byte-compile (lambda (x) (list (par-ba-fset x) (par-ba-symbol x))))
                                (record 'par-ba 1)))

(defun par-ba-advice (&rest _) 'advised)
(advice-add 'par-ba-fset :override 'par-ba-advice)
(par-ba-row "advised-alias" (list (par-ba-fset 1) (recordp 1) (par-ba-defalias 1)))
(advice-remove 'par-ba-fset 'par-ba-advice)
(par-ba-row "unadvised-alias" (par-ba-state 'par-ba-fset))
(advice-add 'recordp :override 'par-ba-advice)
(par-ba-row "advised-original" (list (recordp 1) (par-ba-fset 1) (par-ba-defalias 1)))
(advice-remove 'recordp 'par-ba-advice)
(par-ba-row "unadvised-original" (list (recordp 1) (par-ba-state 'par-ba-fset)))

(fset 'par-ba-fset (lambda (_) 'redefined))
(par-ba-row "redefined-alias" (list (par-ba-fset 1) (recordp 1) (par-ba-defalias 1)))
(fmakunbound 'par-ba-defalias)
(par-ba-row "unbound-alias" (list (fboundp 'par-ba-defalias) (fboundp 'recordp) (recordp 1)))

(let ((saved (symbol-function 'recordp)))
  (fset 'recordp (lambda (_) 'redefined-original))
  (par-ba-row "redefined-original" (list (recordp 1) (par-ba-indirect 1)))
  (fset 'recordp saved)
  (par-ba-row "restored-original" (list (recordp 1) (par-ba-state 'par-ba-indirect))))

;; The match-data setter is installed under a second name.
(fset 'par-ba-smd (symbol-function 'set-match-data))
(defalias 'par-ba-smd2 'set-match-data)
(par-ba-row "set-match-data"
            (list (eq (symbol-function 'par-ba-smd) (symbol-function 'set-match-data))
                  (subr-name (symbol-function 'par-ba-smd))
                  (progn (par-ba-smd '(1 2)) (match-data t))
                  (progn (par-ba-smd2 '(3 4)) (match-data t))
                  (eq (indirect-function 'store-match-data) (symbol-function 'set-match-data))
                  (progn (store-match-data '(5 6)) (match-data t))))
;;; par-builtin-alias.el ends here
