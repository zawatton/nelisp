;;; par-cxman2-with-eval-after-load.el --- delayed eval calls -*- lexical-binding: t; -*-
(require 'cl-lib)
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'after-load-normal (let ((ran nil)) (with-eval-after-load 'cl-lib (setq ran t)) ran))) (terpri)
(prin1 (list 'after-load-edge (let ((ran nil) (probe (expand-file-name "cxman2-load-probe.el" (file-name-directory load-file-name)))) (with-eval-after-load 'cxman2-load-probe (setq ran t)) (load-file probe) ran))) (terpri)
(prin1 (list 'after-load-wrong (cxman2-capture (lambda () (eval '(with-eval-after-load 17 nil))))) ) (terpri)
