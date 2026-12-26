;;; par-cxman2-autoload-do-load.el --- autoload loading calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'ERR (car err) (cdr err)))))
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (autoload 'cxman2-autoload-fn "cxman2-autoload-probe")
  (autoload 'cxman2-autoload-macro "cxman2-autoload-probe" nil t)
  (prin1 (list 'autoload-normal (funcall (autoload-do-load (symbol-function 'cxman2-autoload-fn) 'cxman2-autoload-fn)))) (terpri)
  (prin1 (list 'autoload-edge (progn (autoload-do-load (symbol-function 'cxman2-autoload-macro) 'cxman2-autoload-macro 'macro) (cxman2-autoload-macro)))) (terpri)
  (prin1 (list 'autoload-wrong (cxman2-capture (lambda () (autoload-do-load nil nil nil nil))))) (terpri))
