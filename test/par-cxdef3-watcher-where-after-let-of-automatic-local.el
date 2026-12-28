;;; -*- lexical-binding: t; -*-
;; watcher-where-after-let-of-automatic-local
(add-to-list 'load-path
             (expand-file-name "../packages/emacs-lib-core/src"
                               (file-name-directory load-file-name)))
(load "emacs-parity-misc" nil t)
(defvar-local cxdef3-auto 1)
(defvar cxdef3-global 1)
(defvar cxdef3-log nil)
(defun cxdef3-watcher (_sym _value operation where)
  (when (eq operation 'let)
    (push (list (eq where (current-buffer)) (null where)) cxdef3-log)))
(defun cxdef3-run (label symbol thunk)
  (setq cxdef3-log nil)
  (add-variable-watcher symbol #'cxdef3-watcher)
  (let ((value (condition-case e (funcall thunk) (error e))))
    (remove-variable-watcher symbol #'cxdef3-watcher)
    (princ (format "%s %S %S\n" label value (nreverse cxdef3-log)))))
(cxdef3-run "example" 'cxdef3-auto (lambda () (let ((cxdef3-auto 2)) 7)))
(cxdef3-run "neighbor-global" 'cxdef3-global
            (lambda () (let ((cxdef3-global 2)) 8)))
(make-local-variable 'cxdef3-auto)
(cxdef3-run "neighbor-existing-local" 'cxdef3-auto
            (lambda () (let ((cxdef3-auto 3)) 9)))
(cxdef3-run "error" 'cxdef3-auto (lambda () (signal 'error '(cxdef3))))
