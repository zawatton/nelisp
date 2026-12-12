;;; par-r3x-lisp-indent.el --- Lisp indentation for core loop forms -*- lexical-binding: t; -*-

(defun par-r3x-lisp-indent--column (form)
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert form)
    (goto-char (point-min))
    (forward-line 1)
    (calculate-lisp-indent)))

(prin1 (list 'lisp-indent
             (mapcar #'par-r3x-lisp-indent--column
                     '("(dolist ((var value))\n(body))"
                       "(dotimes ((var value))\n(body))"
                       "(let ((var value))\n(body))"))))
(terpri)

(let ((saved (get 'dolist 'lisp-indent-function)))
  (unwind-protect
      (progn
        (put 'dolist 'lisp-indent-function 'defun)
        (prin1 (list 'lisp-indent-override
                     (get 'dolist 'lisp-indent-function)
                     (par-r3x-lisp-indent--column
                      "(dolist ((var value))\n(body))")))
        (terpri))
    (put 'dolist 'lisp-indent-function saved)))

;;; par-r3x-lisp-indent.el ends here
