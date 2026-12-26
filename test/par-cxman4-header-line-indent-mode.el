;;; par-cxman4-header-line-indent-mode.el --- Header line indent mode parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (with-temp-buffer
               (header-line-indent-mode 1)
               (list header-line-indent-mode header-line-indent
                     header-line-indent-width
                     (local-variable-p 'pre-redisplay-functions)))
             (with-temp-buffer
               (header-line-indent-mode -1)
               (list header-line-indent-mode header-line-indent-width))
             (cxman4-capture-call #'header-line-indent-mode 1 2)))
(terpri)
