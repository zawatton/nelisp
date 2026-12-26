;;; -*- lexical-binding: t; -*-
(defun cxman3-vfm-capture (thunk)
  (condition-case e (funcall thunk) (error (cons 'error e))))
(with-temp-buffer
  (prin1 (list (visited-file-modtime)
               (verify-visited-file-modtime)
               (cxman3-vfm-capture (lambda () (set-visited-file-modtime)))
               (cxman3-vfm-capture (lambda () (verify-visited-file-modtime 1)))
               (cxman3-vfm-capture (lambda () (set-visited-file-modtime 'bad)))
               (cxman3-vfm-capture (lambda () (set-visited-file-modtime nil 1)))
               (clear-visited-file-modtime)
               (visited-file-modtime)
               (cxman3-vfm-capture (lambda () (clear-visited-file-modtime 1)))))
  (terpri))
