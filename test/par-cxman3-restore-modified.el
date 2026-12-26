;; -*- lexical-binding: t; -*-
(defun cxman3-modified-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "x")
  (let ((dirty (buffer-modified-p))
        (cleared (progn (restore-buffer-modified-p nil) (buffer-modified-p))))
    (let ((set (list (restore-buffer-modified-p t) (buffer-modified-p))))
      (let ((autosaved (list (restore-buffer-modified-p 'autosaved)
                             (buffer-modified-p))))
        (prin1 (list dirty cleared set autosaved
                     (cxman3-modified-probe (lambda () (restore-buffer-modified-p 1 2)))
                     (cxman3-modified-probe (lambda () (restore-buffer-modified-p)))))
        (terpri)))))
