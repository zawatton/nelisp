;; -*- lexical-binding: t; -*-
(defun cxman3-mark-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abc")
  (let ((transient-mark-mode t))
    (set-mark 1)
    (goto-char 3)
    (activate-mark)
    (let ((was-active mark-active))
      (deactivate-mark)
      (prin1 (list was-active mark-active (mark t)
                   (cxman3-mark-capture (lambda () (deactivate-mark 'bad)))))
      (terpri))))
