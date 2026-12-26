;; -*- lexical-binding: t; -*-
(defun cxman3-backward-prefix-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "'  (λ")
  (goto-char (point-max))
  (let ((normal (progn (backward-prefix-chars) (point))))
    (goto-char (point-max))
    (prin1 (list normal (cxman3-backward-prefix-capture (lambda () (backward-prefix-chars 1)))
                 (cxman3-backward-prefix-capture (lambda () (backward-prefix-chars 'bad)))))
    (terpri)))
