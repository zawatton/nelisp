;; -*- lexical-binding: t; -*-
(defun cxman3-forward-comment-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "  ; first\n ; second\nname")
  (goto-char 1)
  (let ((first (forward-comment 1)) (middle (point)))
    (setq middle (progn (goto-char 1) (forward-comment 2) (point)))
    (prin1 (list first middle (forward-comment 0)
                 (cxman3-forward-comment-capture (lambda () (forward-comment "x")))
                 (cxman3-forward-comment-capture (lambda () (forward-comment)))))
    (terpri)))
