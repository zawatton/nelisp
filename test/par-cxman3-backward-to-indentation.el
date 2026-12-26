;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "  alpha\n\n beta")
  (goto-char (point-max))
  (let ((normal (progn (backward-to-indentation) (point))))
    (goto-char (point-max))
    (let ((edge (condition-case e (backward-to-indentation -1) (error (cons 'error e)))))
      (prin1 (list normal edge
                   (condition-case e (backward-to-indentation "bad")
                     (error (cons 'error e)))))
      (terpri))))
