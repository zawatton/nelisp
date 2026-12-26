;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "  alpha\n  beta")
  (goto-char (point-min))
  (let ((back (progn (back-to-indentation) (point))))
    (goto-char (point-min))
    (let ((forward (progn (forward-to-indentation) (point))))
      (let ((empty (with-temp-buffer (forward-to-indentation) (point))))
        (prin1 (list back forward empty
                     (condition-case e (back-to-indentation "bad") (error (cons 'error e)))
                     (condition-case e (forward-to-indentation "bad") (error (cons 'error e)))))
        (terpri)))))
