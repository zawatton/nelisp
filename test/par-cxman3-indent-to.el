;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                (insert "x") (goto-char (point-min))
                (let ((r (indent-to 4))) (list r (buffer-string)))))
      (edge (with-temp-buffer
              (insert "x") (goto-char (point-min))
              (let ((r (indent-to 0 3))) (list r (buffer-string)))))
      (negative-minimum (with-temp-buffer
                          (insert "abc") (goto-char (point-max))
                          (let ((r (indent-to 0 -1)))
                            (list r (buffer-string))))))
  (prin1 (list normal edge negative-minimum
               (condition-case e (indent-to "bad")
                 (error (cons 'error e)))
               (condition-case e (indent-to)
                 (error (cons 'error e)))))
  (terpri))
