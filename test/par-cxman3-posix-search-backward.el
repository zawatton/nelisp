;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "a λ a")
  (goto-char (point-max))
  (let ((match (posix-search-backward "a" nil t))
        (bounds (match-data)))
    (goto-char (point-max))
    (let ((missing (posix-search-backward "z" nil t)))
      (prin1 (list match bounds missing
                   (condition-case e (posix-search-backward 1)
                     (error (cons 'error e)))
                   (condition-case e (posix-search-backward "a" nil t 0 5)
                     (error (cons 'error e)))))
      (terpri))))
