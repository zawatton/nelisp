;;; -*- lexical-binding: t; -*-
(let ((found (find-coding-systems-string "plain text"))
      (charsets (coding-system-charset-list 'utf-8))
      (detected (detect-coding-string "plain text"))
      (empty-found (find-coding-systems-string ""))
      (empty-detected (detect-coding-string "")))
  (prin1 (list (car found) charsets detected (car empty-found) empty-detected
               (condition-case e (find-coding-systems-string nil) (error (cons 'error e)))
               (condition-case e (coding-system-charset-list nil) (error (cons 'error e)))
               (condition-case e (detect-coding-string nil) (error (cons 'error e)))))
  (terpri))
