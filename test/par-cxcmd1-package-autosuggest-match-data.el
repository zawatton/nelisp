;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-match-data))
  (defun nelisp--package-command-preserve-match-data (original &rest args)
    (save-match-data (apply original args))))
(set-match-data nil)
(let ((result
       (if (fboundp (quote nelisp-ec-match-data))
           (funcall (quote nelisp--package-command-preserve-match-data)
                    (lambda () (set-match-data (quote (1 2))) (quote ok)))
         (save-match-data (set-match-data (quote (1 2))) (quote ok)))))
  (princ (format "result=%S match=%S\\n" result (match-data t))))
