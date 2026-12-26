;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-match-data))
  (defun nelisp--file-command-preserve-match-data (original &rest args)
    (save-match-data (apply original args))))
(set-match-data nil)
(let ((result
       (if (fboundp (quote nelisp-ec-match-data))
           (funcall (quote nelisp--file-command-preserve-match-data)
                    (lambda () (set-match-data (quote (1 2))) (quote done)))
         (save-match-data (set-match-data (quote (1 2))) (quote done)))))
  (princ (format "result=%S match=%S\\n" result (match-data t))))
