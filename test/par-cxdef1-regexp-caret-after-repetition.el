;;; par-cxdef1-regexp-caret-after-repetition.el --- caret syntax -*- lexical-binding: t; -*-
(defun cxdef1-caret-case (regexp text)
  (condition-case err
      (list (string-match regexp text) (match-data t))
    (error (list 'error (car err) (cdr err)))))
(prin1 (list (cxdef1-caret-case ".*?^b" "a^b")
             (cxdef1-caret-case "a^b" "a^b")
             (cxdef1-caret-case "a.*^b" "a^b")
             (cxdef1-caret-case "[" "a^b")))
(terpri)
