;;; -*- lexical-binding: t; -*-
(defun par-cxman3-yank-pop-run (arg)
  (let ((kill-ring '("second" "first"))
        (kill-ring-yank-pointer nil)
        (last-command 'yank))
    (with-temp-buffer
      (yank)
      (yank-pop arg)
      (buffer-string))))
(prin1 (list (par-cxman3-yank-pop-run 1)
             (par-cxman3-yank-pop-run 0)
             (condition-case e (yank-pop 1 2)
               (error (cons 'error e)))))
(terpri)
