;; -*- lexical-binding: t; -*-
(defun cxman3-kill-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (cdr err)))))
(let ((kill-ring nil) (kill-ring-yank-pointer nil))
  (with-temp-buffer
    (insert "aλbc")
    (let ((copied (copy-region-as-kill 2 4))
          (contents (buffer-string)))
      (kill-region 2 4)
      (prin1 (list copied contents (buffer-string) (current-kill 0)
                   (cxman3-kill-capture (lambda () (kill-region "x" 2)))
                   (cxman3-kill-capture (lambda () (copy-region-as-kill 1 1)))))
      (terpri))))
