;;; -*- lexical-binding: t; -*-
(defun cxman3-insbuf-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (cdr err)))))
(let ((src (get-buffer-create "*cxman3-insert-source*")))
  (unwind-protect
      (progn
        (with-current-buffer src (erase-buffer) (insert "source text"))
        (prin1 (with-temp-buffer
                 (let ((result (insert-buffer src)))
                   (list result (buffer-string) (mark)))))
        (terpri)
        (with-current-buffer src (erase-buffer))
        (prin1 (with-temp-buffer
                 (let ((result (insert-buffer "*cxman3-insert-source*")))
                   (list result (buffer-string) (mark)))))
        (terpri))
    (when (buffer-live-p src) (kill-buffer src))))
(prin1 (cxman3-insbuf-capture (lambda () (insert-buffer 42))))
(terpri)
