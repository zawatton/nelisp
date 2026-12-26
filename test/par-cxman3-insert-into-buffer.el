;;; -*- lexical-binding: t; -*-
(defun cxman3-ininto-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d))))))
(let ((src (get-buffer-create "*cxman3-ininto-source*"))
      (dst (get-buffer-create "*cxman3-ininto-dest*")))
  (unwind-protect
      (progn
        (with-current-buffer src (erase-buffer) (insert "abcdef"))
        (with-current-buffer dst (erase-buffer) (insert "X") (goto-char (point-max)))
        (with-current-buffer src
          (let ((result (insert-into-buffer dst)))
            (prin1 (list result (with-current-buffer dst (buffer-string))
                         (with-current-buffer dst (point))))))
        (terpri)
        (with-current-buffer dst (erase-buffer))
        (with-current-buffer src
          (let ((result (insert-into-buffer dst 2 5)))
            (prin1 (list result (with-current-buffer dst (buffer-string))
                         (with-current-buffer dst (point))))))
        (terpri))
    (when (buffer-live-p src) (kill-buffer src))
    (when (buffer-live-p dst) (kill-buffer dst))))
(prin1 (cxman3-ininto-capture (lambda () (insert-into-buffer))))
(terpri)
