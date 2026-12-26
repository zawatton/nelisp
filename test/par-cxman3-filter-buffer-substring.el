;;; -*- lexical-binding: t; -*-
(defun cxman3-filter-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
(prin1 (list
 (with-temp-buffer (insert "abcd") (filter-buffer-substring 4 1))
 (with-temp-buffer (insert "abcd")
   (let ((filter-buffer-substring-function
          (lambda (beg end delete)
            (let ((s (concat "<" (buffer-substring beg end) ">")))
              (when delete (delete-region beg end)) s))))
     (list (filter-buffer-substring 2 4 t) (buffer-string))))
 (with-temp-buffer (insert "ab") (filter-buffer-substring 2 2))
 (cxman3-filter-capture (lambda () (filter-buffer-substring 1 2 nil t)))))
(terpri)
