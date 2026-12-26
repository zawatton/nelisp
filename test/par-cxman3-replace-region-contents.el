;; -*- lexical-binding: t; -*-
(defun cxman3-replace-region-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abcdef")
  (let ((changed (list (replace-region-contents 2 4 "XY") (buffer-string))))
    (let ((same (list (replace-region-contents 2 4 "XY") (buffer-string))))
      (let ((callback (list (replace-region-contents 1 3
                                                      (lambda () (upcase (buffer-string))))
                            (buffer-string))))
        (let ((empty (list (replace-region-contents 2 2 "!") (buffer-string))))
          (prin1 (list changed same callback empty
                       (cxman3-replace-region-probe (lambda () (replace-region-contents 1 2)))
                       (cxman3-replace-region-probe (lambda () (replace-region-contents 1 2 "x" 0 0 0 1)))
                       (cxman3-replace-region-probe (lambda () (replace-region-contents 0 2 "x")))))
          (terpri))))))
