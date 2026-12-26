;; -*- lexical-binding: t; -*-
(defun cxman3-restriction-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abcdef")
  (let ((original (list (point-min) (point-max))))
    (let ((inside (with-restriction 2 5
                    (list (point-min) (point-max) (buffer-substring-no-properties
                                                   (point-min) (point-max))))))
      (let ((wide (without-restriction
                    (list (point-min) (point-max) (buffer-size)))))
        (narrow-to-region 3 5)
        (let ((edge (without-restriction
                      (list (point-min) (point-max) (buffer-substring-no-properties
                                                     (point-min) (point-max))))))
          (prin1 (list original inside wide edge (point-min) (point-max)
                       (cxman3-restriction-probe (lambda () (with-restriction 2 1 'x)))
                       (cxman3-restriction-probe (lambda () (without-restriction)))))
          (terpri))))))
