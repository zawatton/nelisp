;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (insert "foo foo")
                 (perform-replace "foo" "bar" nil nil nil nil nil (point-min) (point-max))
                 (buffer-string)))
      (edge (with-temp-buffer
              (insert "unchanged")
              (perform-replace "missing" "x" nil nil nil nil nil (point-min) (point-max))
              (buffer-string)))
      (wrong (with-temp-buffer
               (insert "foo")
               (condition-case e
                   (perform-replace nil "x" nil nil nil nil nil (point-min) (point-max))
                 (error (cons 'error e))))))
  (prin1 (list normal edge wrong))
  (terpri))
