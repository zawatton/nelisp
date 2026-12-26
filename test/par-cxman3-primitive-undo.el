;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (buffer-enable-undo)
                 (insert "x")
                 (primitive-undo 2 buffer-undo-list)
                 (buffer-string)))
      (empty (primitive-undo 0 nil)))
  (prin1 (list normal empty
               (condition-case e (primitive-undo nil nil) (error (cons 'error e)))
               (condition-case e (primitive-undo 1 'bad) (error (cons 'error e)))))
  (terpri))
