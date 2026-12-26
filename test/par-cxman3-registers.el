;;; -*- lexical-binding: t; -*-
(let ((set-result (set-register ?a "abc"))
      (missing (get-register ?z)))
  (with-temp-buffer
    (let ((insert-result (insert-register ?a))
          (empty-insert (condition-case e (insert-register ?z) (error (cons 'error e)))))
      (prin1 (list set-result (get-register ?a) missing (buffer-string) insert-result empty-insert
                   (set-register ?b nil)
                   (condition-case e (get-register "bad") (error (cons 'error e)))
                   (condition-case e (set-register "bad" "x") (error (cons 'error e)))
                   (condition-case e (insert-register "bad") (error (cons 'error e)))))
      (terpri))))
