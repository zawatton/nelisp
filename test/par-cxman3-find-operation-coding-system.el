;;; -*- lexical-binding: t; -*-
(prin1 (list (find-operation-coding-system 'insert-file-contents "sample.txt")
             (condition-case e (find-operation-coding-system 'unknown-operation "sample.txt") (error (cons 'error e)))
             (condition-case e (find-operation-coding-system nil nil) (error (cons 'error e)))
             (condition-case e (find-operation-coding-system) (error (cons 'error e)))
             (condition-case e (find-operation-coding-system 'insert-file-contents "sample.txt" nil nil nil nil nil) (error (cons 'error e)))))
(terpri)
