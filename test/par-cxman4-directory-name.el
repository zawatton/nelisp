;;; par-cxman4-directory-name.el --- Directory name predicate parity -*- lexical-binding: t; -*-

(prin1 (list (directory-name-p "a/b/")
             (directory-name-p "a/b")
             (directory-name-p "")
             (directory-name-p "λ/")))
(terpri)
(prin1 (list (condition-case err (directory-name-p)
               (error (list (car err) (cdr err))))
             (condition-case err (directory-name-p "x" nil)
               (error (list (car err) (cdr err))))))
(terpri)
