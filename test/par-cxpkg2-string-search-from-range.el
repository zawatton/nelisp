;; -*- lexical-binding: t; -*-
(condition-case err
    (prin1 (string-search "a" "abc" 4))
  (error (prin1 (cons (car err) (cdr err)))))
(terpri)
