;;; -*- lexical-binding: t; -*-
(prin1 (list (eq (/ 0.0) (/ 0.0))
             (let ((nan (/ 0.0))) (eq nan nan))))
(terpri)
