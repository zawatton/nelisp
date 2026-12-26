;;; -*- lexical-binding: t; -*-
(let ((err (make-symbol "cxelisp-lexical-error")))
  (prin1 (condition-case err
             (signal 'error '(payload))
           (error err)))
  (terpri))
