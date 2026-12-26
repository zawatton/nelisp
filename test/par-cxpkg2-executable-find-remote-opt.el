;; -*- lexical-binding: t; -*-
(let ((called nil)
      (original (symbol-function 'file-remote-p)))
  (unwind-protect
      (progn
        (fset 'file-remote-p (lambda (&rest _args) (setq called t) nil))
        (executable-find "sh" t)
        (prin1 called))
    (fset 'file-remote-p original))
  (terpri))
