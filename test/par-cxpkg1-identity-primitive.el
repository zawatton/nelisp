;;; -*- lexical-binding: t; -*-
(when (not (subrp (symbol-function 'identity)))
  (let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                  (file-name-directory load-file-name)))
        found)
    (with-temp-buffer
      (insert-file-contents source)
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (eq (car-safe form) 'defun)
                         (eq (cadr form) 'nelisp--mark-lisp-primitives))
                (eval form)
                (setq found t))))
        (end-of-file nil)))
    (unless found (error "primitive marker definition not found"))
    (nelisp--mark-lisp-primitives)))
(prin1 (list (closurep (symbol-function 'identity))
             (subrp (symbol-function 'identity))
             (primitive-function-p (symbol-function 'identity))))
(terpri)
