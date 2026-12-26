;;; par-cxman4-define-keymap.el --- keymap declarative parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((parent (make-sparse-keymap)))
  (define-key parent (kbd "C-c p") 'parent-command)
  (prin1 (list
          (let ((map (define-keymap "C-c a" 'alpha)))
            (and (keymapp map) (eq (lookup-key map (kbd "C-c a")) 'alpha)))
          (let ((map (define-keymap :parent parent "C-c b" 'beta)))
            (and (eq (lookup-key map (kbd "C-c b")) 'beta)
                 (eq (lookup-key map (kbd "C-c p")) 'parent-command)))
          (cxman4-capture-call #'define-keymap "C-c")))
  (terpri))
