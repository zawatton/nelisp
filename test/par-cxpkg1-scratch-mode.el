;;; -*- lexical-binding: t; -*-
(let ((root (expand-file-name ".." (file-name-directory load-file-name))))
  (add-to-list 'load-path (expand-file-name "lisp" root))
  (add-to-list 'load-path (expand-file-name "packages/nelisp-regex/src" root))
  (add-to-list 'load-path (expand-file-name "packages/emacs-lib-core/src" root)))
(load (expand-file-name "../packages/emacs-lib-core/src/emacs-vars.el"
                        (file-name-directory load-file-name)) nil t)
(load (expand-file-name "../packages/emacs-lib-core/src/emacs-mode.el"
                        (file-name-directory load-file-name)) nil t)
(defun par-cxpkg1--contains-symbol (form symbol)
  (cond ((eq form symbol) t)
        ((consp form) (or (par-cxpkg1--contains-symbol (car form) symbol)
                          (par-cxpkg1--contains-symbol (cdr form) symbol)))
        (t nil)))
(defun par-cxpkg1--find-scratch-init (form)
  (cond
   ((and (consp form) (eq (car form) 'when)
         (par-cxpkg1--contains-symbol form 'initial-major-mode)
         (par-cxpkg1--contains-symbol form 'initial-scratch-message)
         (par-cxpkg1--contains-symbol form 'trusted-content)) form)
   ((consp form) (or (par-cxpkg1--find-scratch-init (car form))
                     (par-cxpkg1--find-scratch-init (cdr form))))
   (t nil)))
(let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-special-buffers.el"
                                (file-name-directory load-file-name)))
      definition)
  (with-temp-buffer
    (insert-file-contents source)
    (condition-case nil
        (while (not definition)
          (setq definition (par-cxpkg1--find-scratch-init (read (current-buffer)))))
      (end-of-file nil)))
  (unless definition (error "scratch initialization not found"))
  (eval definition))
(prin1 (with-current-buffer "*scratch*" major-mode))
(terpri)
