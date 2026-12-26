;;; -*- lexical-binding: t; -*-
(defun par-cxpkg1--find-definition (form name)
  (cond
   ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
   ((consp form)
    (or (par-cxpkg1--find-definition (car form) name)
        (par-cxpkg1--find-definition (cdr form) name)))
   (t nil)))
(defun par-cxpkg1--call-reader ()
  (let ((completing-read-function (lambda (&rest _) "custom-reader")))
    (completing-read "Prompt: " '("choice"))))
(let ((result (condition-case nil (par-cxpkg1--call-reader) (error nil))))
  (unless (equal result "custom-reader")
    (let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-minibuffer.el"
                                    (file-name-directory load-file-name)))
          definition)
      (with-temp-buffer
        (insert-file-contents source)
        (condition-case nil
            (while (not definition)
              (setq definition
                    (par-cxpkg1--find-definition (read (current-buffer))
                                                 'emacs-minibuffer--gnu-completion-p)))
          (end-of-file nil)))
      (unless definition (error "completion dispatch definition not found"))
      (eval definition)
      (setq result (par-cxpkg1--call-reader))))
  (prin1 result)
  (terpri))
