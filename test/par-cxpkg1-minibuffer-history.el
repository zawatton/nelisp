;;; -*- lexical-binding: t; -*-
(defun par-cxpkg1--find-definition (form name)
  (cond
   ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
   ((consp form)
    (or (par-cxpkg1--find-definition (car form) name)
        (par-cxpkg1--find-definition (cdr form) name)))
   (t nil)))
(defun par-cxpkg1--history-hook-value ()
  (let ((minibuffer-history-variable 'minibuffer-history)
        (file-name-history '("x" "y" "z"))
        (executing-kbd-macro t))
    (catch 'par-cxpkg1-history
      (minibuffer-with-setup-hook
          (lambda () (throw 'par-cxpkg1-history minibuffer-history-variable))
        (completing-read "Prompt: " #'completion-file-name-table
                         nil nil nil 'file-name-history)))))
(let ((result (condition-case nil
                  (par-cxpkg1--history-hook-value)
                (error nil))))
  (unless (eq result 'file-name-history)
    (let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-minibuffer.el"
                                    (file-name-directory load-file-name)))
          definition)
      (with-temp-buffer
        (insert-file-contents source)
        (condition-case nil
            (while (not definition)
              (setq definition
                    (par-cxpkg1--find-definition (read (current-buffer))
                                                 'emacs-minibuffer-read-from-minibuffer)))
          (end-of-file nil)))
      (unless definition (error "minibuffer read definition not found"))
      (eval definition)
      (setq result (par-cxpkg1--history-hook-value))))
  (prin1 result)
  (terpri))
