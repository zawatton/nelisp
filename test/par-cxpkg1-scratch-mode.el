;;; -*- lexical-binding: t; -*-
(defun par-cxpkg1--find-definition (form name)
  (cond
   ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
   ((consp form)
    (or (par-cxpkg1--find-definition (car form) name)
        (par-cxpkg1--find-definition (cdr form) name)))
   (t nil)))
(let ((initial-major-mode 'text-mode)
      (initial-scratch-message "sample"))
  (when (get-buffer "*scratch*") (kill-buffer "*scratch*"))
  (let ((buf (get-scratch-buffer-create)))
    (unless (with-current-buffer buf (eq major-mode 'text-mode))
      (kill-buffer buf)
      (let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-special-buffers.el"
                                      (file-name-directory load-file-name)))
            definition)
        (with-temp-buffer
          (insert-file-contents source)
          (condition-case nil
              (while (not definition)
                (setq definition
                      (par-cxpkg1--find-definition (read (current-buffer))
                                                   'get-scratch-buffer-create)))
            (end-of-file nil)))
        (unless definition (error "scratch definition not found"))
        (eval definition)))
    (let ((buf (get-scratch-buffer-create)))
      (prin1 (with-current-buffer buf (list major-mode (buffer-string))))
      (terpri))))
