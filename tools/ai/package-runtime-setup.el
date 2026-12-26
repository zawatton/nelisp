;;; Runtime definition loading for the prebuilt package-check image.
(defun package-check--find-definition (form name)
  (cond
   ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
   ((consp form)
    (or (package-check--find-definition (car form) name)
        (package-check--find-definition (cdr form) name)))
   (t nil)))
(let ((source (expand-file-name "../../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory load-file-name)))
      definition)
  (with-temp-buffer
    (insert-file-contents source)
    (condition-case nil
        (while (not definition)
          (setq definition
                (package-check--find-definition (read (current-buffer))
                                                'string-search)))
      (end-of-file nil)))
  (unless definition (error "string-search definition not found"))
  (eval definition))
(provide 'package-runtime-setup)
