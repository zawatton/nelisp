;;; -*- lexical-binding: t; -*-
(defun par-cxpkg1--find-definition (form name)
  (cond
   ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
   ((consp form)
    (or (par-cxpkg1--find-definition (car form) name)
        (par-cxpkg1--find-definition (cdr form) name)))
   (t nil)))
(when (null (string-search "\377" "a\377ø"))
  (let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                  (file-name-directory load-file-name)))
        definition)
    (with-temp-buffer
      (insert-file-contents source)
      (condition-case nil
          (while (not definition)
            (setq definition
                  (par-cxpkg1--find-definition (read (current-buffer))
                                               'string-search)))
        (end-of-file nil)))
    (unless definition (error "string-search definition not found"))
    (eval definition)))
(prin1 (list (string-search "\377" "a\377ø")
             (string-search "\200" "x\200ø")
             (string-search "ø" "aø")))
(terpri)
