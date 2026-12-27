;;; -*- lexical-binding: t; -*-
(defun par-cxpkg1--find-definition (form name)
  (cond
   ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
   ((consp form)
    (or (par-cxpkg1--find-definition (car form) name)
        (par-cxpkg1--find-definition (cdr form) name)))
   (t nil)))
(defun par-cxpkg1--translate-vector-entry ()
  (with-temp-buffer
    (insert "A")
    (let ((table (make-char-table 'translation-table)))
      (aset table ?A [97 768])
      (list (translate-region-internal 1 2 table) (buffer-string)))))
(let ((expected '(2 "à"))
      (result (condition-case nil
                  (par-cxpkg1--translate-vector-entry)
                (error nil))))
  (unless (equal result expected)
    (let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-editfns-2.el"
                                    (file-name-directory load-file-name)))
          definition)
      (with-temp-buffer
        (insert-file-contents source)
        (condition-case nil
            (while (not definition)
              (setq definition
                    (par-cxpkg1--find-definition (read (current-buffer))
                                                 'translate-region-internal)))
          (end-of-file nil)))
      (unless definition (error "translation implementation not found"))
      (eval definition)
      (setq result (par-cxpkg1--translate-vector-entry))))
  (prin1 result)
  (terpri))
