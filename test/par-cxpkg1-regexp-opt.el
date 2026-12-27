;;; -*- lexical-binding: t; -*-
(defun par-cxpkg1--find-definition (form name)
  (cond
   ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
   ((consp form)
    (or (par-cxpkg1--find-definition (car form) name)
        (par-cxpkg1--find-definition (cdr form) name)))
   (t nil)))
(defun par-cxpkg1--regexp-results ()
  (list (regexp-opt '("a" "b" "c"))
        (regexp-opt '("abc" "def" "ghe"))
        (regexp-opt '("a" "b" "c") 'words)
        (regexp-opt nil)))
(let ((expected '("[abc]" "\\(?:abc\\|def\\|ghe\\)"
                  "\\<\\([abc]\\)\\>" "\\(?:\\`a\\`\\)")))
  (unless (equal (par-cxpkg1--regexp-results) expected)
    (let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                                    (file-name-directory load-file-name)))
          definition)
      (with-temp-buffer
        (insert-file-contents source)
        (condition-case nil
            (while (not definition)
              (setq definition (par-cxpkg1--find-definition (read (current-buffer)) 'regexp-opt)))
          (end-of-file nil)))
      (unless definition (error "regexp-opt definition not found"))
      (eval definition)))
  (prin1 (par-cxpkg1--regexp-results))
  (terpri))
