;;; par-cxman4-tabulated-list-basic.el --- Tabulated list parity -*- lexical-binding: t; -*-
(require 'tabulated-list)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-list.el"
                         (file-name-directory test-file)))
      (dolist (name '("emacs-list--original-tabulated-list-get-id"
                      "emacs-list--original-tabulated-list-get-entry"
                      "emacs-list--original-tabulated-list-init-header"
                      "tabulated-list-get-id" "tabulated-list-get-entry"
                      "tabulated-list-init-header"))
        (goto-char (point-min))
        (let ((start (concat "(def" (if (string-prefix-p "emacs-list--original" name) "var " "un ") name)))
          (search-forward start)
          (backward-char (length start))
          (eval (read (current-buffer)) t))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (insert "row\n")
  (put-text-property (point-min) (1- (point-max)) 'tabulated-list-id 'cx4-id)
  (put-text-property (point-min) (1- (point-max)) 'tabulated-list-entry ["row"])
  (dolist (value
           (list
            (eq (tabulated-list-get-id (point-min)) 'cx4-id)
            (null (tabulated-list-get-id (point-max)))
            (cxman4-capture-call #'tabulated-list-get-id nil nil)
            (equal (tabulated-list-get-entry (point-min)) ["row"])
            (null (tabulated-list-get-entry (point-max)))
            (cxman4-capture-call #'tabulated-list-get-entry nil nil)))
    (prin1 value) (terpri)))
(with-temp-buffer
  (setq tabulated-list-format [("Name" 8 t)])
  (tabulated-list-init-header)
  (dolist (value
           (list
            (and (or header-line-format tabulated-list--header-string) t)
            (progn (setq tabulated-list-format [])
                   (tabulated-list-init-header)
                   (and (or header-line-format tabulated-list--header-string) t))
            (cxman4-capture-call #'tabulated-list-init-header nil)))
    (prin1 value) (terpri)))
