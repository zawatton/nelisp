;;; par-cxman4-tabulated-set-col-parity.el --- Tabulated column replacement -*- lexical-binding: t; -*-
(require 'tabulated-list)

(prin1 (with-temp-buffer
         (setq tabulated-list-format [("Name" 8 t)])
         (insert "old     ")
         (put-text-property (point-min) (point-max) 'tabulated-list-id 'row)
         (put-text-property (point-min) (point-max) 'tabulated-list-entry ["old"])
         (put-text-property (point-min) (point-max) 'tabulated-list-column-name "Name")
         (goto-char (point-min))
         (tabulated-list-set-col "Name" "new")
         (list (buffer-string)
               (get-text-property (point-min) 'tabulated-list-entry))))
(terpri)
(prin1 (condition-case err
            (with-temp-buffer
              (setq tabulated-list-format [])
              (tabulated-list-set-col 0 "x"))
          (error (list (car err) (cdr err)))))
(terpri)
(prin1 (condition-case err (with-temp-buffer (tabulated-list-set-col 17 "x"))
         (error (list (car err) (cdr err)))))
(terpri)
