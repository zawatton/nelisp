;;; -*- lexical-binding: t; -*-
(unless (fboundp 'hash-table-contains-p)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-hash.el"
                        (file-name-directory (or load-file-name buffer-file-name)))))

(let ((table (make-hash-table :test 'equal)))
  (puthash nil nil table)
  (puthash "present" 7 table)
  (prin1 (list (hash-table-contains-p nil table)
               (hash-table-contains-p "present" table)
               (hash-table-contains-p "absent" table)))
  (terpri))
