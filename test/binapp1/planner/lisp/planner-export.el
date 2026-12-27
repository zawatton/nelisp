;;; planner-export.el --- Loaded by an autoload -*- lexical-binding: t; -*-

(defun planner-export (name file)
  "Write the report on the plan NAME to FILE and copy the plan beside it."
  (let ((coding-system-for-write 'utf-8-unix)) ; the same bytes on Windows
    (with-temp-file file (insert (planner-report name))))
  (copy-file (nelisp-application-file (concat "data/plans/" name ".json"))
             (concat file ".json") t)
  (princ (format "%d bytes\n" (file-attribute-size (file-attributes file)))))

(provide 'planner-export)
