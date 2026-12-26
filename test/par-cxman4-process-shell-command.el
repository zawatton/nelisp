;;; par-cxman4-process-shell-command.el --- Shell process parity -*- lexical-binding: t; -*-

(prin1 (list (call-process-shell-command "printf cxman4" nil nil nil)
             (process-file-shell-command "printf cxman4" nil nil nil)))
(terpri)
(prin1 (list (call-process-shell-command "" nil nil nil)
             (process-file-shell-command "" nil nil nil)))
(terpri)
(prin1 (list (condition-case err (call-process-shell-command)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))
             (condition-case err (process-file-shell-command)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
