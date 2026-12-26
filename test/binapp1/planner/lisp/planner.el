;;; planner.el --- A report from embedded plans, for the application test -*- lexical-binding: t; -*-

;; Several Lisp files, a package, a library of the checkout and a data tree.

(require 'cl-lib)
(require 'nelisp-json)
(require 'plan-text)
(autoload 'planner-export "planner-export" "Write the report to a file." t)

(defvar planner-loaded (list load-file-name load-in-progress))
(defvar planner-rules nil "Set by data/plans/rules.el.")

(defun planner-read (name)
  "Return the tasks of the plan NAME as a list of alists."
  (with-temp-buffer
    (insert-file-contents (nelisp-application-file (concat "data/plans/" name ".json")))
    (append (alist-get 'tasks (nelisp-json-parse-string (buffer-string) :object-type 'alist)) nil)))

(defun planner-names ()
  "Return the names of the embedded plans."
  (mapcar #'file-name-sans-extension
          (directory-files (nelisp-application-file "data/plans") nil "\\.json\\'")))

(defun planner-report (name)
  "Return the report on the plan NAME."
  (load (nelisp-application-file "data/plans/rules") nil t)
  (let ((tasks (planner-read name)))
    (concat (plan-text-title name)
            (mapconcat (lambda (task)
                         (plan-text-row (alist-get 'title task)
                                        (* (alist-get 'hours task) (plist-get planner-rules :factor))))
                       tasks "")
            (plan-text-row "Sum" (* (cl-loop for task in tasks sum (alist-get 'hours task))
                                    (plist-get planner-rules :factor))))))

(defun planner-main ()
  "Run one command of the program."
  (pcase command-line-args-left
    ('("list") (dolist (name (planner-names)) (princ (concat name "\n"))))
    (`("show" ,name) (princ (planner-report name)))
    (`("export" ,name ,file) (planner-export name file))
    ('("where") (princ (format "%S\n" (list planner-loaded (locate-library "plan-text")
                                            (locate-library "planner-export")
                                            (symbol-file 'plan-text-row 'defun)))))
    ('("change") (write-region "x" nil (nelisp-application-file "data/new")))
    ('("fail") (planner-undefined))
    ('("throw") (throw 'planner nil))
    (`("exit" ,status) (kill-emacs (string-to-number status)))
    (`("return" ,status) (car (read-from-string status)))
    (`("arguments" . ,rest) (prin1 rest) (terpri) 'done)
    (_ (error "Unknown command: %S" command-line-args-left))))

(provide 'planner)
