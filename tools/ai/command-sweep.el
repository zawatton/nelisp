;;; command-sweep.el --- bounded command observations -*- lexical-binding:t -*-
;; Run with --eval '(command-sweep-main)' after loading this file.
(require 'cl-lib)
(require 'subr-x)

(defvar command-sweep-time-limit 3)
(defvar command-sweep-text "alpha beta\ngamma delta\n")
(defvar command-sweep-mode 'text-mode)
(defvar command-sweep-prefix nil)
(defvar command-sweep-input nil)

(defun command-sweep--eligible-p (sym)
  (and (commandp sym)
       (not (get sym 'command-sweep-skip))))

(defun command-sweep--symbols ()
  (let (out)
    (mapatoms (lambda (s) (when (command-sweep--eligible-p s) (push s out))))
    (sort out (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun command-sweep--child (name)
  (let ((sym (intern name)) (messages nil) (err nil) (buf (get-buffer-create "*command-sweep*")))
    (with-current-buffer buf
      (erase-buffer)
      (funcall (if (and (symbolp command-sweep-mode) (fboundp command-sweep-mode))
                   command-sweep-mode 'text-mode)
               )
      (insert command-sweep-text)
      (goto-char (point-min))
      (set-mark (min (point-max) (+ (point-min) 5)))
      (setq mark-active t)
      (setq unread-command-events (append command-sweep-input nil))
      (let ((current-prefix-arg command-sweep-prefix)
            (prefix-arg command-sweep-prefix)
            (inhibit-message nil))
        (condition-case e
            (let ((message-log-max t))
              (let ((old (symbol-function 'message)))
                (cl-letf (((symbol-function 'message)
                           (lambda (fmt &rest args)
                             (push (apply #'format-message fmt args) messages)
                             (when old (apply old fmt args)))))
                  (call-interactively sym))))
          (error (setq err (error-message-string e)))))
      (princ (format "NAME %s\nTEXT %S\nPOINT %S\nMARK %S\nKILL %S\nMESSAGES %S\nMATCH %S\nMODE %S\nERROR %S\n"
                     name (buffer-string) (point) (mark t)
                     (and kill-ring (car kill-ring))
                     (nreverse messages) (match-data t)
                     major-mode err)))))

(defun command-sweep-main ()
  (if-let* ((name (getenv "COMMAND_SWEEP_CHILD")))
      (command-sweep--child name)
    (let ((commands (command-sweep--symbols)))
      (princ (format "commands=%d\n" (length commands)))
      (dolist (sym commands)
        (princ (format "%s\n" sym))))))

(provide 'command-sweep)
;;; command-sweep.el ends here

