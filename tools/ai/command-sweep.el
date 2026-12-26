;;; command-sweep.el --- bounded command observations -*- lexical-binding:t -*-
;; Run with --eval '(command-sweep-main)' after loading this file.
(require 'cl-lib)
(require 'subr-x)

(defvar command-sweep-time-limit 3)
(defvar command-sweep-text "alpha beta\ngamma delta\n")
(defvar command-sweep-mode 'text-mode)
(defvar command-sweep-prefix nil)
(defvar command-sweep-input nil)
(defvar command-sweep-minibuffer-answers nil)
(defvar command-sweep--answer-queue nil)

(defun command-sweep--answer (default)
  (if command-sweep--answer-queue
      (prog1 (car command-sweep--answer-queue)
        (setq command-sweep--answer-queue (cdr command-sweep--answer-queue)))
    default))

(defun command-sweep--read-env (name default)
  (let ((raw (getenv name)))
    (if raw
        (condition-case nil
            (car (read-from-string raw))
          (error default))
      default)))

(defun command-sweep--eligible-p (sym)
  (and (commandp sym)
       (not (get sym 'command-sweep-skip))))

(defun command-sweep--symbols ()
  (let (out)
    (mapatoms (lambda (s) (when (command-sweep--eligible-p s) (push s out))))
    (sort out (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun command-sweep--child (name)
  (let* ((sym (intern name))
         (messages nil)
         (err nil)
         (buf (get-buffer-create "*command-sweep*"))
         (mode (getenv "COMMAND_SWEEP_MODE")))
    (when mode (setq command-sweep-mode (intern mode)))
    (setq command-sweep-prefix
          (command-sweep--read-env "COMMAND_SWEEP_PREFIX" command-sweep-prefix)
          command-sweep-input
          (command-sweep--read-env "COMMAND_SWEEP_INPUT" command-sweep-input)
          command-sweep-minibuffer-answers
          (command-sweep--read-env "COMMAND_SWEEP_ANSWERS" command-sweep-minibuffer-answers))
    (with-current-buffer buf
      (erase-buffer)
      (funcall (if (and (symbolp command-sweep-mode) (fboundp command-sweep-mode))
                   command-sweep-mode 'text-mode))
      (insert command-sweep-text)
      (goto-char (point-min))
      (set-mark (min (point-max) (+ (point-min) 5)))
      (setq mark-active t)
      (setq unread-command-events (append command-sweep-input nil))
      (set-match-data nil)
      (let ((current-prefix-arg command-sweep-prefix)
            (prefix-arg command-sweep-prefix)
            (command-sweep--answer-queue
             (copy-sequence command-sweep-minibuffer-answers))
            (inhibit-message nil))
        (condition-case e
            (let ((message-log-max t)
                  (old-message (symbol-function 'message)))
              (cl-letf (((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (push (apply #'format-message fmt args) messages)
                           (when old-message (apply old-message fmt args))))
                        ((symbol-function 'read-string)
                         (lambda (&rest _args) (command-sweep--answer "a")))
                        ((symbol-function 'read-number)
                         (lambda (&rest _args) (command-sweep--answer 1)))
                        ((symbol-function 'read-from-minibuffer)
                         (lambda (&rest _args) (command-sweep--answer "a")))
                        ((symbol-function 'read-file-name)
                         (lambda (&rest _args) (command-sweep--answer "/tmp/cxcmd-file")))
                        ((symbol-function 'read-directory-name)
                         (lambda (&rest _args) (command-sweep--answer "/tmp/")))
                        ((symbol-function 'read-buffer)
                         (lambda (&rest _args) (command-sweep--answer "*command-sweep*")))
                        ((symbol-function 'yes-or-no-p)
                         (lambda (&rest _args) (command-sweep--answer t)))
                        ((symbol-function 'y-or-n-p)
                         (lambda (&rest _args) (command-sweep--answer t)))
                        ((symbol-function 'read-char)
                         (lambda (&rest _args) (command-sweep--answer ?a)))
                        ((symbol-function 'read-char-choice)
                         (lambda (&rest _args) (command-sweep--answer ?a)))
                        ((symbol-function 'read-event)
                         (lambda (&rest _args) (command-sweep--answer ?a))))
                (call-interactively sym)))
          (error (setq err (error-message-string e)))))
      (princ (format "NAME %s\nTEXT %S\nPOINT %S\nMARK %S\nKILL %S\nMESSAGES %S\nMATCH %S\nMODE %S\nVARS %S\nERROR %S\n"
                     name (buffer-string) (point) (mark t)
                     (and kill-ring (car kill-ring))
                     (nreverse messages) (match-data t)
                     major-mode
                     (list case-fold-search fill-column tab-width indent-tabs-mode
                           sentence-end-double-space comment-start comment-end
                           paragraph-start paragraph-separate)
                     err)))))

(defun command-sweep-main ()
  (if-let* ((name (getenv "COMMAND_SWEEP_CHILD")))
      (command-sweep--child name)
    (let ((commands (command-sweep--symbols)))
      (princ (format "commands=%d\n" (length commands)))
      (dolist (sym commands)
        (princ (format "%s\n" sym))))))

(provide 'command-sweep)
;;; command-sweep.el ends here

