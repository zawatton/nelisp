;;; emacs-cc-coding-2.el --- Coding C primitive compatibility -*- lexical-binding: t; -*-

(defvar file-coding-system-alist nil)
(defvar process-coding-system-alist nil)
(defvar network-coding-system-alist nil)

(unless (fboundp 'find-operation-coding-system)
  (defun find-operation-coding-system (arg1 &rest rest)
    "Choose a coding system for an operation based on the target name."
    (let* ((args (cons arg1 rest))
           (operation (car args))
           (target (cond ((eq operation 'insert-file-contents) (cadr args))
                         ((eq operation 'write-region) (nth 3 args))
                         ((memq operation '(call-process call-process-region start-process open-network-stream)) (car (last args)))
                         (t nil)))
           (alist (cond ((memq operation '(insert-file-contents write-region))
                         (and (boundp 'file-coding-system-alist) file-coding-system-alist))
                        ((memq operation '(call-process call-process-region start-process))
                         (and (boundp 'process-coding-system-alist) process-coding-system-alist))
                        ((eq operation 'open-network-stream)
                         (and (boundp 'network-coding-system-alist) network-coding-system-alist))))
           (entry nil))
      ;; `insert-file-contents' may name (FILENAME . BUFFER).
      (when (consp target) (setq target (car target)))
      (unless (memq operation '(insert-file-contents write-region call-process call-process-region start-process open-network-stream))
        (error "Invalid first argument"))
      (while (and alist (stringp target) (not entry))
        (when (and (consp (car alist)) (stringp (caar alist))
                   (string-match-p (caar alist) target))
          (setq entry (car alist)))
        (setq alist (cdr alist)))
      ;; coding.c: a pair is the answer, a coding system stands for both
      ;; directions, and any other function computes one of these.
      (let ((value (cdr entry)))
        (when (and value (symbolp value) (not (coding-system-p value))
                   (fboundp value))
          (setq value (funcall value args)))
        (cond ((consp value) value)
              ((and value (symbolp value) (coding-system-p value))
               (cons value value)))))))

(unless (fboundp 'read-coding-system)
  (defun read-coding-system (prompt &optional default-coding-system)
    "Read a coding system from the minibuffer, prompting with string PROMPT."
    (let ((input (read-string prompt)))
      (if (string-empty-p input) default-coding-system (intern (downcase input))))))

(unless (fboundp 'read-non-nil-coding-system)
  (defun read-non-nil-coding-system (prompt)
    "Read a coding system from the minibuffer, prompting with string PROMPT."
    (or (read-coding-system prompt) (signal 'user-error '("A coding system must be specified")))))

(unless (fboundp 'set-keyboard-coding-system-internal)
  (defun set-keyboard-coding-system-internal (coding-system &optional terminal)
    "Internal use only."
    (ignore terminal)
    (check-coding-system coding-system)
    (setq keyboard-coding-system coding-system)))

(unless (fboundp 'set-safe-terminal-coding-system-internal)
  (defun set-safe-terminal-coding-system-internal (coding-system)
    "Internal use only."
    (check-coding-system coding-system)
    (setq terminal-coding-system coding-system)))

(unless (fboundp 'set-terminal-coding-system-internal)
  (defun set-terminal-coding-system-internal (coding-system &optional terminal)
    "Internal use only."
    (ignore terminal)
    (check-coding-system coding-system)
    (setq terminal-coding-system coding-system)))

(unless (fboundp 'terminal-coding-system)
  (defun terminal-coding-system (&optional terminal)
    "Return coding system specified for terminal output on the given terminal."
    (ignore terminal)
    (if (boundp 'terminal-coding-system) (symbol-value 'terminal-coding-system) 'utf-8-unix)))

(provide 'emacs-cc-coding-2)
