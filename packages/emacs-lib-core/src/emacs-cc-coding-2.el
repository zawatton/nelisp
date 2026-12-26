;;; emacs-cc-coding-2.el --- Coding C primitive compatibility -*- lexical-binding: t; -*-

(defvar file-coding-system-alist nil)
(defvar process-coding-system-alist nil)
(defvar network-coding-system-alist nil)

(unless (fboundp 'find-operation-coding-system)
  (defun find-operation-coding-system (operation &rest arguments)
    "Choose a coding system for OPERATION based on its target argument."
    (let ((index (and (symbolp operation) (get operation 'target-idx))))
      (unless (and (integerp index) (>= index 0))
        (error "Invalid first argument"))
      (unless (> (length arguments) index)
        (error "Too few arguments for operation `%s'" (symbol-name operation)))
      (let ((target (nth index arguments))
            (chain (cond ((memq operation '(insert-file-contents write-region))
                          (and (boundp 'file-coding-system-alist)
                               file-coding-system-alist))
                         ((eq operation 'open-network-stream)
                          (and (boundp 'network-coding-system-alist)
                               network-coding-system-alist))
                         (t (and (boundp 'process-coding-system-alist)
                                 process-coding-system-alist))))
            (found nil) (result nil))
        (unless (or (stringp target)
                    (and (eq operation 'insert-file-contents)
                         (consp target) (stringp (car target))
                         (bufferp (cdr target)))
                    (and (eq operation 'open-network-stream)
                         (or (natnump target) (eq target t))))
          (error "Invalid argument %d of operation `%s'"
                 (1+ index) (symbol-name operation)))
        ;; `insert-file-contents' may name (FILENAME . BUFFER).
        (when (consp target) (setq target (car target)))
        (while (and (consp chain) (not found))
          (let ((entry (car chain)))
            (when (and (consp entry)
                       (if (stringp target)
                           (and (stringp (car entry))
                                (save-match-data
                                  (string-match-p (car entry) target)))
                         (and (integerp target) (eql target (car entry)))))
              (setq found t)
              (let ((value (cdr entry)))
                (cond
                 ((consp value) (setq result value))
                 ((not (symbolp value)))
                 ((coding-system-p value) (setq result (cons value value)))
                 ((fboundp value)
                  (let ((made (funcall value (cons operation arguments))))
                    (cond ((consp made) (setq result made))
                          ((and made (symbolp made) (coding-system-p made))
                           (setq result (cons made made))))))))))
          (setq chain (cdr chain)))
        result))))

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
