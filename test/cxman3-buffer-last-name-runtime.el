(defvar emacs-fileio--buffer-last-names (make-hash-table :test 'eq :weakness 'key))
(defun emacs-fileio--remember-buffer-rename (native newname &optional unique)
  (let ((buffer (current-buffer))
        (old-name (buffer-name)))
    (prog1 (funcall native newname unique)
      (unless (equal old-name (buffer-name))
        (puthash buffer old-name emacs-fileio--buffer-last-names)))))
(fset 'rename-buffer
      (apply-partially #'emacs-fileio--remember-buffer-rename
                       (symbol-function 'rename-buffer)))
(defun buffer-last-name (&rest arguments)
  (when (> (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'buffer-last-name (length arguments))))
  (let* ((buffer (emacs-cc-buffer-1--buffer (or (car arguments) (current-buffer))))
         (last-name (gethash buffer emacs-fileio--buffer-last-names)))
    (or last-name (buffer-name buffer))))
