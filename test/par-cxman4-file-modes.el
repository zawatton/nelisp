;;; par-cxman4-file-modes.el --- File mode parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err
      (apply function arguments)
    (error
     (let ((data (cdr err)))
       (when (and (consp data) (stringp (car (last data))))
         (setcar (last data) (file-name-nondirectory (car (last data)))))
       (cons :error (cons (car err) data))))))
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (let ((source-file (expand-file-name "../packages/emacs-lib-core/src/files-standalone-buffer.el"
                                         (file-name-directory test-file))))
      (with-temp-buffer
        (insert-file-contents source-file)
        (goto-char (point-min))
        (search-forward "(defun set-file-modes ")
        (backward-char (length "(defun set-file-modes "))
        (eval (read (current-buffer)))))))
(let ((file (expand-file-name "cxman4-file-modes-row" temporary-file-directory)))
  (unwind-protect
      (progn
        (with-temp-file file)
        (prin1 (list (set-file-modes file #o600)
                     (logand (file-modes file) #o777)
                     (cxman4-capture-call #'set-file-modes
                                          "cxman4-file-modes-missing" #o600)
                     (cxman4-capture-call #'set-file-modes file nil)))
        (terpri))
    (when (file-exists-p file) (delete-file file))))
