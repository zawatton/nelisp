;;; par-cxman4-convert-standard-filename.el --- Standard filename conversion parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                              (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun convert-standard-filename ")
      (backward-char (length "(defun convert-standard-filename "))
      (eval (read (current-buffer))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (equal (convert-standard-filename "dir/file") "dir/file")
             (equal (convert-standard-filename "") "")
             (cxman4-capture-call #'convert-standard-filename)))
(terpri)
