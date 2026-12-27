;;; par-cxman4-read-char-from-minibuffer.el --- character prompt parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name
        "../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
        (file-name-directory test-file)))
      (dolist (name '("emacs-minibuffer-builtins--original-read-char-from-minibuffer"
                      "read-char-from-minibuffer"))
        (goto-char (point-min))
        (search-forward (concat "(def" (if (string-prefix-p "emacs-minibuffer" name) "var " "un ") name))
        (backward-char (length (concat "(def" (if (string-prefix-p "emacs-minibuffer" name) "var " "un ") name)))
        (eval (read (current-buffer)) t)))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((original-read (symbol-function 'read-from-minibuffer))
      (original-message (symbol-function 'message))
      (answers nil))
  (unwind-protect
      (progn
        (fset 'read-from-minibuffer (lambda (&rest _ignored) (pop answers)))
        (fset 'message (lambda (&rest _ignored) nil))
        (setq answers '("a"))
        (let ((normal (read-char-from-minibuffer "Key: " '(?a ?b))))
          (setq answers '(""))
          (let ((empty (read-char-from-minibuffer "")))
            (prin1 (list normal empty
                         (cxman4-capture-call #'read-char-from-minibuffer)
                         (cxman4-capture-call #'read-char-from-minibuffer "Key" nil nil nil)))
            (terpri))))
    (fset 'read-from-minibuffer original-read)
    (fset 'message original-message)))
