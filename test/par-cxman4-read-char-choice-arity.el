;;; par-cxman4-read-char-choice-arity.el --- character choice parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name
        "../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
        (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defvar emacs-minibuffer-builtins--original-read-char-choice")
      (backward-char
       (length "(defvar emacs-minibuffer-builtins--original-read-char-choice"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun read-char-choice (&rest arguments)")
      (backward-char (length "(defun read-char-choice (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-read-char-choice-capture (&rest args)
  (condition-case err (apply #'read-char-choice args)
    (error (list (car err) (cdr err)))))
(let ((normal (let ((original (symbol-function 'read-char-from-minibuffer)))
                (unwind-protect
                    (progn
                      (fset 'read-char-from-minibuffer (lambda (_p _c) ?x))
                      (read-char-choice "Pick" '(?x ?y)))
                  (fset 'read-char-from-minibuffer original))))
      (edge (let ((original (symbol-function 'read-char-choice-with-read-key))
                  (read-char-choice-use-read-key t))
              (unwind-protect
                  (progn
                    (fset 'read-char-choice-with-read-key (lambda (_p _c &optional _q) ?z))
                    (read-char-choice "Pick" nil t))
                (fset 'read-char-choice-with-read-key original)))))
  (prin1 (list normal edge (cxman4-read-char-choice-capture "Pick")))
  (terpri))
