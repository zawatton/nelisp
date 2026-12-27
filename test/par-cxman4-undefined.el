;;; par-cxman4-undefined.el --- undefined command parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defvar emacs-command-loop--original-undefined")
      (backward-char
       (length "(defvar emacs-command-loop--original-undefined"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun undefined (&rest arguments)")
      (backward-char (length "(defun undefined (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-undefined-capture (&rest args)
  (condition-case err (apply #'undefined args)
    (error (list (car err) (cdr err)))))
(let ((old-ding (symbol-function 'ding))
      (old-message (symbol-function 'message))
      (old-force (symbol-function 'force-mode-line-update))
      (old-description (symbol-function 'key-description))
      (prefix-arg 7)
      (last-command-event nil))
  (unwind-protect
      (progn
        (fset 'ding (lambda (&rest _) nil))
        (fset 'message (lambda (&rest _) nil))
        (fset 'force-mode-line-update (lambda (&rest _) nil))
        (fset 'key-description (lambda (&rest _) "C-x"))
        (let ((normal (undefined))
              (macro-error (let ((defining-kbd-macro t))
                             (cxman4-undefined-capture))))
          (prin1 (list normal macro-error (cxman4-undefined-capture 1)))
          (terpri)))
    (fset 'ding old-ding)
    (fset 'message old-message)
    (fset 'force-mode-line-update old-force)
    (fset 'key-description old-description)))
