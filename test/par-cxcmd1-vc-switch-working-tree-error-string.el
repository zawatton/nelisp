;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-error.el"
                                (file-name-directory load-file-name)))
        form)
    (with-temp-buffer
      (insert-file-contents file)
      (search-forward "(defun error-message-string")
      (goto-char (match-beginning 0))
      (setq form (read (current-buffer))))
    (setq emacs-error--error-message-string-original
          (symbol-function (quote error-message-string)))
    (eval form t)))
(let ((message-text (propertize "No other working trees.  Use C-x v w c to add one"
                                'font-lock-face 'help-key-binding
                                'face 'help-key-binding)))
  (condition-case err
      (user-error "%s" message-text)
    (user-error
     (princ (format "ERROR %S\n" (error-message-string err)))))
)