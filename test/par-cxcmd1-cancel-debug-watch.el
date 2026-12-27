;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                                (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (name '(debug--variable-list cancel-debug-on-variable-change))
        (goto-char (point-min))
        (when (search-forward (format "(defun %s" name) nil t)
          (goto-char (match-beginning 0))
          (let ((form (read (current-buffer))))
            (fmakunbound name)
            (eval form t))))
      (defalias 'cancel-debug-watch #'cancel-debug-on-variable-change))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "cancel-debug-watch")
(setenv "COMMAND_SWEEP_ANSWERS" "(\"\")")
(command-sweep-main)
