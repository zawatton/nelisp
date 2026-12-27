;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                                (file-name-directory load-file-name))))
    (dolist (name '("(defun debug--implement-debug-watch"
                    "(defun debug-on-variable-change"
                    "(defalias 'debug-watch"))
      (let ((form nil))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (when (search-forward name nil t)
            (goto-char (match-beginning 0))
            (setq form (read (current-buffer)))))
        (unless form (error "Debug watch form not found: %s" name))
        (when (symbolp (cadr form)) (fmakunbound (cadr form)))
        (eval form t))))
  (fmakunbound 'debug-watch)
  (defalias 'debug-watch 'debug-on-variable-change))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "debug-watch")
(command-sweep-main)
