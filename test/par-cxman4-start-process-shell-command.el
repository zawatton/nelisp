;;; par-cxman4-start-process-shell-command.el --- shell process wrapper parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (dolist (name '("emacs-process-builtins--original-start-file-process"
                      "start-file-process"
                      "emacs-process-builtins--original-start-file-process-shell-command"
                      "start-file-process-shell-command"
                      "emacs-process-builtins--original-start-process-shell-command"
                      "start-process-shell-command"))
        (goto-char (point-min))
        (let ((start (concat "(def" (if (string-prefix-p "emacs-process-builtins--original" name) "var " "un ") name)))
          (search-forward start)
          (backward-char (length start))
          (eval (read (current-buffer)) t))))))
(defun cxman4-start-shell-capture (&rest args)
  (condition-case err (apply #'start-process-shell-command args)
    (error (list (car err) (cdr err)))))
(let ((original (symbol-function 'start-process))
      (original-backend (symbol-function 'emacs-process-start-file-process))
      (shell-file-name "sh")
      (shell-command-switch "-c")
      observed)
  (unwind-protect
      (progn
        (fset 'start-process (lambda (&rest args) (setq observed args) 'stub-process))
        (fset 'emacs-process-start-file-process
              (lambda (&rest args) (setq observed args) 'stub-process))
        (let ((normal (start-process-shell-command "cmd" nil "echo hi")))
          (setq observed nil)
          (let ((edge (start-process-shell-command "empty" nil ""))
                (edge-args observed))
            (prin1 (list normal (list "cmd" nil "sh" "-c" "echo hi")
                         edge edge-args
                         (cxman4-start-shell-capture "name" nil)
                         (start-file-process-shell-command "file" nil "echo file")
                         observed
                         (cxman4-start-shell-capture #'start-file-process-shell-command)
                         (start-file-process "direct" nil "true" "arg")
                         observed
                         (cxman4-start-shell-capture #'start-file-process)))
            (terpri))))
    (fset 'start-process original)
    (fset 'emacs-process-start-file-process original-backend)))
