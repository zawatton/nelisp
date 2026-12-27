;;; par-cxman4-prefix-argument-commands.el --- numeric prefix command parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                         (file-name-directory test-file)))
      (dolist (name '("emacs-command-loop--original-universal-argument"
                      "universal-argument"
                      "emacs-command-loop--original-digit-argument"
                      "emacs-command-loop--original-negative-argument"
                      "digit-argument" "negative-argument"))
        (goto-char (point-min))
        (let ((start (concat "(def" (if (string-prefix-p "emacs-command-loop--original" name) "var " "un ") name)))
          (search-forward start)
          (backward-char (length start))
          (eval (read (current-buffer)) t))))))
(defun cxman4-arg-capture (function &rest args)
  (condition-case err (apply function args)
    (error (list (car err) (cdr err)))))
(let ((old-preserve (symbol-function 'prefix-command-preserve-state))
      (old-mode (symbol-function 'universal-argument--mode)))
  (unwind-protect
      (progn
        (fset 'prefix-command-preserve-state (lambda (&rest _) nil))
        (fset 'universal-argument--mode (lambda (&rest _) nil))
        (prin1
         (list
          (let ((prefix-arg nil)) (universal-argument) prefix-arg)
          (let ((prefix-arg nil) (last-command-event ?7))
            (digit-argument nil) prefix-arg)
          (let ((prefix-arg 4) (last-command-event ?0))
            (digit-argument 4) prefix-arg)
          (cxman4-arg-capture #'digit-argument)
          (let ((prefix-arg 3)) (negative-argument 3) prefix-arg)
          (let ((prefix-arg '-)) (negative-argument '-) prefix-arg)
          (cxman4-arg-capture #'negative-argument nil nil)
          (cxman4-arg-capture #'universal-argument 1)))
        (terpri))
    (fset 'prefix-command-preserve-state old-preserve)
    (fset 'universal-argument--mode old-mode)))
