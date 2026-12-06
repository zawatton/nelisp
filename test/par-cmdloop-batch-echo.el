;;; par-cmdloop-batch-echo.el --- Default batch macro echo -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar par-cmdloop-batch-hook-count 0)

(defun par-cmdloop-batch-count-hook ()
  (setq par-cmdloop-batch-hook-count (1+ par-cmdloop-batch-hook-count)))

(save-window-excursion
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (execute-kbd-macro "aaa")
    (prin1 (buffer-string))
    (terpri)
    (erase-buffer)
    (let ((pre-command-hook '(tooltip-hide par-cmdloop-batch-count-hook))
          (par-cmdloop-batch-hook-count 0)
          (tooltip-calls 0))
      (cl-letf (((symbol-function 'tooltip-hide)
                 (lambda () (setq tooltip-calls (1+ tooltip-calls)))))
        (execute-kbd-macro "aaa"))
      (prin1 (list (buffer-string) tooltip-calls par-cmdloop-batch-hook-count))
      (terpri))))

;;; par-cmdloop-batch-echo.el ends here
