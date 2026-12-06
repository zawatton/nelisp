;;; par-cmdloop-batch-echo.el --- Default batch macro echo -*- lexical-binding: t; -*-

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
    (let ((pre-command-hook (cons #'par-cmdloop-batch-count-hook pre-command-hook))
          (par-cmdloop-batch-hook-count 0))
      (execute-kbd-macro "aaa")
      (prin1 (list (buffer-string) par-cmdloop-batch-hook-count))
      (terpri))))

;;; par-cmdloop-batch-echo.el ends here
