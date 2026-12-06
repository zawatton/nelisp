;;; par-cmdloop-batch-message.el --- Batch empty-message contract -*- lexical-binding: t; -*-

;; Compare stdout with the GNU golden.  Capture stderr separately.  The
;; NeLisp contract for this row is exactly "cmdloop message control\n".

(require 'cl-lib)

(defun par-cmdloop-batch-message-run ()
  (let* ((empty (message ""))
         (formatted-empty (message "%s" ""))
         (control (message "cmdloop message control")))
    (prin1 (list empty formatted-empty control))
    (terpri)))

(if (fboundp 'nelisp--write-stderr-line)
    (let ((write-line (symbol-function 'nelisp--write-stderr-line)))
      (cl-letf (((symbol-function 'nelisp--write-stderr-line)
                 (lambda (line)
                   (when (equal line "")
                     (error "Empty batch message reached stderr"))
                   (funcall write-line line))))
        (par-cmdloop-batch-message-run)))
  (par-cmdloop-batch-message-run))

;;; par-cmdloop-batch-message.el ends here
