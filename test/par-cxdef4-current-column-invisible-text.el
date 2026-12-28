;;; par-cxdef4-current-column-invisible-text.el --- Invisible column counting -*- lexical-binding: t; -*-
(defun cx4-column-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case err (funcall thunk)
                   (error (list 'error (car err)))))))
(cx4-column-row "invisible span" (lambda ()
  (with-temp-buffer (insert "abcdef")
    (put-text-property 2 4 'invisible t) (goto-char 6) (current-column))))
(cx4-column-row "visible span" (lambda ()
  (with-temp-buffer (insert "abcdef") (goto-char 6) (current-column))))
(cx4-column-row "invisible plus tab" (lambda ()
  (with-temp-buffer (insert "a\tbcd") (put-text-property 1 2 'invisible t)
    (goto-char (point-max)) (current-column))))
(cx4-column-row "reject argument" (lambda () (current-column 1)))
;;; par-cxdef4-current-column-invisible-text.el ends here
