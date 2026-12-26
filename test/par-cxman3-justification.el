;;; -*- lexical-binding: t; -*-
(let ((margin (with-temp-buffer
                 (insert "abc")
                 (set-right-margin (point-min) (point-max) 6)
                 (get-text-property (point-min) 'right-margin)))
      (justification (with-temp-buffer
                       (insert "text")
                       (current-justification)))
      (justified (with-temp-buffer
                   (setq-local fill-column 8)
                   (insert "a b")
                   (justify-current-line 'left)
                   (buffer-string)))
      (empty-margin (with-temp-buffer (set-right-margin 1 1 4)))
      (empty-justification (with-temp-buffer (current-justification))))
  (prin1 (list margin justification justified empty-margin empty-justification
               (condition-case e (set-right-margin nil 2 4) (error (cons 'error e)))
               (condition-case e (current-justification nil) (error (cons 'error e)))
               (condition-case e (justify-current-line "bad") (error (cons 'error e)))))
  (terpri))
