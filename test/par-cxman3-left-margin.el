;;; -*- lexical-binding: t; -*-
(let ((moved (with-temp-buffer
               (setq-local left-margin 2)
               (insert "  alpha")
               (goto-char (point-min))
               (move-to-left-margin)
               (point)))
      (deleted (with-temp-buffer
                 (setq-local left-margin 2)
                 (insert "  alpha")
                 (delete-to-left-margin (point-min) (point-max))
                 (buffer-string)))
      (indented (with-temp-buffer
                  (setq-local left-margin 2)
                  (insert "alpha")
                  (indent-to-left-margin)
                  (buffer-string)))
      (prefix (with-temp-buffer
                (insert "  alpha\n  beta")
                (fill-context-prefix (point-min) (point-max))))
      (empty-delete (with-temp-buffer (delete-to-left-margin 1 1)))
      (empty-prefix (with-temp-buffer (fill-context-prefix 1 1))))
  (prin1 (list moved deleted indented prefix empty-delete empty-prefix
               (condition-case e (move-to-left-margin 1 2 3) (error (cons 'error e)))
               (condition-case e (delete-to-left-margin nil 2) (error (cons 'error e)))
               (condition-case e (fill-context-prefix nil 2) (error (cons 'error e))) (condition-case e (indent-to-left-margin "bad") (error (cons 'error e)))))
  (terpri))
