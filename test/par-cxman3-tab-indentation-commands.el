;;; -*- lexical-binding: t; -*-
(let ((tab (with-temp-buffer
              (insert "x")
              (setq-local indent-line-function (lambda () (indent-to 2)))
              (goto-char (point-min))
              (indent-for-tab-command)
              (buffer-string)))
      (mode-indent (with-temp-buffer
                     (insert "x")
                     (setq-local indent-line-function (lambda () (indent-to 2)))
                     (indent-according-to-mode)
                     (buffer-string)))
      (reindented (with-temp-buffer
                    (insert "x")
                    (setq-local indent-line-function (lambda () (indent-to 2)))
                    (reindent-then-newline-and-indent)
                    (buffer-string)))
      (empty-tab (with-temp-buffer (indent-for-tab-command)))
      (empty-mode (with-temp-buffer (indent-according-to-mode)))
      (empty-reindent (with-temp-buffer (reindent-then-newline-and-indent))))
  (prin1 (list tab mode-indent reindented empty-tab empty-mode empty-reindent
               (condition-case e (indent-for-tab-command nil nil) (error (cons 'error e)))
               (condition-case e (indent-according-to-mode 1) (error (cons 'error e)))
               (condition-case e (reindent-then-newline-and-indent 1) (error (cons 'error e)))))
  (terpri))
