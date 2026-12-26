;;; -*- lexical-binding: t; -*-
(let ((relative (with-temp-buffer
                   (setq-local tab-stop-list '(4 8))
                   (insert "  a   b\nx")
                   (goto-char (point-max))
                   (indent-relative)
                   (buffer-string)))
      (first (with-temp-buffer
               (insert "  alpha\nx")
               (goto-char (point-max))
               (indent-relative-first-indent-point)
               (buffer-string)))
      (tabbed (with-temp-buffer
                (setq-local tab-stop-list '(4 8))
                (insert "x")
                (goto-char (point-max))
                (tab-to-tab-stop)
                (buffer-string)))
      (empty (with-temp-buffer (tab-to-tab-stop))))
  (prin1 (list relative first tabbed empty
               (condition-case e (indent-relative nil nil nil) (error (cons 'error e)))
               (condition-case e (indent-relative-first-indent-point nil nil) (error (cons 'error e)))
               (condition-case e (tab-to-tab-stop 1) (error (cons 'error e)))))
  (terpri))
