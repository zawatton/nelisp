;;; par-cxman4-process-region.el --- Process region parity -*- lexical-binding: t; -*-

(prin1 (with-temp-buffer
         (insert "cxman4")
         (let ((status (call-process-region (point-min) (point-max)
                                            "/bin/cat" nil nil nil)))
           (list status (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer
         (list (call-process-region (point-min) (point-max)
                                    "/bin/cat" nil nil nil)
               (buffer-string))))
(terpri)
(prin1 (condition-case err (call-process-region)
         (error (list (car err) (cdr err)))) )
(terpri)
