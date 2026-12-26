;;; par-cxpkg2-process-region-tempfile.el --- process region stdin path -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "foo")
  (let ((out (generate-new-buffer " *process-region-test*")))
    (unwind-protect
        (progn
          (call-process-region (point-min) (point-max) "cat" nil out nil)
          (prin1 (with-current-buffer out (buffer-string))))
      (kill-buffer out))))
(terpri)
