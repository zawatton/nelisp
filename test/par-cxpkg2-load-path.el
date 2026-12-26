;; -*- lexical-binding: t; -*-
(let* ((directory (file-name-directory load-file-name))
       (program (concat invocation-directory invocation-name))
       (status (call-process program nil nil nil
                             "-Q" "--batch" "-L" directory
                             "-l" "cxpkg2-load-path-fixture"
                             "--eval"
                             "(kill-emacs (if (featurep 'cxpkg2-load-path-fixture) 0 1))")))
  (prin1 status)
  (terpri))
