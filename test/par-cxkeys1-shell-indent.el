;;; par-cxkeys1-shell-indent.el --- Shell indentation default parity -*- lexical-binding: t; -*-

(require 'shell)
(princ (format "default-indent-region=%S\n"
               (default-value 'indent-region-function)))
(with-temp-buffer
  (shell-mode)
  (insert "alpha(beta, gamma)\n   delta\n")
  (condition-case err
      (progn
        (indent-region (point-min) (point-max))
        (princ (format "shell-indent=%S\n" (buffer-string))))
    (error (princ (format "shell-indent-error=%S\n" err)))))
