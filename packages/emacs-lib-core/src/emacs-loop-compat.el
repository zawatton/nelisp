;;; emacs-loop-compat.el --- legacy CL `loop' alias  -*- lexical-binding: t; -*-

;; GNU's obsolete `cl' library exposes `loop' as an alias of `cl-loop'.
(unless (fboundp 'loop)
  (defalias 'loop 'cl-loop))

(provide 'emacs-loop-compat)
;;; emacs-loop-compat.el ends here
