;;; emacs-cc-cl-macs.el --- standalone CL macro compatibility -*- lexical-binding: t; -*-

(require 'cl-macs)

(defvar emacs-cc-cl-macs--load-time-value-original
  (cdr (symbol-function 'cl-load-time-value)))

(defmacro cl-load-time-value (form &optional read-only)
  "Like the GNU macro, with standalone byte compilation support."
  (ignore read-only)
  (if (and (macroexp-compiling-p)
           (boundp 'byte-compile-current-file)
           (and byte-compile-current-file (boundp 'byte-compile--outbuffer)))
      (funcall emacs-cc-cl-macs--load-time-value-original form read-only)
    (list 'quote (eval form lexical-binding))))

(provide 'emacs-cc-cl-macs)
