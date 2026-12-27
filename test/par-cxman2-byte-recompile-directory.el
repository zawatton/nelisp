;;; par-cxman2-byte-recompile-directory.el --- directory recompile calls -*- lexical-binding: t; -*-
(require 'bytecomp)
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(defun cxman2-recompile-empty (&optional force)
  (let ((dir (make-temp-file "cxman2-compile-" t))
        (inhibit-message t))
    (unwind-protect
        (and (byte-recompile-directory dir (and force 0) force) t)
      (delete-directory dir t))))
(prin1 (list 'recompile-normal (cxman2-recompile-empty))) (terpri)
(prin1 (list 'recompile-edge (cxman2-recompile-empty t))) (terpri)
(prin1 (list 'recompile-wrong (cxman2-capture (lambda () (byte-recompile-directory 17))))) (terpri)
